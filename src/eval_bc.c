/*
    Copyright 2026 Joel Svensson        svenssonjoel@yahoo.se

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

/*
  Bytecode VM.

  The VM runs as part of the evaluator: it is entered from eval_cps.c
  when a (bytecode code consts) object is applied, and it is resumed
  through the continuations LBM_BC_CONTINUE / LBM_BC_RESUME. All VM
  state lives on the context stack ctx->K, so GC, context switching,
  blocking, call-cc and errors work through the evaluator's existing
  mechanisms. See bc_compile/ARCHITECTURE.md and bc_compile/OPCODES.md.

  Safety: bytecode objects can be constructed and mutated from Lisp
  (u2sym, setcar, bufset, ...), so the VM never trusts the code or the
  constant array. Every operand, jump target, symbol kind and stack
  access is checked at run time, and the chunk is re-decoded after
  every call that may run arbitrary code. The context stack itself is
  trusted, as everywhere else in the evaluator.

  Frame layout on ctx->K (fp = index of local 0):

    [ locals 0 .. nlocals-1 ][ chunk ][ ret_pc ][ caller_fp ][ caller_hdr ][ operands ... ]
                             ^ hdr = fp + nlocals

  - chunk:      this frame's bytecode object (keeps it GC-rooted).
  - ret_pc:     enc_u, pc in the caller to continue at.
  - caller_fp:  enc_u, caller's fp.
  - caller_hdr: enc_u, caller's hdr, or ENC_SYM_NIL if the caller is
                the evaluator (outermost bytecode frame).

  Exit record, pushed when control is handed to the evaluator:

    [ enc_u(pc) ][ enc_u(fp) ][ enc_u(hdr) ][ LBM_BC_CONTINUE | LBM_BC_RESUME ]
*/

#ifdef LBM_USE_BYTECODE

#include <string.h>

#include "lbm_bc_format.h"
#include "eval_bc.h"
#include "eval_cps_internal.h"
#include "heap.h"
#include "env.h"
#include "symrepr.h"
#include "extensions.h"
#include "fundamental.h"
#include "lbm_constants.h"

#ifndef LBM_BC_BURST
#define LBM_BC_BURST 256
#endif

#define FRAME_HDR_SIZE   4
#define HDR_CHUNK        0
#define HDR_RET_PC       1
#define HDR_CALLER_FP    2
#define HDR_CALLER_HDR   3

#define EXIT_RECORD_SIZE 4

static const char *bc_error_str_malformed = "Malformed bytecode.";

extern const lbm_uint lbm_num_fundamentals;      // fundamental.c
extern const char *lbm_error_str_variable_not_bound;  // eval_cps.c
extern const char *lbm_error_str_built_in;            // eval_cps.c

typedef struct {
  lbm_value      self;      // the bytecode object this was decoded from
  lbm_uint       epoch;     // bc_epoch() at decode time
  const uint8_t *code;      // first instruction (after the chunk header)
  lbm_uint       code_len;  // number of instruction bytes
  lbm_value     *consts;
  lbm_uint       nconsts;
  lbm_uint       nparams;
  lbm_uint       nlocals;
} bc_chunk_t;

/****************************************************/
/* Chunk decoding                                    */

/* A decoded chunk holds raw pointers into the code and constant arrays.
   The GC never moves anything, and it never frees memory that is
   reachable. The chunk itself is reachable from its frame, so the
   pointers can only go stale if the chunk's structure is mutated (old
   arrays then become unreachable and may be freed), or if arrays are
   freed or moved explicitly (array free, defrag memory). Within the VM
   that can only happen through extensions and fundamentals other than
   the pure arithmetic/comparison ones. bc_mut_epoch is bumped after
   each of those, and a cached decode is only reused when both the
   chunk value and the epoch are unchanged. Resuming from the evaluator
   always decodes afresh. */
static lbm_uint bc_mut_epoch = 0;

static inline lbm_uint bc_epoch(void) {
  return bc_mut_epoch;
}

// Fundamentals SYM_ADD .. SYM_NOT are pure: they neither mutate nor free.
static inline bool fundamental_is_pure(lbm_uint ix) {
  return ix <= SYMBOL_IX(SYM_NOT);
}

bool lbm_bc_is_bytecode(lbm_value v) {
  return lbm_is_cons(v) && lbm_ref_cell(v)->car == ENC_SYM_BYTECODE;
}

// Decoding runs on every call and return (the chunk may have been
// mutated from Lisp in between), so it only uses inline cell access.
static inline bool decode_chunk(lbm_value v, bc_chunk_t *c) {
  if (!lbm_is_cons(v)) return false;
  c->self = v;
  c->epoch = bc_epoch();
  lbm_cons_t *cell = lbm_ref_cell(v);
  if (cell->car != ENC_SYM_BYTECODE) return false;
  lbm_value rest = cell->cdr;
  if (!lbm_is_cons(rest)) return false;
  lbm_cons_t *rcell = lbm_ref_cell(rest);
  lbm_value code = rcell->car;
  lbm_value consts = ENC_SYM_NIL;
  lbm_value offset = ENC_SYM_NIL;
  if (lbm_is_cons(rcell->cdr)) {
    lbm_cons_t *kcell = lbm_ref_cell(rcell->cdr);
    consts = kcell->car;
    if (lbm_is_cons(kcell->cdr)) offset = lbm_ref_cell(kcell->cdr)->car;
  }

  if ((lbm_type_of(code) & LBM_PTR_TO_CONSTANT_MASK) != LBM_TYPE_ARRAY) return false;
  lbm_array_header_t *ch = (lbm_array_header_t*)lbm_ref_cell(code)->car;
  if (!ch) return false;
  lbm_uint off = 0;
  if (!lbm_is_symbol_nil(offset)) {
    // Chunk is a slice of a larger bytearray (e.g. an imported .lbc file).
    if (lbm_type_of(offset) != LBM_TYPE_I || lbm_dec_i(offset) < 0) return false;
    off = (lbm_uint)lbm_dec_i(offset);
  }
  if (off > ch->size || ch->size - off < LBM_BC_HDR_SIZE) return false;
  const uint8_t *bytes = (const uint8_t*)ch->data + off;
  if (bytes[LBM_BC_HDR_VERSION] != LBM_BC_FORMAT_VERSION) return false;
  c->nparams  = bytes[LBM_BC_HDR_NPARAMS];
  c->nlocals  = bytes[LBM_BC_HDR_NLOCALS];
  if (c->nlocals < c->nparams) return false;
  c->code     = bytes + LBM_BC_HDR_SIZE;
  lbm_uint avail = ch->size - off - LBM_BC_HDR_SIZE;
  if (lbm_is_symbol_nil(offset)) {
    c->code_len = avail;  // whole array is the chunk
  } else {
    c->code_len = (lbm_uint)bytes[LBM_BC_HDR_CODE_LEN] |
                  ((lbm_uint)bytes[LBM_BC_HDR_CODE_LEN + 1] << 8);
    if (c->code_len > avail) return false;
  }

  if (lbm_is_symbol_nil(consts)) {
    c->consts = NULL;
    c->nconsts = 0;
  } else if (lbm_is_lisp_array_r(consts)) {
    lbm_array_header_t *kh = (lbm_array_header_t*)lbm_ref_cell(consts)->car;
    if (!kh) return false;
    c->consts  = (lbm_value*)kh->data;
    c->nconsts = kh->size / sizeof(lbm_value);
  } else {
    return false;
  }
  return true;
}

static noreturn void bc_malformed(eval_context_t *ctx, lbm_uint sp, lbm_value at) {
  ctx->K.sp = sp;
  lbm_set_error_reason((char*)bc_error_str_malformed);
  lbm_eval_error(ENC_SYM_EERROR, at);
}

static noreturn void bc_stack_error(eval_context_t *ctx, lbm_uint sp) {
  ctx->K.sp = sp;
  lbm_eval_error(ENC_SYM_STACK_ERROR, ENC_SYM_NIL);
}

/****************************************************/
/* Calling fundamentals and extensions               */

// Same retry-on-GC protocol as call_fptr in eval_cps.c. The arguments
// must be below ctx->K.sp so that they are GC roots.
static lbm_value call_with_gc(lbm_value (*f)(lbm_value *, lbm_uint),
                              lbm_value *args, lbm_uint argc, lbm_value at) {
#ifdef LBM_ALWAYS_GC
  lbm_eval_gc();
#endif
  lbm_value res = f(args, argc);
  if (lbm_is_error(res)) {
    if (lbm_is_symbol_merror(res)) {
      lbm_eval_gc();
      res = f(args, argc);
    }
    if (lbm_is_error(res)) {
      lbm_eval_error(res, at);
    }
  }
  return res;
}

static inline lbm_value call_fundamental_ix(lbm_uint ix, lbm_value *args, lbm_uint argc) {
  return call_with_gc(fundamental_table[ix], args, argc,
                      lbm_enc_sym(((lbm_uint)SYMBOL_KIND_FUNDAMENTAL << 16) | ix));
}

/****************************************************/
/* Float fast paths                                  */

/* Single precision floats. On 32-bit they are boxed in a heap cell
   holding the raw bits, on 64-bit they are immediates. */
static inline bool bc_is_f32(lbm_value v) {
#ifndef LBM64
  return (v & LBM_PTR_BIT) &&
         ((lbm_type_of(v) & LBM_PTR_TO_CONSTANT_MASK) == LBM_TYPE_FLOAT);
#else
  return lbm_type_of(v) == LBM_TYPE_FLOAT;
#endif
}

static inline float bc_dec_f32(lbm_value v) {
  float f;
#ifndef LBM64
  lbm_uint bits = lbm_ref_cell(v)->car;
  memcpy(&f, &bits, sizeof(float));
#else
  uint32_t bits = (uint32_t)(v >> LBM_VAL_SHIFT);
  memcpy(&f, &bits, sizeof(float));
#endif
  return f;
}

/* If the operands promote to f32 the way the fundamentals promote them
   (f32 with f32, or f32 with i), decode them to C floats. */
static inline bool bc_f32_pair(lbm_value a, lbm_value b, float *x, float *y) {
  bool fa = bc_is_f32(a);
  bool fb = bc_is_f32(b);
  if (!fa && !fb) return false;
  if (fa) *x = bc_dec_f32(a);
  else if (lbm_type_of(a) == LBM_TYPE_I) *x = (float)lbm_dec_i(a);
  else return false;
  if (fb) *y = bc_dec_f32(b);
  else if (lbm_type_of(b) == LBM_TYPE_I) *y = (float)lbm_dec_i(b);
  else return false;
  return true;
}

/* Box a float result. Everything live must be below ctx->K.sp. */
static lbm_value bc_enc_f32(float f) {
#ifdef LBM_ALWAYS_GC
  lbm_eval_gc();
#endif
  lbm_value r = lbm_enc_float(f);
  if (lbm_is_symbol_merror(r)) {
    lbm_eval_gc();
    r = lbm_enc_float(f);
    if (lbm_is_symbol_merror(r)) lbm_eval_error(ENC_SYM_MERROR, ENC_SYM_NIL);
  }
  return r;
}

/* Three way comparison exactly as CMP in lbm_utils.h, which the
   fundamentals use: NaN compares equal to everything. */
#define BC_CMP3(x, y) (((x) > (y)) - ((x) < (y)))
#define BC_CMP_LT(c)  ((c) == -1)
#define BC_CMP_GT(c)  ((c) == 1)
#define BC_CMP_LE(c)  ((c) != 1)
#define BC_CMP_GE(c)  ((c) != -1)
#define BC_CMP_EQ(c)  ((c) == 0)

/****************************************************/
/* Frames                                            */

// Set up a new frame for chunk fun with argc arguments at K[base ..].
// The arguments become locals 0..argc-1 in place.
// Returns the new sp. Raises errors on arity mismatch or overflow.
static lbm_uint push_frame(eval_context_t *ctx, lbm_value fun, const bc_chunk_t *c,
                           lbm_uint base, lbm_uint argc,
                           lbm_value ret_pc, lbm_value caller_fp, lbm_value caller_hdr) {
  lbm_uint *K = ctx->K.data;
  // Like closures: too few arguments is an error, extra arguments are
  // ignored (for closures they are only reachable through rest-args,
  // which compiled code does not use).
  if (argc < c->nparams) {
    ctx->K.sp = base + argc;
    lbm_set_error_reason((char*)lbm_error_str_num_args);
    lbm_eval_error(ENC_SYM_EERROR, fun);
  }
  lbm_uint hdr = base + c->nlocals;
  if (hdr + FRAME_HDR_SIZE >= ctx->K.size) bc_stack_error(ctx, base + argc);
  for (lbm_uint i = base + c->nparams; i < hdr; i ++) K[i] = ENC_SYM_NIL;
  K[hdr + HDR_CHUNK]      = fun;
  K[hdr + HDR_RET_PC]     = ret_pc;
  K[hdr + HDR_CALLER_FP]  = caller_fp;
  K[hdr + HDR_CALLER_HDR] = caller_hdr;
  return hdr + FRAME_HDR_SIZE;
}

// Push an exit record and leave the VM. Returns the new sp.
static lbm_uint push_exit_record(eval_context_t *ctx, lbm_uint sp,
                                 lbm_uint pc, lbm_uint fp, lbm_uint hdr,
                                 lbm_value cont) {
  if (sp + EXIT_RECORD_SIZE >= ctx->K.size) bc_stack_error(ctx, sp);
  lbm_uint *K = ctx->K.data;
  K[sp]     = lbm_enc_u(pc);
  K[sp + 1] = lbm_enc_u(fp);
  K[sp + 2] = lbm_enc_u(hdr);
  K[sp + 3] = cont;
  return sp + EXIT_RECORD_SIZE;
}

// Hand the application of fun to the arguments at K[base .. base+argc)
// over to the evaluator. If resume is true, an exit record is placed
// below the application so that the VM resumes at (pc, fp, hdr) with
// the result pushed. Layout built: [exit record][fun][a1 .. an].
static void exit_apply(eval_context_t *ctx, lbm_uint base, lbm_uint argc,
                       lbm_value fun, bool resume,
                       lbm_uint pc, lbm_uint fp, lbm_uint hdr) {
  lbm_uint *K = ctx->K.data;
  lbm_uint shift = 1 + (resume ? EXIT_RECORD_SIZE : 0);
  if (base + shift + argc >= ctx->K.size) bc_stack_error(ctx, base + argc);
  memmove(&K[base + shift], &K[base], argc * sizeof(lbm_uint));
  lbm_uint at = base;
  if (resume) at = push_exit_record(ctx, base, pc, fp, hdr, LBM_BC_RESUME);
  K[at] = fun;
  ctx->K.sp = at + 1 + argc;
  lbm_eval_apply_stacked(ctx, argc);
}

/****************************************************/
/* The interpreter loop                              */

static void bc_run(eval_context_t *ctx, lbm_uint fp, lbm_uint hdr, lbm_uint pc) {
  lbm_uint *K = ctx->K.data;
  lbm_uint  ksize = ctx->K.size;
  lbm_uint  sp = ctx->K.sp;
  lbm_uint  opbase;
  lbm_uint  budget = LBM_BC_BURST;
  bc_chunk_t c;
  c.self = ENC_SYM_NIL; // never a chunk: forces the first decode
  c.epoch = 0;

#define SYNC()        (ctx->K.sp = sp)
#define MALFORMED()   bc_malformed(ctx, sp, K[hdr + HDR_CHUNK])
#define PUSH(v)       do { lbm_value v_ = (v); if (sp >= ksize) bc_stack_error(ctx, sp); K[sp++] = v_; } while (0)
#define POP()         ((sp > opbase) ? K[--sp] : (MALFORMED(), ENC_SYM_NIL))
#define NEED_OPS(n)   do { if (sp < opbase + (n)) MALFORMED(); } while (0)
#define NEED_BYTES(n) do { if (pc + (n) > c.code_len) MALFORMED(); } while (0)
#define RD_U8()       (c.code[pc++])
#define RD_I8()       ((int8_t)c.code[pc++])
#define RD_U16()      (pc += 2, (lbm_uint)c.code[pc - 2] | ((lbm_uint)c.code[pc - 1] << 8))
#define RD_I16()      ((int16_t)RD_U16())
#define CONST(i)      (((i) < c.nconsts) ? c.consts[(i)] : (MALFORMED(), ENC_SYM_NIL))
#define LOCAL_IX(s)   (((s) < hdr - fp) ? fp + (s) : (MALFORMED(), (lbm_uint)0))
#define LOAD_FRAME()                                            \
  do {                                                          \
    if (K[hdr + HDR_CHUNK] != c.self || c.epoch != bc_epoch()) { \
      if (!decode_chunk(K[hdr + HDR_CHUNK], &c)) MALFORMED();   \
    }                                                           \
    if (hdr - fp != c.nlocals) MALFORMED();                     \
    opbase = hdr + FRAME_HDR_SIZE;                              \
  } while (0)
#define JUMP_TO(off)                                            \
  do {                                                          \
    lbm_int target_ = (lbm_int)pc + (off);                      \
    if (target_ < 0 || (lbm_uint)target_ >= c.code_len) MALFORMED(); \
    if ((off) < 0 && --budget == 0) {                           \
      sp = push_exit_record(ctx, sp, (lbm_uint)target_, fp, hdr, LBM_BC_CONTINUE); \
      SYNC();                                                   \
      ctx->app_cont = true;                                     \
      return;                                                   \
    }                                                           \
    pc = (lbm_uint)target_;                                     \
  } while (0)

  LOAD_FRAME();

  for (;;) {
    // Only near the end of the code is the exact instruction length
    // needed to bounds check the operands. Undefined opcodes end up in
    // the default case of the switch.
    if (pc + LBM_BC_MAX_INSTR_LEN > c.code_len) {
      if (pc >= c.code_len) MALFORMED();
      unsigned int len = lbm_bc_instr_len(c.code[pc]);
      if (len == 0) MALFORMED();
      NEED_BYTES(len);
    }
    uint8_t op = c.code[pc++];

    switch (op) {

      /* Constants and stack */
    case LBM_BC_PUSH_NIL: PUSH(ENC_SYM_NIL); break;
    case LBM_BC_PUSH_T:   PUSH(ENC_SYM_TRUE); break;
    case LBM_BC_PUSH_I8:  { lbm_int v = RD_I8(); PUSH(lbm_enc_i(v)); } break;
    case LBM_BC_PUSH_CONST: { lbm_uint i = RD_U8(); PUSH(CONST(i)); } break;
    case LBM_BC_PUSH_CONST_W: { lbm_uint i = RD_U16(); PUSH(CONST(i)); } break;
    case LBM_BC_POP: (void)POP(); break;
    case LBM_BC_DUP: { NEED_OPS(1); lbm_value v = K[sp - 1]; PUSH(v); } break;
    case LBM_BC_SLIDE: {
      lbm_uint n = RD_U8();
      NEED_OPS(n + 1);
      K[sp - 1 - n] = K[sp - 1];
      sp -= n;
    } break;

      /* Variables */
    case LBM_BC_GET_LOCAL: { lbm_uint s = RD_U8(); PUSH(K[LOCAL_IX(s)]); } break;
    case LBM_BC_SET_LOCAL: {
      lbm_uint s = RD_U8();
      lbm_uint ix = LOCAL_IX(s);
      K[ix] = POP();
    } break;
    case LBM_BC_GET_GLOBAL: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      if (!lbm_is_symbol(sym)) MALFORMED();
      if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) { // built-ins evaluate to themselves
        PUSH(sym);
        break;
      }
      lbm_value v;
      if (lbm_global_env_lookup(&v, sym)) {
        PUSH(v);
        break;
      }
      // Miss: let the evaluator evaluate the symbol (dynamic loading,
      // unbound variable error) and resume with the value pushed.
      sp = push_exit_record(ctx, sp, pc, fp, hdr, LBM_BC_RESUME);
      SYNC();
      ctx->curr_exp = sym;
      ctx->curr_env = ENC_SYM_NIL;
      ctx->app_cont = false;
      return;
    }
    case LBM_BC_SETQ_GLOBAL: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      NEED_OPS(1);
      if (!lbm_is_symbol(sym) || lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) MALFORMED();
      lbm_value *genv = lbm_get_global_env();
      lbm_uint ix = lbm_dec_sym(sym) & GLOBAL_ENV_MASK;
      lbm_value new_env = lbm_env_modify_binding(genv[ix], sym, K[sp - 1]);
      if (new_env == ENC_SYM_NOT_FOUND) {
        SYNC();
        lbm_set_error_reason((char*)lbm_error_str_variable_not_bound);
        lbm_eval_error(ENC_SYM_NOT_FOUND, sym);
      }
      genv[ix] = new_env;
    } break;
    case LBM_BC_DEFINE_GLOBAL: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      NEED_OPS(1);
      if (!lbm_is_symbol(sym)) MALFORMED();
      if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
        SYNC();
        lbm_set_error_reason((char*)lbm_error_str_built_in);
        lbm_eval_error(ENC_SYM_EERROR, sym);
      }
      SYNC(); // value on stack is a GC root
      lbm_value *genv = lbm_get_global_env();
      lbm_uint ix = lbm_dec_sym(sym) & GLOBAL_ENV_MASK;
      lbm_value new_env = lbm_env_set(genv[ix], sym, K[sp - 1]);
      if (lbm_is_symbol_merror(new_env)) {
        lbm_eval_gc();
        new_env = lbm_env_set(genv[ix], sym, K[sp - 1]);
        if (lbm_is_symbol_merror(new_env)) lbm_eval_error(ENC_SYM_MERROR, sym);
      }
      genv[ix] = new_env;
    } break;

      /* Control flow */
    case LBM_BC_JMP: { lbm_int off = RD_I16(); JUMP_TO(off); } break;
    case LBM_BC_JMP_NIL: {
      lbm_int off = RD_I16();
      if (lbm_is_symbol_nil(POP())) JUMP_TO(off);
    } break;
    case LBM_BC_JMP_NIL_KEEP: {
      lbm_int off = RD_I16();
      NEED_OPS(1);
      if (lbm_is_symbol_nil(K[sp - 1])) JUMP_TO(off); else sp--;
    } break;
    case LBM_BC_JMP_NNIL_KEEP: {
      lbm_int off = RD_I16();
      NEED_OPS(1);
      if (!lbm_is_symbol_nil(K[sp - 1])) JUMP_TO(off); else sp--;
    } break;

      /* Calls */
    case LBM_BC_CALL_FUND: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_uint argc = RD_U8();
      NEED_OPS(argc);
      lbm_uint s = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      if (SYMBOL_KIND(s) != SYMBOL_KIND_FUNDAMENTAL ||
          SYMBOL_IX(s) >= lbm_num_fundamentals) MALFORMED();
      SYNC();
      lbm_value res = call_with_gc(fundamental_table[SYMBOL_IX(s)], &K[sp - argc], argc, sym);
      sp -= argc;
      if (!fundamental_is_pure(SYMBOL_IX(s))) bc_mut_epoch ++;
      LOAD_FRAME(); // the fundamental may have mutated the chunk (setcar, ...)
      PUSH(res);
    } break;
    case LBM_BC_CALL_EXT: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_uint argc = RD_U8();
      NEED_OPS(argc);
      lbm_uint s = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
          SYMBOL_IX(s) >= lbm_get_max_extensions()) MALFORMED();
      extension_fptr f = extension_table[SYMBOL_IX(s)].fptr;
      if (!f) MALFORMED();
      SYNC();
      lbm_value res = call_with_gc(f, &K[sp - argc], argc, sym);
      sp -= argc;
      if (lbm_eval_handle_blocking_extension()) {
        // Context is blocked. On wake-up ctx->r is the result.
        sp = push_exit_record(ctx, sp, pc, fp, hdr, LBM_BC_RESUME);
        SYNC();
        return;
      }
      bc_mut_epoch ++;
      LOAD_FRAME();
      PUSH(res);
    } break;
    case LBM_BC_CALL_APPFUN: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_uint argc = RD_U8();
      NEED_OPS(argc);
      lbm_uint s = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      if (SYMBOL_KIND(s) != SYMBOL_KIND_APPFUN ||
          SYMBOL_IX(s) >= lbm_eval_num_apply_funs()) MALFORMED();
      // Build [exit record][sym][a1 .. an]. The apply-fun drops argc+1.
      lbm_uint base = sp - argc;
      lbm_uint shift = EXIT_RECORD_SIZE + 1;
      if (sp + shift >= ksize) bc_stack_error(ctx, sp);
      memmove(&K[base + shift], &K[base], argc * sizeof(lbm_uint));
      push_exit_record(ctx, base, pc, fp, hdr, LBM_BC_RESUME);
      K[base + EXIT_RECORD_SIZE] = sym;
      sp += shift;
      SYNC();
      lbm_eval_apply_fun(SYMBOL_IX(s), &K[sp - argc], argc, ctx);
      return;
    }
    case LBM_BC_CALL_GLOBAL:
    case LBM_BC_TAIL_CALL_GLOBAL:
    case LBM_BC_CALL:
    case LBM_BC_TAIL_CALL: {
      lbm_uint instr_pc = pc - 1;
      bool is_tail = (op == LBM_BC_TAIL_CALL_GLOBAL || op == LBM_BC_TAIL_CALL);
      lbm_value fun;
      lbm_uint argc;
      lbm_uint base;

      if (op == LBM_BC_CALL_GLOBAL || op == LBM_BC_TAIL_CALL_GLOBAL) {
        lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
        argc = RD_U8();
        NEED_OPS(argc);
        base = sp - argc;
        if (!lbm_is_symbol(sym)) MALFORMED();
        if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
          fun = sym; // built-in function symbol: apply generically
        } else if (!lbm_global_env_lookup(&fun, sym)) {
          // Miss: evaluate the symbol in the evaluator (dynamic
          // loading or unbound error), then retry this instruction.
          sp = push_exit_record(ctx, sp, instr_pc, fp, hdr, LBM_BC_CONTINUE);
          SYNC();
          ctx->curr_exp = sym;
          ctx->curr_env = ENC_SYM_NIL;
          ctx->app_cont = false;
          return;
        }
      } else {
        argc = RD_U8();
        NEED_OPS(argc + 1);
        base = sp - argc;
        fun = K[base - 1];
        // Drop the function slot by moving the arguments down.
        memmove(&K[base - 1], &K[base], argc * sizeof(lbm_uint));
        base --;
        sp --;
      }

      bc_chunk_t nc;
      bool callee_bc;
      if (fun == c.self && c.epoch == bc_epoch()) { // e.g. self recursion
        nc = c;
        callee_bc = true;
      } else {
        callee_bc = decode_chunk(fun, &nc);
      }

      if (!is_tail) {
        if (callee_bc) {
          if (--budget == 0) {
            // Charge the call: suspend before entering the callee.
            // Restore the stack shape [fun a1..an] for CALL so that
            // re-execution sees the same operands.
            if (op == LBM_BC_CALL) {
              memmove(&K[base + 1], &K[base], argc * sizeof(lbm_uint));
              K[base] = fun;
              sp ++;
            }
            sp = push_exit_record(ctx, sp, instr_pc, fp, hdr, LBM_BC_CONTINUE);
            SYNC();
            ctx->app_cont = true;
            return;
          }
          sp = push_frame(ctx, fun, &nc, base, argc,
                          lbm_enc_u(pc), lbm_enc_u(fp), lbm_enc_u(hdr));
          fp = base;
          hdr = base + nc.nlocals;
          pc = 0;
          c = nc;
          SYNC();
          LOAD_FRAME();
          break;
        }
        exit_apply(ctx, base, argc, fun, true, pc, fp, hdr);
        return;
      }

      // Tail call: the current frame is replaced.
      lbm_value ret_pc     = K[hdr + HDR_RET_PC];
      lbm_value caller_fp  = K[hdr + HDR_CALLER_FP];
      lbm_value caller_hdr = K[hdr + HDR_CALLER_HDR];
      memmove(&K[fp], &K[base], argc * sizeof(lbm_uint));
      sp = fp + argc;
      if (callee_bc) {
        sp = push_frame(ctx, fun, &nc, fp, argc, ret_pc, caller_fp, caller_hdr);
        hdr = fp + nc.nlocals;
        pc = 0;
        c = nc;
        SYNC();
        LOAD_FRAME();
        if (--budget == 0) {
          sp = push_exit_record(ctx, sp, 0, fp, hdr, LBM_BC_CONTINUE);
          SYNC();
          ctx->app_cont = true;
          return;
        }
        break;
      }
      // Non-bytecode callee: our frame is gone. Apply in the evaluator
      // and deliver the result straight to our caller.
      if (lbm_is_symbol_nil(caller_hdr)) {
        exit_apply(ctx, fp, argc, fun, false, 0, 0, 0);
      } else {
        exit_apply(ctx, fp, argc, fun, true,
                   lbm_dec_u(ret_pc), lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr));
      }
      return;
    }
    case LBM_BC_RETURN: {
      lbm_value r = POP();
      lbm_value ret_pc     = K[hdr + HDR_RET_PC];
      lbm_value caller_fp  = K[hdr + HDR_CALLER_FP];
      lbm_value caller_hdr = K[hdr + HDR_CALLER_HDR];
      sp = fp;
      if (lbm_is_symbol_nil(caller_hdr)) {
        SYNC();
        ctx->r = r;
        ctx->app_cont = true;
        return;
      }
      fp  = lbm_dec_u(caller_fp);
      hdr = lbm_dec_u(caller_hdr);
      pc  = lbm_dec_u(ret_pc);
      LOAD_FRAME();
      PUSH(r);
    } break;

      /* Inlined built-ins. i28 fast paths have exactly the semantics
         of arith_fold / compare in fundamental.c for two i operands. */
#define BINOP_FAST(FAST_EXPR, SYM)                                      \
      {                                                                 \
        NEED_OPS(2);                                                    \
        lbm_value a = K[sp - 2];                                        \
        lbm_value b = K[sp - 1];                                        \
        lbm_value r;                                                    \
        if (lbm_type_of(a) == LBM_TYPE_I && lbm_type_of(b) == LBM_TYPE_I) { \
          lbm_int x = lbm_dec_i(a); lbm_int y = lbm_dec_i(b);           \
          (void)x; (void)y;                                             \
          r = (FAST_EXPR);                                              \
        } else {                                                        \
          SYNC();                                                       \
          r = call_fundamental_ix(SYMBOL_IX(SYM), &K[sp - 2], 2);       \
        }                                                               \
        sp -= 2;                                                        \
        K[sp++] = r;                                                    \
      } break;
#define BOOL(e) ((e) ? ENC_SYM_TRUE : ENC_SYM_NIL)

      /* Arithmetic: i28 fast path, f32 fast path (f32 op f32 or f32 op
         i, as arith_fold promotes), otherwise the fundamental. The f32
         path still boxes its result but skips arith_fold. */
#define ARITH_FAST(OP, SYM)                                             \
      {                                                                 \
        NEED_OPS(2);                                                    \
        lbm_value a = K[sp - 2];                                        \
        lbm_value b = K[sp - 1];                                        \
        lbm_value r;                                                    \
        float fx, fy;                                                   \
        if (lbm_type_of(a) == LBM_TYPE_I && lbm_type_of(b) == LBM_TYPE_I) { \
          r = lbm_enc_i((lbm_int)((lbm_uint)lbm_dec_i(a) OP (lbm_uint)lbm_dec_i(b))); \
        } else if (bc_f32_pair(a, b, &fx, &fy)) {                       \
          float res = fx OP fy;                                         \
          SYNC();                                                       \
          r = bc_enc_f32(res);                                          \
        } else {                                                        \
          SYNC();                                                       \
          r = call_fundamental_ix(SYMBOL_IX(SYM), &K[sp - 2], 2);       \
        }                                                               \
        sp -= 2;                                                        \
        K[sp++] = r;                                                    \
      } break;

      /* Numerical comparison: i28 and f32 fast paths, no allocation. */
#define CMP_FAST(IOP, TEST, SYM)                                        \
      {                                                                 \
        NEED_OPS(2);                                                    \
        lbm_value a = K[sp - 2];                                        \
        lbm_value b = K[sp - 1];                                        \
        lbm_value r;                                                    \
        float fx, fy;                                                   \
        if (lbm_type_of(a) == LBM_TYPE_I && lbm_type_of(b) == LBM_TYPE_I) { \
          r = BOOL(lbm_dec_i(a) IOP lbm_dec_i(b));                      \
        } else if (bc_f32_pair(a, b, &fx, &fy)) {                       \
          r = BOOL(TEST(BC_CMP3(fx, fy)));                              \
        } else {                                                        \
          SYNC();                                                       \
          r = call_fundamental_ix(SYMBOL_IX(SYM), &K[sp - 2], 2);       \
        }                                                               \
        sp -= 2;                                                        \
        K[sp++] = r;                                                    \
      } break;

    case LBM_BC_ADD: ARITH_FAST(+, SYM_ADD)
    case LBM_BC_SUB: ARITH_FAST(-, SYM_SUB)
    case LBM_BC_MUL: ARITH_FAST(*, SYM_MUL)
    case LBM_BC_NUM_EQ: CMP_FAST(==, BC_CMP_EQ, SYM_NUMEQ)
    case LBM_BC_LT: CMP_FAST(<,  BC_CMP_LT, SYM_LT)
    case LBM_BC_GT: CMP_FAST(>,  BC_CMP_GT, SYM_GT)
    case LBM_BC_LE: CMP_FAST(<=, BC_CMP_LE, SYM_LEQ)
    case LBM_BC_GE: CMP_FAST(>=, BC_CMP_GE, SYM_GEQ)
    case LBM_BC_EQ: BINOP_FAST(BOOL(x == y), SYM_EQ)
    case LBM_BC_DIV:
    case LBM_BC_MOD: {
      NEED_OPS(2);
      SYNC();
      lbm_value r = call_fundamental_ix(SYMBOL_IX(op == LBM_BC_DIV ? SYM_DIV : SYM_MOD),
                                        &K[sp - 2], 2);
      sp -= 2;
      K[sp++] = r;
    } break;
    case LBM_BC_NOT: {
      NEED_OPS(1);
      K[sp - 1] = BOOL(lbm_is_symbol_nil(K[sp - 1]));
    } break;
    case LBM_BC_CAR:
    case LBM_BC_CDR: {
      NEED_OPS(1);
      lbm_value v = K[sp - 1];
      if (lbm_is_cons(v)) {
        K[sp - 1] = (op == LBM_BC_CAR) ? lbm_car(v) : lbm_cdr(v);
      } else {
        SYNC();
        K[sp - 1] = call_fundamental_ix(SYMBOL_IX(op == LBM_BC_CAR ? SYM_CAR : SYM_CDR),
                                        &K[sp - 1], 1);
      }
    } break;
    case LBM_BC_CONS: {
      NEED_OPS(2);
      SYNC(); // operands are GC roots
      lbm_value r = lbm_cons(K[sp - 2], K[sp - 1]);
      if (lbm_is_symbol_merror(r)) {
        lbm_eval_gc();
        r = lbm_cons(K[sp - 2], K[sp - 1]);
        if (lbm_is_symbol_merror(r)) lbm_eval_error(ENC_SYM_MERROR, ENC_SYM_CONS);
      }
      sp -= 2;
      K[sp++] = r;
    } break;

      /* Fused instructions (compiler peephole rules). Same semantics as
         the sequences they replace, including the i28 fast paths. */
    case LBM_BC_MOV_LOCAL: {
      lbm_uint d = RD_U8();
      lbm_uint src = RD_U8();
      lbm_uint di = LOCAL_IX(d);
      K[di] = K[LOCAL_IX(src)];
    } break;
    case LBM_BC_ADDI_LOCAL:
    case LBM_BC_SUBI_LOCAL: {
      lbm_uint d = RD_U8();
      lbm_uint src = RD_U8();
      lbm_int k = RD_I8();
      lbm_uint di = LOCAL_IX(d);
      lbm_value v = K[LOCAL_IX(src)];
      lbm_value r;
      if (lbm_type_of(v) == LBM_TYPE_I) {
        lbm_uint x = (lbm_uint)lbm_dec_i(v);
        r = lbm_enc_i((lbm_int)(op == LBM_BC_ADDI_LOCAL ? x + (lbm_uint)k : x - (lbm_uint)k));
      } else if (bc_is_f32(v)) {
        float fx = bc_dec_f32(v);
        float fk = (float)k;
        float res = (op == LBM_BC_ADDI_LOCAL) ? fx + fk : fx - fk;
        SYNC();
        r = bc_enc_f32(res);
      } else {
        PUSH(v);
        PUSH(lbm_enc_i(k));
        SYNC();
        r = call_fundamental_ix(SYMBOL_IX(op == LBM_BC_ADDI_LOCAL ? SYM_ADD : SYM_SUB),
                                &K[sp - 2], 2);
        sp -= 2;
      }
      K[di] = r;
    } break;
    case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
    case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
    case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
    case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL: {
      static const lbm_uint cmp_sym[5] = { SYM_LT, SYM_GT, SYM_LEQ, SYM_GEQ, SYM_NUMEQ };
      bool ll = op >= LBM_BC_JNLT_LL;
      unsigned int cmp = ll ? (unsigned int)(op - LBM_BC_JNLT_LL) : (unsigned int)(op - LBM_BC_JNLT_LI);
      lbm_uint as = RD_U8();
      lbm_value a = K[LOCAL_IX(as)];
      lbm_value b;
      if (ll) {
        lbm_uint bs = RD_U8();
        b = K[LOCAL_IX(bs)];
      } else {
        b = lbm_enc_i(RD_I8());
      }
      lbm_int off = RD_I16();
      bool res;
      float fx, fy;
      if (lbm_type_of(a) == LBM_TYPE_I && lbm_type_of(b) == LBM_TYPE_I) {
        lbm_int x = lbm_dec_i(a);
        lbm_int y = lbm_dec_i(b);
        switch (cmp) {
        case 0:  res = x <  y; break;
        case 1:  res = x >  y; break;
        case 2:  res = x <= y; break;
        case 3:  res = x >= y; break;
        default: res = x == y; break;
        }
      } else if (bc_f32_pair(a, b, &fx, &fy)) {
        int c3 = BC_CMP3(fx, fy);
        switch (cmp) {
        case 0:  res = BC_CMP_LT(c3); break;
        case 1:  res = BC_CMP_GT(c3); break;
        case 2:  res = BC_CMP_LE(c3); break;
        case 3:  res = BC_CMP_GE(c3); break;
        default: res = BC_CMP_EQ(c3); break;
        }
      } else {
        PUSH(a);
        PUSH(b);
        SYNC();
        lbm_value r = call_fundamental_ix(SYMBOL_IX(cmp_sym[cmp]), &K[sp - 2], 2);
        sp -= 2;
        res = !lbm_is_symbol_nil(r);
      }
      if (!res) JUMP_TO(off);
    } break;

    default:
      MALFORMED();
    }
  }

#undef SYNC
#undef MALFORMED
#undef PUSH
#undef POP
#undef NEED_OPS
#undef NEED_BYTES
#undef RD_U8
#undef RD_I8
#undef RD_U16
#undef RD_I16
#undef CONST
#undef LOCAL_IX
#undef LOAD_FRAME
#undef JUMP_TO
#undef BINOP_FAST
#undef ARITH_FAST
#undef CMP_FAST
#undef BOOL
}

/****************************************************/
/* Entry points                                      */

void lbm_bc_enter(eval_context_t *ctx, lbm_uint argc) {
  lbm_uint *K = ctx->K.data;
  lbm_uint base = ctx->K.sp - argc - 1; // index of fun
  lbm_value fun = K[base];
  bc_chunk_t c;
  if (!decode_chunk(fun, &c)) {
    lbm_set_error_reason((char*)bc_error_str_malformed);
    lbm_eval_error(ENC_SYM_EERROR, fun);
  }
  memmove(&K[base], &K[base + 1], argc * sizeof(lbm_uint));
  ctx->K.sp = push_frame(ctx, fun, &c, base, argc,
                         lbm_enc_u(0), lbm_enc_u(0), ENC_SYM_NIL);
  bc_run(ctx, base, base + c.nlocals, 0);
}

static void pop_exit_record(eval_context_t *ctx, lbm_uint *pc, lbm_uint *fp, lbm_uint *hdr) {
  lbm_uint *K = ctx->K.data;
  *hdr = lbm_dec_u(K[--ctx->K.sp]);
  *fp  = lbm_dec_u(K[--ctx->K.sp]);
  *pc  = lbm_dec_u(K[--ctx->K.sp]);
}

void lbm_bc_cont_continue(eval_context_t *ctx) {
  lbm_uint pc, fp, hdr;
  pop_exit_record(ctx, &pc, &fp, &hdr);
  bc_run(ctx, fp, hdr, pc);
}

void lbm_bc_cont_resume(eval_context_t *ctx) {
  lbm_uint pc, fp, hdr;
  pop_exit_record(ctx, &pc, &fp, &hdr);
  if (ctx->K.sp >= ctx->K.size) lbm_eval_error(ENC_SYM_STACK_ERROR, ENC_SYM_NIL);
  ctx->K.data[ctx->K.sp++] = ctx->r;
  bc_run(ctx, fp, hdr, pc);
}

#else
// Avoid an empty translation unit when LBM_USE_BYTECODE is not set.
typedef int lbm_eval_bc_unused_t;
#endif
