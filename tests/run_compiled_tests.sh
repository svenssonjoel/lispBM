#!/bin/bash

# Run the repl_tests with their functions compiled to bytecode.
#
# Each repl_tests/*.lisp is compiled with lbmc (utils/lbmc) and the
# compiled program is run in the REPL exactly like run_repl_tests.sh
# runs the original. Function definitions that lbmc cannot compile stay
# interpreted, so every test is still a complete program.
#
# Usage: ./run_compiled_tests.sh [--split] [--all] [--keep]
#   --split   use split output (.lisp + .lbc, code loaded with import)
#   --all     also run tests where no function was compiled
#             (by default these are only counted, they are identical to
#             the interpreted run)
#   --keep    keep the compiled test programs and print where they are

split=false
run_all=false
keep=false
for arg in "$@"; do
    case $arg in
        --split) split=true ;;
        --all)   run_all=true ;;
        --keep)  keep=true ;;
        *) echo "unknown option: $arg"; exit 2 ;;
    esac
done

success_count=0
expected_fail_count=0
unexpected_fail_count=0
not_compiled_count=0
lbmc_error_count=0
compiled_functions=0
failing_tests=()

# Tests that are expected to fail
expected_fails=("repl_tests/test_failure.lisp")

timeout_val=10

if [[ "$(uname -s)" == "Darwin" ]]; then
    TIMEOUT_CMD="gtimeout"
else
    TIMEOUT_CMD="timeout"
fi

# The REPL is built with LBM_USE_BYTECODE (always on, on the bytecode
# branch) and the on-device compiler, which the bc-compile tests use.
cd ../repl
make FEATURES="compiler" || exit 1
cd ../utils/lbmc
make || exit 1
cd ../../tests

LBMC=../utils/lbmc/lbmc
outdir=$(mktemp -d)

date=$(date +"%Y-%m-%d_%H-%M")
logfile="log_compiled_tests_${date}.log"
if $split; then
    echo "Compiled tests, split output (.lisp + .lbc)" | tee $logfile
else
    echo "Compiled tests, inline bytecode" | tee $logfile
fi

for fn in repl_tests/*.lisp
do
    base=$(basename $fn .lisp)

    # Compile
    if $split; then
        $LBMC -o $outdir/$base -i $outdir/$base.lbc $fn 2> $outdir/$base.lbmc.txt
        status=$?
        compiled=$outdir/$base.lisp
    else
        $LBMC $fn > $outdir/$base.lisp 2> $outdir/$base.lbmc.txt
        status=$?
        compiled=$outdir/$base.lisp
    fi
    if [ $status -ne 0 ]; then
        # lbmc's test parser does not handle every reader feature
        lbmc_error_count=$((lbmc_error_count+1))
        echo "lbmc error (not run): $fn: $(head -1 $outdir/$base.lbmc.txt)" | tee -a $logfile
        continue
    fi
    if $split; then
        n=$(grep -c "(list 'bytecode\|(bytecode \[" $compiled)
    else
        n=$(grep -c "(bytecode \[" $compiled)
    fi
    compiled_functions=$((compiled_functions+n))
    if [ "$n" = "0" ]; then
        not_compiled_count=$((not_compiled_count+1))
        if ! $run_all; then
            continue
        fi
    fi

    # Run, exactly as run_repl_tests.sh does
    ok=false
    fail_timeout=false
    $TIMEOUT_CMD $timeout_val ../repl/repl --terminate -s $compiled | grep 'SUCCESS' &> /dev/null
    res=$?
    if [ $res == 124 ]; then
        fail_timeout=true
    elif [ $res == 0 ]; then
        ok=true
    fi

    is_expected_fail=false
    for expected_fail in "${expected_fails[@]}"; do
        if [ "$fn" = "$expected_fail" ]; then
            is_expected_fail=true
            break
        fi
    done

    if $ok; then
        if $is_expected_fail; then
            echo "UNEXPECTED PASS: $fn (expected to fail)" | tee -a $logfile
            unexpected_fail_count=$((unexpected_fail_count+1))
        else
            success_count=$((success_count+1))
            echo "Test OK: $fn ($n compiled)"
        fi
    else
        if $is_expected_fail; then
            expected_fail_count=$((expected_fail_count+1))
            echo "Expected fail: $fn" | tee -a $logfile
        else
            unexpected_fail_count=$((unexpected_fail_count+1))
            failing_tests+=("$fn")
            if [ $fail_timeout == true ]; then
                echo "Timeout: $fn ($n compiled)" | tee -a $logfile
            else
                echo "FAIL: $fn ($n compiled)" | tee -a $logfile
            fi
        fi
    fi
done

{
    echo "Compiled functions: $compiled_functions"
    echo "Tests passed: $success_count"
    echo "Expected failures: $expected_fail_count"
    echo "Unexpected failures: $unexpected_fail_count"
    if $run_all; then
        echo "Tests with no compiled functions (run anyway): $not_compiled_count"
    else
        echo "Tests with no compiled functions (not run): $not_compiled_count"
    fi
    echo "Tests lbmc could not parse (not run): $lbmc_error_count"
} | tee -a $logfile

if [ $unexpected_fail_count -eq 0 ]; then
    echo "All tests completed as expected!"
else
    echo "There were $unexpected_fail_count unexpected test failures:"
    for t in "${failing_tests[@]}"; do echo "  $t"; done
fi

if $keep; then
    echo "Compiled test programs kept in $outdir"
else
    rm -rf $outdir
fi

[ $unexpected_fail_count -eq 0 ]
