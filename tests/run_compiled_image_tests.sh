#!/bin/bash

# Run the image_tests with their functions compiled to bytecode.
#
# Each image_tests/*.lisp is compiled with lbmc (utils/lbmc), then run
# exactly like run_image_tests.sh does: the program is executed and
# saves an image, a fresh REPL loads the image and evaluates (main),
# which must print SUCCESS. Function definitions lbmc cannot compile
# stay interpreted.
#
# Usage: ./run_compiled_image_tests.sh [--split | --const] [--all] [--keep] [logfile]
#   --split   use split output (.lisp + .lbc, code loaded with import)
#   --const   place compiled functions in the constant heap
#             (@const-start/@const-end), so that after loading the image
#             the code runs from image memory (flash on a device)
#   --all     also run tests where no function was compiled
#   --keep    keep the compiled test programs and print where they are
#   logfile   where to write failures and the summary
#             (default: log_compiled_..._<date>.log)

split=false
const=false
run_all=false
keep=false
logfile=""
for arg in "$@"; do
    case $arg in
        --split) split=true ;;
        --const) const=true ;;
        --all)   run_all=true ;;
        --keep)  keep=true ;;
        --*) echo "unknown option: $arg"; exit 2 ;;
        *) logfile=$arg ;;
    esac
done
if $split && $const; then
    echo "--split and --const cannot be combined (imported .lbc code lives in RAM)"
    exit 2
fi

success_count=0
expected_fail_count=0
unexpected_fail_count=0
not_compiled_count=0
lbmc_error_count=0
compiled_functions=0
failing_tests=()

# Tests that are expected to fail
expected_fails=("image_tests/test_fail.lisp")

timeout_val=10

if [[ "$(uname -s)" == "Darwin" ]]; then
    TIMEOUT_CMD="gtimeout"
else
    TIMEOUT_CMD="timeout"
fi

# The REPL is built with LBM_USE_BYTECODE (always on, on the bytecode
# branch), the on-device compiler, which the bc-compile tests use, and
# coverage, so the release report includes the bytecode evaluator.
if [[ "$(uname -s)" == "Darwin" ]]; then
    MAKE_FEATURES="coverage 64 compiler"
else
    MAKE_FEATURES="coverage compiler"
fi
cd ../repl
make clean
make FEATURES="$MAKE_FEATURES" || exit 1
cd ../utils/lbmc
make || exit 1
cd ../../tests

LBMC=../utils/lbmc/lbmc
outdir=$(mktemp -d)
image=$outdir/image.lbm

date=$(date +"%Y-%m-%d_%H-%M")
if [ -z "$logfile" ]; then
    logfile="log_compiled_image_tests_${date}.log"
fi
if $split; then
    mode="split output (.lisp + .lbc)"
elif $const; then
    mode="inline bytecode in the constant heap"
else
    mode="inline bytecode"
fi
echo "Compiled image tests, $mode" | tee $logfile

for fn in image_tests/*.lisp
do
    base=$(basename $fn .lisp)
    compiled=$outdir/$base.lisp

    # Compile
    if $split; then
        $LBMC -o $outdir/$base -i $outdir/$base.lbc $fn 2> $outdir/$base.lbmc.txt
        status=$?
    else
        $LBMC $fn > $compiled 2> $outdir/$base.lbmc.txt
        status=$?
    fi
    if [ $status -ne 0 ]; then
        lbmc_error_count=$((lbmc_error_count+1))
        echo "lbmc error (not run): $fn: $(head -1 $outdir/$base.lbmc.txt)" | tee -a $logfile
        continue
    fi
    if $const; then
        # Each compiled definition is one line: wrap it in const mode.
        sed -i '/^(define [^ ]* (bytecode \[/{s/^/@const-start\n/;s/$/\n@const-end/}' $compiled
    fi
    n=$(grep -c "(list 'bytecode\|(bytecode \[" $compiled)
    compiled_functions=$((compiled_functions+n))
    if [ "$n" = "0" ]; then
        not_compiled_count=$((not_compiled_count+1))
        if ! $run_all; then
            continue
        fi
    fi

    # Run, exactly as run_image_tests.sh does
    ok=false
    fail_timeout=false
    rm -f $image
    $TIMEOUT_CMD $timeout_val ../repl/repl --image_file=$image --silent --terminate -s $compiled &> /dev/null
    if [ $? == 124 ]; then
        fail_timeout=true
    else
        $TIMEOUT_CMD $timeout_val ../repl/repl --image_file=$image --load_image --silent --terminate -e "(main)" | grep 'SUCCESS' &> /dev/null
        res=$?
        if [ $res == 0 ]; then
            ok=true
        elif [ $res == 124 ]; then
            fail_timeout=true
        fi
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
                echo "TIMEOUT: $fn ($n compiled)" | tee -a $logfile
            else
                echo "FAIL: $fn ($n compiled)" | tee -a $logfile
            fi
        fi
    fi
done
rm -f $image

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

# Collect the coverage data, one file per mode (see collect_coverage.sh)
if $split; then cov_mode=split; elif $const; then cov_mode=const; else cov_mode=inline; fi
cd ../repl
rm -f compiled_image_tests_${cov_mode}_cov.json
gcovr --filter ../src --gcov-ignore-parse-errors=negative_hits.warn --json compiled_image_tests_${cov_mode}_cov.json
cd ../tests

[ $unexpected_fail_count -eq 0 ]
