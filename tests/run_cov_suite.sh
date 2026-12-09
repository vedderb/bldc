#!/bin/bash

./run_tests.sh

./run_tests64.sh

./run_c_unit.sh

./run_image_tests.sh

./run_repl_tests.sh

./run_sdl_tests.sh

./run_compiled_tests.sh

./run_compiled_tests.sh --split

./run_compiled_tests.sh --const

./run_compiled_image_tests.sh

./run_compiled_image_tests.sh --split

./run_compiled_image_tests.sh --const

./collect_coverage.sh
