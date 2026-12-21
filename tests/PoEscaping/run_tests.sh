#!/bin/bash
cd "$(dirname "$0")"
cmd.exe /c "PoEscapingTest.exe -c test_results.txt"
cat test_results.txt
rm -f test_results.txt
