#!/bin/bash
cd "$(dirname "$0")"
cmd.exe /c "ResourceStringCharCodesTest.exe -c test_results.txt"
cat test_results.txt
rm -f test_results.txt
