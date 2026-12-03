pdfs
====

Tester and regression tester for Cpdf.

Usage
-----

Uses the installed Cpdf.

1. Run `make` to build it. Requires OCaml to be installed.
2. Put some PDFs in `PDFTests` (one simple one is included)
3. Run `./cpdftest all >foo 2>&1` to run all tests on all files and capture the output
4. Run `./cpdftest testname all >foo 2>&1` to run a single test on all files and capture the output (run with no argument to list test names.)
5. Put a number instead of `all` to run only the first n tests.
6. Run `./clean` to clean up.

Results location
----------------

Results are written to `PDFResults` by default. To put them elsewhere:

`export CPDFTEST_DEST="/Volumes/External SSD/PDFResults"`

Full run
--------

`./cpdftest -full all` runs the ordinary tests and then the special ones
(merge, split, round trips and so on), which are not included in `all`.
`cpdftest` exits with code 1 if any command failed.

Regression testing
------------------

See `regression/README.md`.
