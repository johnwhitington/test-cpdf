Run `make` to make. Main tester must already have been built.

Compare installed cpdf2.8 (old) with installed cpdf (new) for one test on the
first file:

./reset; ./cpdfr cpdf2.8 -info 1

Compare all tests, including the special ones (merge, split, round trips...):

./reset; ./cpdfr cpdf2.8 '' 1

Give both executables explicitly (relative paths are fine):

./cpdfr ../../cpdf/cpdf cpdf2.8 -info all

Change number as appropriate, or use 'all'. Run ./cpdfr with no arguments for
options.

With -control, the old executable is run twice, to find outputs which differ
from run to run (random IDs, encryption salts...). Differences in those files
are then listed but not counted. Without it, they show up as differences.

The log diff and the list of differing files are in foo.diff, and a summary is
printed at the end. Exit code: 0 = no differences, 1 = differences, 2 = error.

Tests where the old executable says "unknown option" are new features, so they
are left out of the log diff (which compares ../oldfoo.filtered with
../newfoo.filtered) and their result files appearing only in the new results
are ignored. The summary gives the number of such tests.
