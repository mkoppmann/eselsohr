# `process` in the tests

May the web tests depend on `process` to start the executable?

- Yes: the tests run the executable with arguments, an environment, and streams of their own.
- No: a shell script checks the executable, or nobody does.

Assumption: yes.
The package comes with GHC and is pinned already, because other dependencies use it, so nothing new is downloaded.
Only the test suite depends on it, not the libraries or the executable.
A script would need its own way to speak HTTP and to compare results, and would run apart from the other tests.

Changing it later means replacing one test module.

Relied on by: `v2/test-web/ExecutableTests.hs`.
