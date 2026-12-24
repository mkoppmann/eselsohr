# GHC version

Should Eselsohr 2 move from GHC 9.10.3 to a release that contains the fix of [GHC issue 26324](https://gitlab.haskell.org/ghc/ghc/-/issues/26324)?

With several capabilities, a thread that waits for a thunk under evaluation in another thread may never wake up.
The web test suite hung on this in about 1 of 130 runs.
The [notes of 9.12.4](https://downloads.haskell.org/ghc/9.12.4/docs/users_guide/9.12.4-notes.html) list the fix, and those of [9.12.5](https://downloads.haskell.org/ghc/9.12.5/docs/users_guide/9.12.5-notes.html) and [9.14.2](https://downloads.haskell.org/ghc/9.14.2/docs/users_guide/9.14.2-notes.html) further ones for the same mechanism.
There is no later release of 9.10.

- Stay with 9.10.3: the test suites and the server each use one capability.
- Move to 9.12.5 or 9.14.2: this changes the bounds, the freeze file, the pinned tools, and the setup on macOS.

Assumption: stay with 9.10.3.
The server already uses one capability, because it’s built without `-N`, and the test suites take about two seconds longer.

Moving later costs the same as moving now, and it becomes necessary once the server needs several cores.

Relied on by: [#543](https://github.com/mkoppmann/eselsohr/pull/543), which made the shared entry point of the test suites, `v2/test-support/Suite.hs`, run one test at a time.
