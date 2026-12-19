# Pascal frontend conformance

The Pascal frontend (`compiler/extra/xpr.pascalparser.pas`) aims to be close to
[Lape](https://github.com/nielsAD/lape), with some Oxygene-inspired syntax, without
changing the Express language. This folder measures that against Lape's own test suite.

* `lape_conformance.sh <host> [outdir]` fetches Lape at a pinned commit (MPL-2.0, not
  vendored), runs all 190 tests through `<host>`, and sorts them into PASS, WRONGOUT,
  EXC, CRASH, TIMEOUT and SKIP.
* `probe.lpr` is a minimal host for it: compile one file, run it, print `EXC: ...` on error.
* `lape_scope.txt` lists Lape tests left out by design, with the reason.
* `lape_baseline.txt` is the result on main at d885112: 29 pass, 5 wrong output,
  147 errors, 4 crashes, 5 skipped.

Out of scope by design: 1-indexed strings, Variant, WideString/UnicodeString, string
copy-on-write beyond literals, and Lape-only switches such as `{$autoobjectify}`.
`/` and `div` are the same operator, as in Oxygene.

Every Pascal change should report the new pass count and leave `tests/run_tests.xpr` unchanged.
