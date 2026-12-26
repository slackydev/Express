# Pascal frontend conformance

The Pascal frontend (`compiler/extra/xpr.pascalparser.pas`) aims to be close to
[Lape](https://github.com/nielsAD/lape), with some Oxygene-inspired syntax, without
changing the Express language. This folder measures that against Lape's own test suite.

* `lape_conformance.sh <host> [outdir]` fetches Lape at a pinned commit (MPL-2.0, not
  vendored), runs all 190 tests through `<host>`, and sorts them into PASS, WRONGOUT,
  EXC, CRASH, TIMEOUT and SKIP.
* `probe.lpr` is a minimal host for it: compile one file, run it, print `EXC: ...` on error.
* `parseprobe.lpr` only parses: it prints PARSE-OK or the first error for each file given. All 25
  units of `compiler/` parse (3 did before); compiling them is tracked in `tests/selfhost/`.
* `lape_scope.txt` lists Lape tests left out by design, with the reason.
* `regress/` holds our own Pascal regression tests (`name.pas` + expected `name.txt`);
  the runner includes them as `X_name`.
* `lape_baseline.txt` is the latest result. Lape suite: 29/190 on main at d885112,
  34/190 after phase 1 (no crashes left), 56/190 after properties and multi-index
  (Lape tests only; the `X_` regressions are counted separately). A script that ends in a
  runtime error (a failed Assert) counts as RUNERR; before that, 7 such tests counted as passes.
  56/190 with runtime errors counted, after `in` ranges, subranges and int bounds;
  64/190 after static arrays and auto-invoke; 68/190 after array helpers and list typing;
  71/190 after conditional compilation; 75/190 after record inheritance, record
  constants and static type methods; 79/190 after sets; 84/190 after list literals typed by their parameter; 88/190 after generic overloads and array helpers; 92/190 after Halt, record casts and procedure types; 93/190 (22 left out of scope: goto, fallthrough, strict pointers) after forward pointer types; 96/190 after inline var, top-level statements, FillMem and Copy; 100/190 after the array helpers (system/arrays.xpr, shared with Express); 101/190 after bound method pointers; 102/190 after real static arrays. Units (interface/implementation/initialization/finalization) and TObject left the Lape count unchanged at 102/190; their own regressions are X_units and X_exceptions. Qualified `Unit.Name` access (X_qualified_uses) also left it at 102/190. FPC syntax of Express's own source (advanced and variant records, `generic`/inline `specialize`, `(X as T)`, typed record constants, textual `{$I}`, `{$IF defined()}` decided with its `{$DEFINE}`s; X_fpc_syntax) left it at 102/190. What compiling Express's own units needed (unit cycles through
  the implementation, generic class and record methods written outside the type, class properties,
  `operator :=` conversions, WriteStr, `{$zerobasedstrings off}`, `System.Name`; X_selfhost_features)
  brought it to 103/190.
  `new T(...)`, multi-line `"..."` strings and `{$mode lape}` (strings count from 1; X_lape_mode) left the count unchanged.
  So did sets of an enum written in place, sets of 4 bytes, `operator +=`, `raise 'text'`, untyped var parameters and methods named `Write` (X_lape_gaps, X_set_sizes).
  Simba's containers, a list in a cast, indexed array properties and Lape's text of values under `{$mode lape}` (X_lape_containers, X_list_casts, X_record_properties, X_lape_text) brought it to 104/190.
  Outside `{$mode lape}` Lape prints a record as {X = 1}; lape_rewrite.py turns such expectations into Express's (1).
  Output is compared after trimming trailing whitespace, as Lape's own runner (lptest.pas) does.

Free Pascal's units (SysUtils, Classes, Math, StrUtils, Variants, TypInfo, ...) are in `system/rtl`, written in
Express; the `X_rtl_*` tests hold them to FPC's output. `goto` works within a list of statements and out of nested ones.

Out of scope by design: 1-indexed strings outside `{$mode lape}` (`{$zerobasedstrings off}` turns them on), string
copy-on-write beyond literals, and Lape-only switches such as `{$autoobjectify}`.
`/` and `div` are the same operator, as in Oxygene. Where a mode is set (`{$mode objfpc}`, `delphi`, `lape`, ...) `/` of two integers is a floating
point number, as in FPC and Lape, and `div` divides them as integers.

Every Pascal change should report the new pass count and leave `tests/run_tests.xpr` unchanged.
