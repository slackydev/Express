# Compiling Express with Express

The goal: Express's Pascal frontend compiles Express's own source (`compiler/`).
Not the source exactly as it is: where FPC is awkward, a reasonable rewrite of
the source is fine. This folder measures how far that gets.

* `cprobe.lpr` is a host that only compiles (`RUN=1` also runs): each argument
  prints `COMPILE-OK <file>` or `COMPILE-EXC <file> :: <error>`. Build it like
  `tests/pascal/probe.lpr` and run it from the repository root.
* `sweep.sh <cprobe> [unit.pas ...]` compiles every unit of `compiler/` (or the
  ones given) through a small program that `uses` it, and counts how many compile.
* `rtl/` is a stand-in for the FPC units the source uses (SysUtils, Classes,
  Math, Variants, ...): what the source needs, with simple bodies, written in
  Pascal for Express. `Variant` is a tagged record with `:=` conversions. Units
  the source names but does not need here are empty.

Strings: `compiler/header.inc` turns `{$zerobasedstrings off}` on, so `s[1]` is
the first character for Express as for FPC (FPC ignores the switch there, it is
its default). The stand-in units do the same.

Status: 6 of 25 units compile: xpr.utils, xpr.dictionary, xpr.tokenizer,
xpr.types, xpr.errors and ffi (25 of 25 parse; see `tests/pascal/parseprobe.lpr`).
Compiling xpr.vartypes now gets through xpr.compilercontext, ffi,
xpr.interpreter and xpr.intermediate into xpr.bytecodeemitter. The next
blockers: a `Variant + Variant` that picks the array `+` once xpr.types is in
scope (xpr.bytecodeemitter), `GetEvalRes` overloads (xpr.vartypes:316),
`OutOfRangeError` (xpr.types:618) and `MAP_ANON` (JIT_x64).

Source changes made so far, where a rewrite was simpler than the feature:
* `xpr.dictionary.pas`: `xprHash(PByte(@k[1]), ...)`, as a typed `^Char` does
  not pass for a `PByte` parameter.
