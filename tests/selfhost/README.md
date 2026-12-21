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

Status: 25 of 25 units compile, each through a program that uses it (so
xpr.express pulls in the whole compiler). Compiling is not running: nothing
here runs the compiled compiler yet. Known gaps in the stand-ins: no untyped
`var Buffer` parameters (TMemoryStream and the serial routines take a Char),
FileOpen/FileSeek always fail, GetFPCHeapStatus reads zero, StrToFloat of bad
text gives 0, BeginThread runs on ThreadSpawn and the Interlocked routines
are not atomic. `uses Foo` in Pascal finds `Foo.pas` before `Foo.xpr`, and
`SysUtils.Now` where the unit has no `Now` is Express's own `Now`.

Source changes made so far, where a rewrite was simpler than the feature:
* `xpr.dictionary.pas`: `xprHash(PByte(@k[1]), ...)`, as a typed `^Char` does
  not pass for a `PByte` parameter.
* `compiler/header.inc`: `xpr_DisableJIT` under `EXPRESS`: the low JIT is left out.
* `xpr.pascalparser.pas`: `IndexArgs() + XTree_Node(..)` for `IndexArgs() + [..]`,
  as Express types an array literal of class items by its own item class.
* `xpr.import.system.pas`: `DynLibs` in the implementation's uses, for LoadLibrary.
