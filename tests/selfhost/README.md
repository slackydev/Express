# Compiling Express with Express

`xprc.pas` is a Pascal program, and Express's Pascal frontend compiles it: that is how
Express is built, once there is an `xprc` to start with (see the README of the project).

    xprc build -u "compiler;compiler/imports;compiler/extra;tests/selfhost/rtl" xprc.pas -o xprc2.exe

* `rtl/` stands in for the FPC units that the source uses (SysUtils, Classes, Math,
  Variants, ...): what the source needs, with simple bodies, written in Pascal for
  Express. `Variant` is a tagged record with `:=` conversions. Units that the source
  names but does not need here are empty.
* `sweep.sh <xprc> [unit.pas ...]` compiles every unit of `compiler/` (or the ones
  given) through a small program that `uses` it, and counts how many compile.
* `hello.pas`, `hello3.pas`, `hello_ffi.pas` and `hello_quicksort.pas` have the compiler
  in them, and use it: `xprc -u "compiler;compiler/imports;compiler/extra;tests/selfhost/rtl"
  tests/selfhost/hello.pas` is a compiler, compiled in memory, that compiles and runs a script.

An `xprc` made by Free Pascal and one made by Express write the same LLVM IR for the
same source, to the byte. If a change breaks that, one of the two compiles it wrong:

    xprc  emit -u "..." xprc.pas -o 1.ll
    xprc2 emit -u "..." xprc.pas -o 2.ll    # the same as 1.ll

What is different where Express compiles the source (`{$IFDEF EXPRESS}`):

* `compiler/header.inc` has `{$zerobasedstrings off}`, so `s[1]` is the first character
  for Express as for FPC, and `{$callbacks off}`: the source's own `cdecl` routines are
  Express functions, except where C calls them.
* Pascal objects are counted and collected here, not freed by hand as in FPC: `X.Free`
  gives up the reference `X` holds, and `Destroy` runs when the last one goes. A `Move`
  of class references, or one kept in a plain `Pointer`, is not counted.
* A string is shared until something needs its own: `UniqueString` before writing to
  `s[i]`, which FPC does by itself.

Known gaps in the stand-ins: no untyped `var Buffer` parameters (TMemoryStream takes a
Char), FileOpen/FileSeek always fail, StrToFloat of bad text gives 0.
