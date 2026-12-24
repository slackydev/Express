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

Status: 29 of 29 units compile, each through a program that uses it (so
xpr.express pulls in the whole compiler), and the compiled compiler runs:

    RUN=1 ./cprobe tests/selfhost/hello.pas    # TExpress compiles and runs `print 1 + 2`: 3
    RUN=1 ./cprobe tests/selfhost/hello3.pas   # a few more scripts (ints, strings, floats, vars)
    RUN=1 ./cprobe tests/selfhost/hello_ffi.pas  # FFI: a script calls C's labs through @native: 42

To run it from your own host program: add the folders to the context's unit
search paths, which `{$I file}` also searches (after the including file's own
folder and `PascalIncludePaths`), then compile the program:

    Script := TExpress.Create();
    for Dir in ['compiler', 'compiler/includes', 'compiler/imports', 'compiler/backends',
                'compiler/ffi', 'compiler/extra', 'tests/selfhost/rtl'] do
      Script.Context.LibrarySearchPaths.Add(ExpandFileName(Dir));
    Script.CompileFile('tests/selfhost/hello.pas');
    Script.Run();

`tests/selfhost/rtl` stands in for FPC's units, so it must be on the path, and
`hello.pas` must be compiled as a file (CompileFile), so its `uses` are found.

A run takes about 6 seconds, most of it compiling the compiler. `DUMP=1` on
cprobe prints the intermediate code of what it compiled.

The running Express may compile it with its native JIT (`{$jit max}` at the
top of hello.pas): the output is the same, as for `examples/pi.xpr`,
`Shellsort.xpr` and `hemmingweight.xpr` given to CompileFile.
`hello_quicksort.pas` runs `examples/Quicksort.xpr`; `examples/cluster.xpr`
runs too, but takes many minutes (the script is interpreted by an
interpreter that is itself interpreted, and its low JIT is off).

Limits of the self-compiled Express (as a test, not for use):
* FFI works (libffi loaded through LoadLibrary, its routines called through
  the running Express's FFI). C calling back into the compiled Express reaches
  it, but its script does not get the arguments right yet. The source's own
  `cdecl` routines are only native pointers where C calls them: `header.inc`
  turns that off for the rest with `{$callbacks off}`;
* its native x64 JIT (`{$jit max}` in the script it runs) works: the code is
  emitted by the compiled Express into memory from the real mmap/VirtualAlloc
  (through `external` routines in rtl/baseunix.pas and rtl/windows.pas) and
  called through the running Express's FFI (`TJitMethod` is cdecl under
  `EXPRESS`); `hello_jit.pas` runs a JIT-compiled loop. The low JIT
  (superinstructions, which need labels and goto) is left out
  (`xpr_DisableLowJIT`), as are the JIT's FFI call stubs;
* Pascal objects are counted and collected here, not freed by hand as in FPC:
  `X.Free` gives up the reference `X` holds, and `Destroy` runs when the last
  one goes. Objects that refer to each other are collected without a `Destroy`.
  A `Move` of class references, or one kept in a plain `Pointer`, is not counted,
  so the units assign those one by one;
* native routines (IntToStr, ...) are the running Express's own functions
  called through a procedure pointer, which works for the ones tried;
* `uses xpr.Dictionary` first: with `xpr.Express` first the tokenizer's
  dictionary is set up with a bad hash function (a uses-order bug, not fixed).

On Windows the source uses `Windows` where it uses `dynlibs`, `BaseUnix` and
`SysCall` elsewhere; `rtl/windows.pas` stands in for it (libraries through
LoadLib, no console colours; clock and executable memory from kernel32). This was
checked by compiling and running hello.pas with the Windows defines on Linux,
not on Windows itself.

Known gaps in the stand-ins: no untyped
`var Buffer` parameters (TMemoryStream and the serial routines take a Char),
FileOpen/FileSeek always fail, GetFPCHeapStatus reads zero, StrToFloat of bad
text gives 0, BeginThread runs on ThreadSpawn. `uses Foo` in Pascal finds `Foo.pas` before `Foo.xpr`, and
`SysUtils.Now` where the unit has no `Now` is Express's own `Now`.
TryStrToInt64 takes `$FF` and `0xFF` hex, as FPC's does.

Source changes made so far, where a rewrite was simpler than the feature:
* `xpr.dictionary.pas`: `xprHash(PByte(@k[1]), ...)`, as a typed `^Char` does
  not pass for a `PByte` parameter.
* `compiler/header.inc`: `xpr_DisableLowJIT`, `xpr_NoFFIJIT`, `xpr_NoX64_FFI` and `xpr_NoNativeCall`
  under `EXPRESS`: the low JIT, the JIT's FFI stubs and the assembler are left out.
* `xpr.pascalparser.pas`: `IndexArgs() + XTree_Node(..)` for `IndexArgs() + [..]`,
  as Express types an array literal of class items by its own item class.
* `xpr.import.system.pas`: `DynLibs` in the implementation's uses, for LoadLibrary.
* `xpr.interpreter.pas`: under `EXPRESS` the FPC refcount hooks
  (`fpc_ansistr_incr_ref`, ...) are written in Pascal on the running Express's
  own strings and arrays, as there is no FPC runtime to link them from.
* `xpr.types.pas`: `TExternalProc`/`TExternalFunc` have no `cdecl` under
  `EXPRESS`: compiled by Express the natives are Express routines, and a
  `cdecl` routine type is a C routine there, called through the FFI (that is
  how `xpr.libffi.pas` calls libffi).
* `xpr.tree.pas` (CompileAST): `FreeLast` is a dynamic array indexed by
  `Ord(kind)`: a static array of records holding objects is not supported.
