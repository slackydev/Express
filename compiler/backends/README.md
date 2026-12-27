# Backends

What runs the intermediate code that the compiler makes of a program (`xpr.intermediate`,
joined by `xpr.linker`). Each backend has a folder of its own.

* `vm/` makes bytecode of it (`xpr.bytecodeemitter`) and runs that (`xpr.interpreter`),
  with its JIT for x64 (`JIT_x64`, `includes/interpreter.jitcode*.inc`).
* `native_x64/` makes executables for 64-bit Linux and Windows, straight of the intermediate
  code. `xpr.native.codegen` writes the machine code of the whole program
  (`xpr.native.image`), and `xpr.native.build` puts it behind a copy of the runtime. That is
  `xprstub.lpr`, compiled once by FPC: it has FPC's memory manager, and the same routines
  for strings, arrays and objects as the VM (`xpr.objects`, `imports/`), but no compiler
  and no interpreter. `main --build=<file> script.xpr` uses it.
  `xpr.native.callback` makes the pointers that libraries call back through. The runtime
  needs no libffi: how to call each routine of a library is in the code.
* `x64/` is no backend: `xpr.x64` writes x64 machine code, for all that need it.

These files are part of the larger project "Express" and are licensed under
the same terms as the main project.

Copyright 2026 Jarl K. Holta

See the LICENSE file in the project root for full license details.