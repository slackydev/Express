# Backends

What runs the intermediate code that the compiler makes of a program (`xpr.intermediate`,
joined by `xpr.linker`). Each backend has a folder of its own.

* `vm/` makes bytecode of it (`xpr.bytecodeemitter`) and runs that (`xpr.interpreter`),
  with its JIT for x64 (`JIT_x64`, `includes/interpreter.jitcode*.inc`).
* `x64/` is no backend: `xpr.x64` writes x64 machine code, for all that need it.

These files are part of the larger project "Express" and are licensed under
the same terms as the main project.

Copyright 2026 Jarl K. Holta

See the LICENSE file in the project root for full license details.