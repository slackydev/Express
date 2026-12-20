# Benchmark kernels

Small, self-contained kernels for checking the speed of the VM and the JIT. Each one exists in Express (`*.xpr`) and in Free Pascal (`fpc/*.pas`), and both versions use the same algorithm and sizes, so each one can be compared directly with native code.

Each script prints two lines:

```
ms  <kernel time in milliseconds>
chk <checksum>
```

The checksum has to match the FPC version (and be the same at every JIT level). The scripts start with `{$jit max}`. Change it to `{$jit low}` or `{$jit off}` to measure the other tiers.

## Kernels

| File | What it stresses | chk |
|---|---|---|
| xorshift | 64-bit shifts and xor in a tight loop | 6375040038 |
| mandel | float inner loop, `while` with `and` | 26853278 |
| sieve | Int8 array writes, nested loop | 1270607 |
| collatz | `while`, branches, `shr` | 837799 524 |
| hashmap | open addressing, random array access | 3500000 |
| qsort | recursion and array swaps (2M ints) | 8499864 |
| matmul | 300x300 doubles in flat arrays | 161994823.5 |
| life | `array of array of Int8` 2D indexing | 8318 |
| nbody | `ref array of record` field math | 120.510065905969 (*) |
| fib | plain recursive calls, fib(32) | 2178309 |
| closure | lambda call in a loop | 5114982720 |
| virtual | virtual method calls | 14062162080 |
| append | `a.Append(x)` 1M times | 500006577888 |
| strcat | `s := s + IntToStr(..)` 50k times | 194500 50000 |
| strcat_pluseq | the same with `s += ..` | 194500 50000 |

(*) nbody is chaotic over 500k steps, so the FPC result drifts away from this one in the last digits (they agree to about 1e-10 after 1000 steps).

## FPC reference

```
cd tests/bench/fpc
fpc -O2 -Cr- nbody.pas
```

This builds plain `-O2` code for the default x86-64 target: scalar SSE2 floats, with no vectorization and no AVX. `btimer.pas` provides the same `MarkTime()` in milliseconds. The float kernels (mandel, nbody, matmul) set `{$minfpconstprec 64}`. Without it, FPC stores literals like `3.0` as Single and its checksums come out less accurate than Express's.
