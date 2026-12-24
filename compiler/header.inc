(* basedefines *)
{$mode objfpc}{$H+}
{$zerobasedstrings off} // s[1] is the first char, also where Express compiles this source
{$IFDEF EXPRESS}
  // The native functions of the system library are `cdecl` for FPC, but here
  // they are called as Express functions, by their address in the bytecode
  {$callbacks off}
{$ENDIF}
{$modeswitch advancedrecords}
{$macro on}
{$inline on}

// needed for opcode size to fit in cacheline, much faster VM.
{$packenum 1}

// FPC default=4 on x64 it seems - optimal on x86-64 is 16 byte boundry
{$IFDEF CPU64}
  {$codealign jump=16}
  {$codealign varmin=16}
  {$codealign loop=32}
  {$codealign proc=32}
{$ENDIF}

{$IFDEF CPU32}
  {$codealign jump=4}
{$ENDIF}

// other
{$DEFINE colorize} // for debug outputs like tree
{$DEFINE xinline}  // inline internally where reasonable

// writelns where needed, like in the JIT for debugging
{.$DEFINE verbose}
{.$DEFINE verbose_ex}


// A call zeroes only the part of its frame that may be read before it is
// written (xpr.FrameInit). This fills the rest with garbage, so a variable
// that was missed fails at once instead of now and then. Slow, for testing.
{.$DEFINE xpr_PoisonFrames}

// Atomics of scripts take a lock where a 32-bit CPU or ARM needs one, to test
// that on x86-64. See xpr.inc.import.atomic.inc.
{.$DEFINE xpr_LockAtomics}


// -----------------------------------------------------------------------------
// JIT and FFI control below:
// -----------------------------------------------------------------------------

// Disables the JIT completely
{.$DEFINE xpr_DisableJIT}

// Disables fast callbacks for fully JITed functions..
// Avoids the VM when possible - 2x faster:
{.$DEFINE xpr_NoFFIJIT}

// No specialized 64bit FFI (always use libffi).
// This is ~10x faster than pure libffi + VM, ~5x faster than libffi + JIT
{.$DEFINE xpr_NoX64_FFI}

// Always libffi for calls of native functions, not xpr.nativecall (x64 only)
{.$DEFINE xpr_NoNativeCall}
{$IFNDEF CPUX86_64}
  {$DEFINE xpr_NoNativeCall}
{$ENDIF}

// ARM NEEDS ITS OWN MAGIC SAUSE, ARM JIT PERHAPS
{$IF NOT (Defined(CPUX86_64) or Defined(CPUI386))}
  {$DEFINE xpr_DisableJIT}
{$ENDIF}

// Disables only the low JIT: the superinstructions, which jump between the
// interpreter's own labels (goto and label addresses)
{.$DEFINE xpr_DisableLowJIT}

// Compiled by Express itself: the native JIT works (its code is written to
// memory from mmap/VirtualAlloc, reached through the FFI, and entered
// through a cdecl routine pointer), the low JIT does not (labels and goto
// are FPC's business). The JIT's FFI fast paths call back into routines
// that are bytecode there, so they are left out too.
{$IFDEF EXPRESS}
  {$DEFINE xpr_DisableLowJIT}
  {$DEFINE xpr_NoFFIJIT}
  {$DEFINE xpr_NoX64_FFI}
  {$DEFINE xpr_NoNativeCall} // it is in assembler
{$ENDIF}

// UNTESTED:
{$IFDEF UNIX}
{$DEFINE xpr_NoX64_FFI}
{$ENDIF}
