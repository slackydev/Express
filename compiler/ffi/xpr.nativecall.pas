unit xpr.nativecall;
{
  Copyright 2026 Jarl K. Holta

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
}
{
  Calls a native function on x64 whose arguments are numbers and pointers.

  libffi works out where each argument goes on every call. Here that is done
  once, when the function is imported (see PlanNativeCall in xpr.ffi): each
  argument has a slot, and what is left is to load the slots and call.

  Slots of the System V convention: 0..5 the integer registers, 6..13 xmm0..7,
  then the stack. Of the Win64 one: 0..3 the registers, integer and xmm both,
  then the stack.

  Not when Express compiles itself: it has no assembler. libffi does it then,
  as on any other processor (xpr_NoNativeCall in header.inc).
}
{$I header.inc}

interface

const
  SYSV_INT_SLOTS   = 6;
  SYSV_FLOAT_SLOTS = 8;
  WIN64_SLOTS      = 4;
  MAX_STACK_SLOTS  = 16;
  MAX_NATIVE_SLOTS = SYSV_INT_SLOTS + SYSV_FLOAT_SLOTS + MAX_STACK_SLOTS;

type
  TNativeSlots = array[0..MAX_NATIVE_SLOTS - 1] of Int64;
  PNativeSlots = ^TNativeSlots;

  TNativeResult = record
    Int:   Int64;  // rax
    Float: Double; // xmm0, whose low half is a Single
  end;
  PNativeResult = ^TNativeResult;

{$IFNDEF xpr_NoNativeCall}
{$IFNDEF WINDOWS}
procedure CallSysV(Func: Pointer; Slots: PNativeSlots; StackCount, FloatCount: PtrInt; Res: PNativeResult);
{$ENDIF}
// (elsewhere it is there to be tested)
procedure CallWin64(Func: Pointer; Slots: PNativeSlots; StackCount: PtrInt; Res: PNativeResult);
  {$IFNDEF WINDOWS}ms_abi_default;{$ENDIF}
{$ENDIF}

implementation

{$IFNDEF xpr_NoNativeCall}
{$ASMMODE INTEL}

// Both have a frame of the compiler's making, with rbp, so that Windows can
// unwind an exception of the function through it. They change only registers
// that a call may change.

{$IFNDEF WINDOWS}
procedure CallSysV(Func: Pointer; Slots: PNativeSlots; StackCount, FloatCount: PtrInt; Res: PNativeResult); assembler;
var
  SavedRes, SavedFrame: Pointer;
asm
  mov   SavedRes, r8
  mov   SavedFrame, rsp
  mov   r11, rdi                    // Func
  mov   r10, rsi                    // Slots
  mov   eax, ecx                    // al: float registers used, for a C function with "..."

  lea   r9, [rdx*8 + 15]
  and   r9, -16
  sub   rsp, r9
  and   rsp, -16
@@Stack:
  test  rdx, rdx
  jz    @@Registers
  mov   r9, [r10 + rdx*8 + 13*8]
  mov   [rsp + rdx*8 - 8], r9
  dec   rdx
  jmp   @@Stack

@@Registers:
  test  eax, eax
  jz    @@Integers
  movsd xmm0, qword ptr [r10 + 48]
  movsd xmm1, qword ptr [r10 + 56]
  movsd xmm2, qword ptr [r10 + 64]
  movsd xmm3, qword ptr [r10 + 72]
  movsd xmm4, qword ptr [r10 + 80]
  movsd xmm5, qword ptr [r10 + 88]
  movsd xmm6, qword ptr [r10 + 96]
  movsd xmm7, qword ptr [r10 + 104]
@@Integers:
  mov   rdi, [r10]
  mov   rsi, [r10 + 8]
  mov   rdx, [r10 + 16]
  mov   rcx, [r10 + 24]
  mov   r8,  [r10 + 32]
  mov   r9,  [r10 + 40]
  call  r11

  mov   rcx, SavedRes
  mov   [rcx], rax
  movsd qword ptr [rcx + 8], xmm0
  mov   rsp, SavedFrame
end;
{$ENDIF}

procedure CallWin64(Func: Pointer; Slots: PNativeSlots; StackCount: PtrInt; Res: PNativeResult);
  {$IFNDEF WINDOWS}ms_abi_default;{$ENDIF} assembler;
var
  SavedRes, SavedFrame: Pointer;
asm
  mov   SavedRes, r9
  mov   SavedFrame, rsp
  mov   rax, rcx                    // Func
  mov   r10, rdx                    // Slots

  lea   r11, [r8*8 + 32 + 15]       // 32 bytes for the function to use
  and   r11, -16
  sub   rsp, r11
  and   rsp, -16
@@Stack:
  test  r8, r8
  jz    @@Registers
  mov   r11, [r10 + r8*8 + 3*8]
  mov   [rsp + r8*8 + 32 - 8], r11
  dec   r8
  jmp   @@Stack

@@Registers:
  movsd xmm0, qword ptr [r10]
  movsd xmm1, qword ptr [r10 + 8]
  movsd xmm2, qword ptr [r10 + 16]
  movsd xmm3, qword ptr [r10 + 24]
  mov   rcx, [r10]
  mov   rdx, [r10 + 8]
  mov   r8,  [r10 + 16]
  mov   r9,  [r10 + 24]
  call  rax

  mov   rcx, SavedRes
  mov   [rcx], rax
  movsd qword ptr [rcx + 8], xmm0
  mov   rsp, SavedFrame
end;
{$ENDIF}

end.
