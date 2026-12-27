unit JIT_x64_ffi;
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
  JIT_x64_ffi unit attempts to bridge the gap between our JIT and the native
  libraries by creating a thin trampoline to JIT compiled function bodies.

  In otherwords we need need to handle system ABI so that it's compatible with our VM.
  Specilizing towards our environment allows much faster callbacks than what libffi can provide.

  Tests show some 40x speedup over libffi that dispatches to the VM: 3.5 ns.

  Note that this is a limited trampoline for basetypes.
  - Floats
  - Ordinals
  - Pointers (anything that moves like a pointer)

  Anything complex should will fall back to libffi.

  Every call has a frame of its own, on the native stack: the function may be
  called by several threads at once, and may call itself through its pointer.
}
{$I header.inc}
{$hints off}
{$Q-}

interface

uses
  SysUtils, Math, xpr.Types, xpr.Bytecode, xpr.Interpreter, xpr.ffi, xpr.libffi, xpr.x64, JIT_x64;

// Native code that calls the JIT compiled body of a function (Data^.JitBodyPtr)
// with C's arguments. nil when its frame is too large.
function XprEmitTrampoline(Data: PXprClosureData): Pointer;

// For XprFreeClosure
procedure XprFreeJITCode(FuncPtr: Pointer);

implementation

const

  TRAMPOLINE_ALLOC_SIZE = 4000; // of the 64 arguments and 64 captures at most, too
  // Less than a page: on Windows, more would have to be touched in steps
  MAX_TRAMPOLINE_STACK  = 4000;
  MAX_TRAMPOLINE_ZEROED = 512;

// ---------------------------------------------------------------------------
// Low-level emit helpers
// ---------------------------------------------------------------------------

procedure EmitCallImm64(var E: TJitEmitter; Target: Pointer);
var Imm: Int64;
begin
  Imm := Int64(PtrInt(Target));
  E.WriteBytes([$49, $BA]);      // mov r10, imm64
  E.WriteBytes(@Imm, 8);
  E.WriteBytes([$41, $FF, $D2]); // call r10
end;

procedure EmitStoreReg(var E: TJitEmitter; SrcReg: EReg; Offset, Bytes: Int32);
begin
  case Bytes of
    1: E.MOV_Mem_Reg_i8 (rax, Offset, SrcReg);
    2: E.MOV_Mem_Reg_i16(rax, Offset, SrcReg);
    4: E.MOV_Mem_Reg_i32(rax, Offset, SrcReg);
  else E.MOV_Mem_Reg_i64(rax, Offset, SrcReg);
  end;
end;

procedure EmitStoreR8(var E: TJitEmitter; Offset, Bytes: Int32);
begin
  case Bytes of
    1: begin E.WriteBytes([$44, $88, $80]); E.WriteBytes(@Offset, 4); end;
    2: begin E.WriteBytes([$66, $44, $89, $80]); E.WriteBytes(@Offset, 4); end;
    4: begin E.WriteBytes([$44, $89, $80]); E.WriteBytes(@Offset, 4); end;
  else begin E.WriteBytes([$4C, $89, $80]); E.WriteBytes(@Offset, 4); end;
  end;
end;

procedure EmitStoreR9(var E: TJitEmitter; Offset, Bytes: Int32);
begin
  case Bytes of
    1: begin E.WriteBytes([$44, $88, $88]); E.WriteBytes(@Offset, 4); end;
    2: begin E.WriteBytes([$66, $44, $89, $88]); E.WriteBytes(@Offset, 4); end;
    4: begin E.WriteBytes([$44, $89, $88]); E.WriteBytes(@Offset, 4); end;
  else begin E.WriteBytes([$4C, $89, $88]); E.WriteBytes(@Offset, 4); end;
  end;
end;

// (r10 and r11 pass no arguments, in either convention)
procedure EmitStoreStack(var E: TJitEmitter; StackOff, DestOff, Bytes: Int32);
begin
  E.WriteBytes([$4C, $8B, $9C, $24]);   // mov r11, [rsp + StackOff]
  E.WriteBytes(@StackOff, 4);

  case Bytes of
    1: begin E.WriteBytes([$44, $88, $98]); E.WriteBytes(@DestOff, 4); end;
    2: begin E.WriteBytes([$66, $44, $89, $98]); E.WriteBytes(@DestOff, 4); end;
    4: begin E.WriteBytes([$44, $89, $98]); E.WriteBytes(@DestOff, 4); end;
  else begin E.WriteBytes([$4C, $89, $98]); E.WriteBytes(@DestOff, 4); end;
  end;
end;

// Clears a range of the frame that InitFrame would, by way of r11 = 0
procedure EmitZeroRange(var E: TJitEmitter; Range: Int64);
var Offset: Int32;
begin
  Offset := FrameZeroLo(Range);
  while Offset < FrameZeroHi(Range) do
  begin
    E.WriteBytes([$4C, $89, $98]); // mov [rax + Offset], r11
    E.WriteBytes(@Offset, 4);
    Inc(Offset, 8);
  end;
end;

// mov [rax + Offset], r10
procedure EmitStoreR10(var E: TJitEmitter; Offset: Int32);
begin
  E.WriteBytes([$4C, $89, $90]);
  E.WriteBytes(@Offset, 4);
end;

function XprEmitTrampoline(Data: PXprClosureData): Pointer;
const
  SHADOW = {$IFDEF WINDOWS}32{$ELSE}0{$ENDIF}; // below the frame, for whom we call
var
  Emitter: TJitEmitter;
  i, Offset, StoreSize, ResultAt, StackSize, StackArgs: Int32;
  IsFloat: Boolean;
  Imm: Int64;
  JumpAt: PByte;
  {$IFDEF WINDOWS}
  Win64Pos: Int32;
  {$ELSE}
  SysVInt, SysVFloat, SysVStack: Int32;
  {$ENDIF}
begin
  Result := nil;

  // The frame, the pointer's size that the VM keeps free behind it, and the
  // result. The return address is on the stack: 8 more align it to 16.
  ResultAt  := (Data^.FrameSize + SizeOf(Pointer) + 7) and not 7;
  StackSize := ((SHADOW + ResultAt + 8 + 15) and not 15) + 8;
  if StackSize > MAX_TRAMPOLINE_STACK then Exit;
  if (FrameZeroHi(Data^.Zero1) - FrameZeroLo(Data^.Zero1)) +
     (FrameZeroHi(Data^.Zero2) - FrameZeroLo(Data^.Zero2)) > MAX_TRAMPOLINE_ZEROED then Exit;
  StackArgs := StackSize + 8; // C's arguments on the stack, from rsp

  Result := AllocateExecutableMemory(TRAMPOLINE_ALLOC_SIZE);
  if Result = nil then Exit;
  Emitter.Init(Result, nil);

  // rax: the frame
  Emitter.WriteBytes([$48, $81, $EC]);          // sub rsp, StackSize
  Emitter.WriteBytes(@StackSize, 4);
  Emitter.WriteBytes([$48, $8D, $44, $24, SHADOW]); // lea rax, [rsp + SHADOW]

  // Made ready like bcNEWFRAME. The result starts as zero too
  if (Data^.Zero1 <> 0) or Data^.HasReturn then
    Emitter.WriteBytes([$45, $31, $DB]);        // xor r11d, r11d
  if Data^.Zero1 <> 0 then EmitZeroRange(Emitter, Data^.Zero1);
  if Data^.Zero2 <> 0 then EmitZeroRange(Emitter, Data^.Zero2);
  if Data^.HasReturn then
  begin
    EmitZeroRange(Emitter, PackFrameZero(ResultAt, ResultAt + 8));
    Emitter.WriteBytes([$4C, $8D, $90]);        // lea r10, [rax + ResultAt]
    Emitter.WriteBytes(@ResultAt, 4);
    EmitStoreR10(Emitter, Data^.RetOffset);
  end;

  for i := 0 to Data^.CaptureCount - 1 do
  begin
    Imm := Int64(PtrInt(Data^.CaptureRefs[i]));
    Emitter.WriteBytes([$49, $BA]);             // mov r10, imm64
    Emitter.WriteBytes(@Imm, 8);
    EmitStoreR10(Emitter, Data^.CaptureOffsets[i]);
  end;

  {$IFDEF WINDOWS}
  Win64Pos := 0;
  for i := 0 to Data^.ArgCount - 1 do
  begin
    // A ref arg arrives as a pointer in an GPR reg - always.
    IsFloat := (Data^.ArgTypes[i] in [xtSingle, xtDouble]) and (not Data^.ArgIsRef[i]);
    Offset  := Data^.ArgOffsets[i];

    // ref params are pointers.
    StoreSize := IfThen(Data^.ArgIsRef[i], SizeOf(Pointer), Data^.ArgSizes[i]);

    if Win64Pos < 4 then
    begin
      if IsFloat then
      begin
        if Data^.ArgTypes[i] = xtSingle then
          Emitter.MOVSS_Mem_XMM(rax, Offset, EXMMReg(Win64Pos))
        else
          Emitter.MOVSD_Mem_XMM(rax, Offset, EXMMReg(Win64Pos));
      end
      else
      begin
        case Win64Pos of
          0: EmitStoreReg(Emitter, rcx, Offset, StoreSize);
          1: EmitStoreReg(Emitter, rdx, Offset, StoreSize);
          2: EmitStoreR8 (Emitter,      Offset, StoreSize);
          3: EmitStoreR9 (Emitter,      Offset, StoreSize);
        end;
      end;
    end
    else
    begin
      EmitStoreStack(Emitter, StackArgs + 32 + (Win64Pos - 4) * 8, Offset, StoreSize);
    end;
    Inc(Win64Pos);
  end;

  {$ELSE}
  SysVInt   := 0;
  SysVFloat := 0;
  SysVStack := 0;

  for i := 0 to Data^.ArgCount - 1 do
  begin
    IsFloat := (Data^.ArgTypes[i] in [xtSingle, xtDouble]) and not Data^.ArgIsRef[i];
    Offset  := Data^.ArgOffsets[i];
    StoreSize := IfThen(Data^.ArgIsRef[i], SizeOf(Pointer), Data^.ArgSizes[i]);

    if IsFloat then
    begin
      if SysVFloat < 8 then
      begin
        if Data^.ArgTypes[i] = xtSingle then
          Emitter.MOVSS_Mem_XMM(rax, Offset, EXMMReg(SysVFloat))
        else
          Emitter.MOVSD_Mem_XMM(rax, Offset, EXMMReg(SysVFloat));
        Inc(SysVFloat);
      end
      else
      begin
        EmitStoreStack(Emitter, StackArgs + SysVStack * 8, Offset, StoreSize);
        Inc(SysVStack);
      end;
    end
    else
    begin
      if SysVInt < 6 then
      begin
        case SysVInt of
          0: EmitStoreReg(Emitter, rdi, Offset, StoreSize);
          1: EmitStoreReg(Emitter, rsi, Offset, StoreSize);
          2: EmitStoreReg(Emitter, rdx, Offset, StoreSize);
          3: EmitStoreReg(Emitter, rcx, Offset, StoreSize);
          4: EmitStoreR8 (Emitter,      Offset, StoreSize);
          5: EmitStoreR9 (Emitter,      Offset, StoreSize);
        end;
        Inc(SysVInt);
      end
      else
      begin
        EmitStoreStack(Emitter, StackArgs + SysVStack * 8, Offset, StoreSize);
        Inc(SysVStack);
      end;
    end;
  end;
  {$ENDIF}

  // --- Call the JIT Body -----------------------------------------------------
  {$IFDEF WINDOWS}
  Emitter.MOV_Reg_Reg(rcx, rax);
  Emitter.WriteBytes([$31, $D2]);               // xor edx, edx (no Ctx)
  {$ELSE}
  Emitter.MOV_Reg_Reg(rdi, rax);
  Emitter.WriteBytes([$31, $F6]);               // xor esi, esi (no Ctx)
  {$ENDIF}
  EmitCallImm64(Emitter, Data^.JitBodyPtr);

  // It left before its end: at a RET, or where the interpreter has to go on
  Emitter.WriteBytes([$85, $C0]);               // test eax, eax
  Emitter.WriteBytes([$74, $00]);               // jz
  JumpAt := Emitter.p;
  {$IFDEF WINDOWS}
  Emitter.WriteBytes([$41, $89, $C0]);          // mov r8d, eax
  Emitter.WriteBytes([$48, $8D, $54, $24, SHADOW]); // lea rdx, [rsp + SHADOW]
  Emitter.MOV_Reg_Imm64(rcx, Int64(PtrInt(Data)));
  {$ELSE}
  Emitter.WriteBytes([$89, $C2]);               // mov edx, eax
  Emitter.WriteBytes([$48, $89, $E6]);          // mov rsi, rsp
  Emitter.MOV_Reg_Imm64(rdi, Int64(PtrInt(Data)));
  {$ENDIF}
  EmitCallImm64(Emitter, @XprFinishCallback);
  (JumpAt - 1)^ := Byte(PtrInt(Emitter.p) - PtrInt(JumpAt));

  // --- Read Return Value straight from the stack -----------------------------
  if Data^.HasReturn then
  begin
    Emitter.WriteBytes([$48, $8D, $44, $24, SHADOW]); // lea rax, [rsp + SHADOW]
    Offset := ResultAt;

    case BaseJITType(Data^.RetType) of
      xtSingle:  Emitter.MOVSS_XMM_Mem(xmm0, rax, Offset);
      xtDouble:  Emitter.MOVSD_XMM_Mem(xmm0, rax, Offset);
      xtInt8:    Emitter.MOVSX_Reg_Mem_i8(rax, rax, Offset);
      xtUInt8:   Emitter.MOVZX_Reg_Mem_i8(rax, rax, Offset);
      xtInt16:   Emitter.MOVSX_Reg_Mem_i16(rax, rax, Offset);
      xtUInt16:  Emitter.MOVZX_Reg_Mem_i16(rax, rax, Offset);
      xtInt32:   Emitter.MOVSXD_Reg_Mem_i32(rax, rax, Offset);
      xtUInt32:  Emitter.MOV_Reg_Mem_i32(rax, rax, Offset); // Zero-extends to rax
    else
      Emitter.MOV_Reg_Mem_i64(rax, rax, Offset);
    end;
  end;

  Emitter.WriteBytes([$48, $81, $C4]);          // add rsp, StackSize
  Emitter.WriteBytes(@StackSize, 4);
  Emitter.RET;

  SetMemoryExecutable(Result, TRAMPOLINE_ALLOC_SIZE);
end;

procedure XprFreeJITCode(FuncPtr: Pointer);
begin
  FreeExecutableMemory(FuncPtr, TRAMPOLINE_ALLOC_SIZE);
end;

end.
