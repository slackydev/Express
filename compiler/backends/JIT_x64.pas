unit JIT_x64;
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
  JIT_x64 is a core unit for the Express x64 JIT backend to simply build
  x64 assembler on the go. If there are minimalist FPC units out there that
  already covers all these basics but for more backends then i am interested.

  Doing 1 backend isnt too much work, doing 2 or more is timeconsuming and tricky
}

{$I header.inc}
{$hints off}

interface

uses
  SysUtils,
  xpr.Types,
  xpr.Bytecode;

const
  GPR_POOL_HIGH = 6;  // last index of GPR_POOL. The allocator's masks are a byte
  GPR_MAX_VIPS  = 4;  // how many of them can hold one variable for the whole block

type
  EJccCondition = (
    jo, jno, jb, jae, je, jne, jbe, ja, js, jns, jp, jnp, jl, jge, jle, jg
  );

  ESetccCondition = (
    seto, setno, setb, setae, sete, setne, setbe, seta,
    sets, setns, setp, setnp, setl, setge, setle, setg
  );

  EReg = (
    rax, rcx, rdx, rbx, rsp, rbp, rsi, rdi,
    r8, r9, r10, r11, r12, r13, r14, r15
  );

  EXMMReg = (
    xmm0, xmm1, xmm2, xmm3, xmm4, xmm5, xmm6, xmm7
  );
  TXMMRegSet = set of EXMMReg;

  TJitEmitter = record
    p: PByte;

    // We should track actual size, and never allow direct Inc(p)
    // We can even store the size as a field in the pointer itself, effectively
    // Make it a TByteArray that is build BEFORE we allocate it as executable.
    //
    // Even after making it exec we actually keep the length stored in mem as
    // part of the exe, but share address offset by SizeOf(SizeInt). Nice for
    // Any moves, and mergers that may come later.

    ConstBase: PByte; // Cache the constants table pointer for compile-time baking
    procedure WriteBytes(const Bytes: array of Byte);
    procedure WriteBytes(AValue: Pointer; ASize: NativeInt); overload;
    procedure Init(StartPtr: PByte; AConstBase: PByte);
    function  CurrentPosition: PByte;

    // Control
    procedure Preamble;
    procedure Epilogue;
    procedure MOV_Reg_JitCtx(Reg: EReg);
    procedure CALL_RegAddr(AddrReg: EReg);
    procedure CMP_Reg_Mem_i64(Reg, BaseReg: EReg; Offset: Int32);
    procedure PreserveGPR;
    procedure RecoverGPR;
    procedure EmitRex(Reg, RM: EReg; W, Is8Bit: Boolean);
    procedure EmitModRM(Reg, RM: EReg; Disp32: Boolean);
    procedure EmitMem(Reg, Base: EReg; Offset: Int32);

    procedure Enc(Pre: Byte; W: Boolean; const Opc: array of Byte; Mode, Reg, RM: Byte; Offset: Int64);
    function  RexIndexed(W: Boolean; Reg: Byte; BaseReg, IndexReg: EReg): Byte;

    procedure RET;
    procedure NOP;

    // Integer moves
    procedure MOV_Reg_Imm64(Reg: EReg; Value: Int64);
    procedure MOV_Reg_Imm32(Reg: EReg; Value: Int32);
    procedure MOV_Reg_Reg(DestReg, SourceReg: EReg);
    procedure MOV_Reg_Mem_i8(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOVZX_Reg_Mem_i8(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOVZX_Reg_Mem_i16(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOVSX_Reg_Mem_i8(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOVSX_Reg_Mem_i16(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOVSXD_Reg_Mem_i32(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOVZX_Reg_Reg_u8(DestReg: EReg);
    procedure MOV_Reg_Mem_i32(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOV_Reg_Mem_i64(Reg, BaseReg: EReg; Offset: Int64);
    procedure MOV_Mem_Reg_i8(BaseReg: EReg; Offset: Int64; Reg: EReg);
    procedure MOV_Mem_Reg_i16(BaseReg: EReg; Offset: Int64; Reg: EReg);
    procedure MOV_Mem_Reg_i32(BaseReg: EReg; Offset: Int64; Reg: EReg);
    procedure MOV_Mem_Reg_i64(BaseReg: EReg; Offset: Int64; Reg: EReg);
    procedure MOV_RegAddr_Reg_i8(AddrReg, SourceReg: EReg);
    procedure MOV_RegAddr_Reg_i16(AddrReg, SourceReg: EReg);
    procedure MOV_RegAddr_Reg_i32(AddrReg, SourceReg: EReg);
    procedure MOV_RegAddr_Reg_i64(AddrReg, SourceReg: EReg);

    // Integer arithmetic
    procedure CQO;
    procedure INC_Mem8(BaseReg: EReg; Offset: Int64);
    procedure INC_Mem16(BaseReg: EReg; Offset: Int64);
    procedure INC_Mem32(BaseReg: EReg; Offset: Int64);
    procedure INC_Mem64(BaseReg: EReg; Offset: Int64);
    procedure INC_Reg(Reg: EReg);
    procedure ADD_Reg_Reg(DestReg, SourceReg: EReg);
    procedure ADD_Reg_Imm32(Reg: EReg; Value: Int32);
    procedure IMUL_Reg_Reg(DestReg, SourceReg: EReg);
    procedure IMUL_Reg_Reg_Imm32(DestReg, SourceReg: EReg; Value: Int32);
    procedure SUB_Reg_Reg(DestReg, SourceReg: EReg);
    procedure IDIV_Reg(SourceReg: EReg);
    procedure DIV_Reg(SourceReg: EReg);
    procedure AND_Reg_Reg(DestReg, SourceReg: EReg);
    procedure OR_Reg_Reg(DestReg, SourceReg: EReg);
    procedure XOR_Reg_Reg(DestReg, SourceReg: EReg);
    procedure SHL_Reg_CL(DestReg: EReg);
    procedure SHR_Reg_CL(DestReg: EReg);
    procedure SAR_Reg_CL(DestReg: EReg);
    procedure NEG_Reg(Reg: EReg);
    procedure SHL_Reg32_CL(DestReg: EReg);
    procedure SHR_Reg32_CL(DestReg: EReg);
    procedure SAR_Reg32_CL(DestReg: EReg);
    procedure Normalize_Int_Reg(Reg: EReg; BaseType: EExpressBaseType);
    procedure LEA_Reg_Disp(DestReg, BaseReg: EReg; Offset: Int32);
    function  JumpIfInFrame(AddrReg: EReg; Offset, Size: Int32): PInt32;
    procedure LEA_Reg_Mem(DestReg, BaseReg, IndexReg: EReg; Scale: Byte);
    procedure LEA_Indexed(DestReg, BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
    procedure EmitIndexed(Reg: Byte; BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
    procedure Load_Int_Indexed(BaseType: EExpressBaseType; DestReg, BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
    procedure Load_Float_Indexed(BaseType: EExpressBaseType; DestReg: EXMMReg; BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);

    // Float moves
    procedure MOVSD_XMM_XMM(DestReg, SourceReg: EXMMReg);
    procedure MOVSS_XMM_XMM(DestReg, SourceReg: EXMMReg);
    procedure MOVSD_RegAddr_XMM(AddrReg: EReg; SourceReg: EXMMReg);
    procedure MOVSS_RegAddr_XMM(AddrReg: EReg; SourceReg: EXMMReg);
    procedure MOVSD_XMM_Mem(DestReg: EXMMReg; BaseReg: EReg; Offset: Int64);
    procedure MOVSS_XMM_Mem(DestReg: EXMMReg; BaseReg: EReg; Offset: Int64);
    procedure MOVSD_Mem_XMM(BaseReg: EReg; Offset: Int64; SourceReg: EXMMReg);
    procedure MOVSS_Mem_XMM(BaseReg: EReg; Offset: Int64; SourceReg: EXMMReg);
    procedure CVTSS2SD_XMM_XMM(DestReg, SourceReg: EXMMReg);
    procedure CVTSD2SS_XMM_XMM(DestReg, SourceReg: EXMMReg);

    // Float arithmetic
    procedure ADDSD_XMM_XMM(D,S: EXMMReg);
    procedure MULSD_XMM_XMM(D,S: EXMMReg);
    procedure SUBSD_XMM_XMM(D,S: EXMMReg);
    procedure DIVSD_XMM_XMM(D,S: EXMMReg);
    procedure ADDSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
    procedure MULSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
    procedure SUBSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
    procedure DIVSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);

    procedure ADDSS_XMM_XMM(D, S: EXMMReg);
    procedure MULSS_XMM_XMM(D, S: EXMMReg);
    procedure SUBSS_XMM_XMM(D, S: EXMMReg);
    procedure DIVSS_XMM_XMM(D, S: EXMMReg);
    procedure ADDSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
    procedure MULSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
    procedure SUBSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
    procedure DIVSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);

    procedure ADDSX_XMM_XMM(D, S: EXMMReg; T: EExpressBaseType);
    procedure MULSX_XMM_XMM(D, S: EXMMReg; T: EExpressBaseType);
    procedure SUBSX_XMM_XMM(D, S: EXMMReg; T: EExpressBaseType);
    procedure DIVSX_XMM_XMM(D, S: EXMMReg; T: EExpressBaseType);
    procedure ADDSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
    procedure MULSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
    procedure SUBSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
    procedure DIVSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);

    procedure XORPS_XMM_XMM(D, S: EXMMReg);
    procedure UCOMISD_XMM_XMM(Reg1, Reg2: EXMMReg);
    procedure UCOMISS_XMM_XMM(Reg1, Reg2: EXMMReg);
    procedure CVTSI2SD_XMM_Reg(DestReg: EXMMReg; SourceReg: EReg);
    procedure CVTU64_XMM_Reg(DestReg: EXMMReg; SourceReg, Tmp1, Tmp2: EReg; IsSingle: Boolean);
    procedure CVTSI2SS_XMM_Reg32(DestReg: EXMMReg; SourceReg: EReg);
    procedure CVTSI2SS_XMM_Reg64(DestReg: EXMMReg; SourceReg: EReg);

    // Control flow
    procedure CMP_Reg_Imm32(Reg: EReg; Value: Int32);
    procedure CMP_Reg_Reg(Reg1, Reg2: EReg);
    procedure TEST_Reg_Reg(Reg1, Reg2: EReg);
    procedure TEST_Reg8_Reg8(Reg: EReg);
    function  Jcc_Rel32(Condition: EJccCondition): PInt32;
    function  JMP_Rel32: PInt32;
    procedure SETcc(Condition: ESetccCondition; DestReg: EReg);

    // High-level helpers
    procedure Load_Int_Operand(const arg: TOperand; Reg: EReg);
    procedure Store_Int_Result(const arg: TOperand; Reg: EReg);
    procedure Load_Float_Operand(const arg: TOperand; Reg: EXMMReg; TmpReg: EReg = rbp);
    procedure Store_Float_Result(const arg: TOperand; Reg: EXMMReg);
    procedure Store_Int_Result_To_Addr(const arg: TOperand; ValueReg, AddrReg: EReg; Offset: Int32 = 0);
    procedure Store_Float_Result_To_Addr(const arg: TOperand; ValueReg: EXMMReg; AddrReg: EReg; Offset: Int32 = 0);
  end;
  PJitEmitter = ^TJitEmitter;

  TXMMRegState = record
    IsDirty: Boolean;
    VarArg:  TOperand;
  end;

  TVarFrequency = record
    Count:   Integer;
    VarInfo: TOperand;
  end;
  TVarFrequencyArray = array of TVarFrequency;

  TVIPMapEntry = record
    VarInfo: TOperand;
    Reg:     EXMMReg;
  end;
  TVIPMap = array of TVIPMapEntry;

  TXMMRegisterAllocator = record
  private
    Regs:         array[EXMMReg] of TXMMRegState;
    VIPMap:       TVIPMap;
    Emitter:      PJitEmitter;
    SpillCounter: Integer;

    procedure Unset(Reg: EXMMReg);
    function  Isset(Reg: EXMMReg): Boolean;
    function  isEqual(Reg: EXMMReg; Operand: TOperand): Boolean;
    procedure Spill(Reg: EXMMReg);
    function  FindVIP(Operand: TOperand; out Reg: EXMMReg): Boolean;
    function  FindFree(out Reg: EXMMReg): Boolean;
    function  Evict(Exclude: TXMMRegSet = []): EXMMReg;
  public
    procedure Init(AEmitter: PJitEmitter);
    procedure AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
    procedure SpillAliased(const Aliased: TFrameRanges);
    procedure ForgetAliased(const Aliased: TFrameRanges);
    function  DirtyLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
    function  CachedLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
    function  IsVIPReg(Reg: EXMMReg): Boolean;
    procedure Drop(Reg: EXMMReg);
    function  FindReg(Offset: PtrInt; out Reg: EXMMReg): Boolean;
    function  Take(Offset: PtrInt; out Reg: EXMMReg): Boolean;
    function  GetFreeScratch(MarkAsUsed: Boolean = False; Exclude: TXMMRegSet = []): EXMMReg;
    function  GetReg(const arg: TOperand; Exclude: TXMMRegSet = []): EXMMReg;
    function  Allocate(): EXMMReg;
    procedure SetResult(Reg: EXMMReg; const dest_arg: TOperand);
    procedure SpillAllDirty;
    procedure ClearAllConst;
    procedure InvalidateAll;
    procedure InvalidateAllIncludingVIP;
  end;

  TGPRSlot = record
    IsSet  : Boolean;
    IsDirty: Boolean;
    Offset : Int64;
    Pos    : EMemPos;
    BType  : EExpressBaseType;
  end;

  TGPRRegAllocator = record
  private
    Slots     : array[0..GPR_POOL_HIGH] of TGPRSlot;
    VIPCount  : Integer;
    VIPOffsets: array[0..GPR_MAX_VIPS-1] of Int64;
    VIPPos    : array[0..GPR_MAX_VIPS-1] of EMemPos;
    VIPBTypes : array[0..GPR_MAX_VIPS-1] of EExpressBaseType;
    Emitter   : PJitEmitter;

    function  IdxOf(Reg: EReg): Integer; inline;
    function  FindCached(Offset: Int64; APos: EMemPos): Integer;
    function  VIPSlotOf(Offset: Int64; APos: EMemPos): Integer;
    procedure SpillSlot(Idx: Integer);
    procedure ClearSlotAt(Idx: Integer);
    function  AllocSlot(ExclMask: Byte): Integer;
  public
    procedure Init(AEmitter: PJitEmitter);
    procedure AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
    procedure SpillAliased(const Aliased: TFrameRanges);
    procedure ForgetAliased(const Aliased: TFrameRanges);
    function  DirtyLocal(Idx: Int32; out Reg: EReg; out Local: TOperand): Boolean;
    function  CachedLocal(Idx: Int32; out Reg: EReg; out Local: TOperand): Boolean;
    function  GetReg(const arg: TOperand; ExclMask: Byte = 0): EReg;
    function  GetResultReg(const dest: TOperand; ExclMask: Byte = 0): EReg;
    function  GetScratch(ExclMask: Byte = 0): EReg;
    procedure SetResult(Reg: EReg; const dest: TOperand; Extended: Boolean = False);
    procedure SpillAll;
    procedure InvalidateAll;
    procedure InvalidateAllIncludingVIP;
    procedure RestoreVIPs;
    function  Take(Offset: Int64; out Reg: EReg): Boolean;
    procedure ForgetLocalRange(Offset, Size: Int64);
    procedure ClearSlot(Reg: EReg);
    procedure ForceEvict(Reg: EReg);
    function  HeldLocal(Idx: Int32; out Offset: Int64): Boolean;
    procedure Drop(Idx: Int32);
    function  MaskOf(Reg: EReg): Byte; inline;
    function  IsVIPReg(Reg: EReg): Boolean;
    function  IsSlotDirty(Reg: EReg): Boolean;
  end;

const
  PROT_READ  = $1;
  PROT_WRITE = $2;
  PROT_EXEC  = $4;
  MAP_PRIVATE   = $0002;
  MAP_ANONYMOUS = $1000;
  MAP_FAILED    = Pointer(-1);

  // Where the Preamble keeps the JIT context (the block's second argument),
  // relative to rsp inside the block: the skipped first push.
  {$IFDEF WINDOWS}
  JIT_CTX_SLOT = 64 + 48;
  {$ELSE}
  JIT_CTX_SLOT = 48;
  {$ENDIF}

function BaseJITType(BaseType: EExpressBaseType): EExpressBaseType;
function AllocateExecutableMemory(Size: SizeInt): Pointer;
function SetMemoryExecutable(Address: Pointer; Size: SizeInt): Boolean;
procedure FreeExecutableMemory(Address: Pointer; Size: SizeInt);

implementation

uses
  xpr.Utils, Math, ctypes
  {$IFDEF WINDOWS}, Windows {$ENDIF}
  {$IFDEF UNIX}, BaseUnix, SysCall {$ENDIF};

const
  GPR_POOL: array[0..GPR_POOL_HIGH] of EReg = (rax, rcx, rdx, rsi, rdi, r14, r15);
  GPR_VIP_IDX_START = 3;

// ---------------------------------------------------------------------------

function BaseJITType(BaseType: EExpressBaseType): EExpressBaseType;
begin
  case BaseType of
    xtSingle, xtDouble: Result := BaseType;
    xtInt8..xtInt64:    Result := BaseType;
    xtUInt8..xtUInt64:  Result := BaseType;
    xtAnsiChar:         Result := xtUInt8;  // Int(c) is 0 to 255
    xtUnicodeChar:      Result := xtUInt16;
    xtBool:             Result := xtUInt8;
    xtPointer:          Result := xtInt64;
    xtArray:            Result := xtInt64;
    xtAnsiString:       Result := xtInt64;
    xtUnicodeString:    Result := xtInt64;
    xtClass, xtMethod:  Result := xtInt64;
  else
    Result := xtUnknown;
  end;
end;

// The mapping starts with a small header holding its size, so it can be
// released later without the caller tracking the size.
const
  EXEC_PAGE_SIZE   = 4096;
  EXEC_HEADER_SIZE = 16;

function AllocateExecutableMemory(Size: SizeInt): Pointer;
var Base: Pointer;
begin
  Result := nil;
  if Size = 0 then Exit;
  Size := ((Size + EXEC_HEADER_SIZE + EXEC_PAGE_SIZE - 1) div EXEC_PAGE_SIZE) * EXEC_PAGE_SIZE;
  {$IFDEF WINDOWS}
  Base := VirtualAlloc(nil, Size, MEM_COMMIT or MEM_RESERVE, PAGE_READWRITE);
  if Base = nil then Exit;
  {$ELSE}
  Base := fpmmap(nil, Size, PROT_READ or PROT_WRITE, MAP_PRIVATE+MAP_ANON, -1, 0);
  if Base = MAP_FAILED then begin WriteLn('JIT mmap failed: ', fpgeterrno); Exit; end;
  {$ENDIF}
  PSizeInt(Base)^ := Size;
  Result := Base + EXEC_HEADER_SIZE;
end;

function SetMemoryExecutable(Address: Pointer; Size: SizeInt): Boolean;
{$IFDEF WINDOWS} var OldProtect: DWORD; {$ENDIF}
var Base: Pointer;
begin
  Result := False;
  if (Address = nil) or (Size = 0) then Exit;
  // protection works on whole pages: start at the page holding Address
  Base := Pointer(PtrUInt(Address) and not PtrUInt(EXEC_PAGE_SIZE - 1));
  Size := Size + (Address - Base);
  {$IFDEF WINDOWS}
  Result := VirtualProtect(Base, Size, PAGE_EXECUTE_READ, @OldProtect);
  {$ELSE}
  Result := (fpmprotect(Base, Size, PROT_READ or PROT_EXEC) = 0);
  {$ENDIF}
end;

// Size is ignored: the real size is read from the header that
// AllocateExecutableMemory wrote.
procedure FreeExecutableMemory(Address: Pointer; Size: SizeInt);
var Base: Pointer;
begin
  if Address = nil then Exit;
  Base := Address - EXEC_HEADER_SIZE;
  {$IFDEF WINDOWS} VirtualFree(Base, 0, MEM_RELEASE);
  {$ELSE}          fpmunmap(Base, PSizeInt(Base)^);
  {$ENDIF}
end;

// ===========================================================================
// TJitEmitter
// ===========================================================================

procedure TJitEmitter.Init(StartPtr: PByte; AConstBase: PByte); 
begin 
  p := StartPtr; 
  ConstBase := AConstBase; 
end;
function  TJitEmitter.CurrentPosition: PByte; begin Result := p; end;

procedure TJitEmitter.WriteBytes(const Bytes: array of Byte);
var len: Integer;
begin
  len := Length(Bytes);
  if len > 0 then begin System.Move(Bytes[0], p^, len); Inc(p, len); end;
end;

procedure TJitEmitter.WriteBytes(AValue: Pointer; ASize: NativeInt);
begin
  if ASize > 0 then begin System.Move(AValue^, p^, ASize); Inc(p, ASize); end;
end;

// Helper for minimal GPR presevation (Windows, over preserves on Linux, which still ofc works)
procedure TJitEmitter.PreserveGPR;
begin
  WriteBytes([$53,$55,$56,$57]);  // 4 non REX must be preserved.
end;

procedure TJitEmitter.RecoverGPR;
begin
  WriteBytes([$5F,$5E,$5D,$5B]);  // 4 non REX must be recovered.
end;

// General preamble for the JIT, highly conservative, not really needed to be
// this conservative..
procedure TJitEmitter.Preamble;
begin
  // The first slot is the one the epilogue skips: it holds the second
  // argument (the interpreter's JitCtx) for native calls, at JIT_CTX_SLOT.
  {$IFDEF WINDOWS}
  WriteBytes([$52,$41,$56,$41,$57,$53,$55,$56,$57]);  // Push 7 regs (56 bytes) ctx(rdx), r14, r15, rbx, rbp, rsi, rdi
  {$ELSE}
  WriteBytes([$56,$41,$56,$41,$57,$53,$55,$56,$57]);  // Push 7 regs (56 bytes) ctx(rsi), r14, r15, rbx, rbp, rsi, rdi
  {$ENDIF}
  {$IFDEF WINDOWS}
  WriteBytes([$48, $83, $EC, $40]);           // sub rsp, 64 (32 for XMM + 32 shadow)
  WriteBytes([$0F, $29, $74, $24, $20]);      // movaps [rsp+32], xmm6
  WriteBytes([$0F, $29, $7C, $24, $30]);      // movaps [rsp+48], xmm7
  WriteBytes([$48, $89, $CB]);                // mov rbx, rcx
  {$ELSE}
  WriteBytes([$48, $89, $FB]);                // mov rbx, rdi
  {$ENDIF}
end;

// mov Reg, [rsp + JIT_CTX_SLOT]
procedure TJitEmitter.MOV_Reg_JitCtx(Reg: EReg);
begin
  WriteBytes([$48, $8B, $84 + (Ord(Reg) shl 3), $24]); // rsp base needs a SIB byte
  WriteBytes([Byte(JIT_CTX_SLOT), 0, 0, 0]);
end;

// call qword [AddrReg]  (AddrReg is not rsp or rbp)
procedure TJitEmitter.CALL_RegAddr(AddrReg: EReg);
begin
  WriteBytes([$FF, $10 + Ord(AddrReg)]);
end;

// cmp Reg, qword [BaseReg + Offset]  (BaseReg is not rsp)
procedure TJitEmitter.CMP_Reg_Mem_i64(Reg, BaseReg: EReg; Offset: Int32);
begin Enc(0, True, [$3B], 2, Ord(Reg), Ord(BaseReg), Offset); end;

// This mirrors the current Preamble
procedure TJitEmitter.Epilogue;
begin
  {$IFDEF WINDOWS}
  WriteBytes([$0F, $28, $74, $24, $20]);   // movaps xmm6, [rsp+32]
  WriteBytes([$0F, $28, $7C, $24, $30]);   // movaps xmm7, [rsp+48]
  WriteBytes([$48, $83, $C4, $40]);        // add rsp, 64
  {$ENDIF}
  WriteBytes([$5F,$5E,$5D,$5B,$41,$5F,$41,$5E]);   // pop rdi,rsi,rbp,rbx,r15,r14  (no pop rax)
  WriteBytes([$48,$83,$C4,$08]);           // add rsp, 8  (skip the pushed rax slot)
  WriteBytes([$C3]);                       // ret
end;


// The REX prefix of an instruction with the registers Reg and RM, if it needs one
procedure TJitEmitter.EmitRex(Reg, RM: EReg; W: Boolean; Is8Bit: Boolean);
var rex: Byte; need: Boolean;
begin
  rex := $40;
  if W then rex := rex or $08;
  if Ord(Reg) >= 8 then rex := rex or $04;
  if Ord(RM)  >= 8 then rex := rex or $01;
  need := (rex <> $40) or W or (Is8Bit and ((Ord(Reg) >= 4) or (Ord(RM) >= 4)));
  if need then WriteBytes([rex]);
end;

procedure TJitEmitter.EmitModRM(Reg, RM: EReg; Disp32: Boolean);
var modrm: Byte; rmLo: Byte;
begin
  rmLo := Ord(RM) and 7;
  if Disp32 then modrm := $80 else modrm := $00;
  modrm := modrm or ((Ord(Reg) and 7) shl 3) or rmLo;
  WriteBytes([modrm]);
  if rmLo = 4 then WriteBytes([$24]); // SIB
end;

procedure TJitEmitter.EmitMem(Reg, Base: EReg; Offset: Int32);
begin
  EmitModRM(Reg, Base, True);
  WriteBytes(@Offset, 4);
end;

procedure TJitEmitter.RET; begin WriteBytes([$C3]); end;
procedure TJitEmitter.NOP; begin WriteBytes([$90]); end;

// An instruction with a ModRM operand: legacy prefix (0: none), REX, opcode,
// ModRM. Mode 3 is a register, 2 is [RM + Offset], 0 is [RM].
procedure TJitEmitter.Enc(Pre: Byte; W: Boolean; const Opc: array of Byte; Mode, Reg, RM: Byte; Offset: Int64);
var rex: Byte;
begin
  if Pre <> 0 then WriteBytes([Pre]);
  rex := $40;
  if W then rex := rex or $08;
  if Reg >= 8 then rex := rex or $04;
  if RM  >= 8 then rex := rex or $01;
  if rex <> $40 then WriteBytes([rex]);
  WriteBytes(Opc);
  // rbp and r13 have no [RM] without an offset, rsp and r12 need a SIB byte
  if (Mode = 0) and ((RM and 7) = 5) then begin Mode := 2; Offset := 0; end;
  WriteBytes([(Mode shl 6) or ((Reg and 7) shl 3) or (RM and 7)]);
  if Mode = 3 then Exit;
  if (RM and 7) = 4 then WriteBytes([$24]);
  if Mode = 2 then WriteBytes(@Offset, 4);
end;

// The REX prefix of an instruction with an operand of EmitIndexed's
function TJitEmitter.RexIndexed(W: Boolean; Reg: Byte; BaseReg, IndexReg: EReg): Byte;
begin
  Result := $40;
  if W then Result := Result or $08;
  if Reg >= 8 then Result := Result or $04;
  if Ord(IndexReg) >= 8 then Result := Result or $02;
  if Ord(BaseReg)  >= 8 then Result := Result or $01;
end;

procedure TJitEmitter.MOV_Reg_Imm64(Reg: EReg; Value: Int64);
begin WriteBytes([$48 or Ord(Ord(Reg) >= 8), $B8+(Ord(Reg) and 7)]); WriteBytes(@Value, 8); end;

procedure TJitEmitter.MOV_Reg_Imm32(Reg: EReg; Value: Int32);
begin if Ord(Reg) >= 8 then WriteBytes([$41]); WriteBytes([$B8+(Ord(Reg) and 7)]); WriteBytes(@Value, 4); end;

procedure TJitEmitter.MOV_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$89], 3, Ord(SourceReg), Ord(DestReg), 0); end;

procedure TJitEmitter.MOV_Reg_Mem_i8(Reg, BaseReg: EReg; Offset: Int64);
begin
  EmitRex(Reg, BaseReg, False, True);
  WriteBytes([$8A]);
  EmitMem(Reg, BaseReg, Offset);
end;

procedure TJitEmitter.MOVZX_Reg_Mem_i8(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$0F,$B6], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVZX_Reg_Mem_i16(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$0F,$B7], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSX_Reg_Mem_i8(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$0F,$BE], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSX_Reg_Mem_i16(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$0F,$BF], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVZX_Reg_Reg_u8(DestReg: EReg);
begin Enc(0, True, [$0F,$B6], 3, Ord(DestReg), Ord(DestReg), 0); end;

procedure TJitEmitter.MOV_Reg_Mem_i32(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, False, [$8B], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOV_Reg_Mem_i64(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$8B], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSXD_Reg_Mem_i32(Reg, BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$63], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOV_Mem_Reg_i8(BaseReg: EReg; Offset: Int64; Reg: EReg);
begin
  EmitRex(Reg, BaseReg, False, True);
  WriteBytes([$88]);
  EmitMem(Reg, BaseReg, Offset);
end;

procedure TJitEmitter.MOV_Mem_Reg_i16(BaseReg: EReg; Offset: Int64; Reg: EReg);
begin Enc($66, False, [$89], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOV_Mem_Reg_i32(BaseReg: EReg; Offset: Int64; Reg: EReg);
begin Enc(0, False, [$89], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOV_Mem_Reg_i64(BaseReg: EReg; Offset: Int64; Reg: EReg);
begin Enc(0, True, [$89], 2, Ord(Reg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOV_RegAddr_Reg_i8(AddrReg, SourceReg: EReg);
begin
  EmitRex(SourceReg, AddrReg, False, True);
  WriteBytes([$88]);
  EmitModRM(SourceReg, AddrReg, False);
end;

procedure TJitEmitter.MOV_RegAddr_Reg_i16(AddrReg, SourceReg: EReg);
begin Enc($66, False, [$89], 0, Ord(SourceReg), Ord(AddrReg), 0); end;

procedure TJitEmitter.MOV_RegAddr_Reg_i32(AddrReg, SourceReg: EReg);
begin Enc(0, False, [$89], 0, Ord(SourceReg), Ord(AddrReg), 0); end;

procedure TJitEmitter.MOV_RegAddr_Reg_i64(AddrReg, SourceReg: EReg);
begin Enc(0, True, [$89], 0, Ord(SourceReg), Ord(AddrReg), 0); end;

procedure TJitEmitter.CQO; begin WriteBytes([$48,$99]); end;

procedure TJitEmitter.INC_Mem8(BaseReg: EReg; Offset: Int64);
begin Enc(0, False, [$FE], 2, 0, Ord(BaseReg), Offset); end;

procedure TJitEmitter.INC_Mem16(BaseReg: EReg; Offset: Int64);
begin Enc($66, False, [$FF], 2, 0, Ord(BaseReg), Offset); end;

procedure TJitEmitter.INC_Mem32(BaseReg: EReg; Offset: Int64);
begin Enc(0, False, [$FF], 2, 0, Ord(BaseReg), Offset); end;

procedure TJitEmitter.INC_Mem64(BaseReg: EReg; Offset: Int64);
begin Enc(0, True, [$FF], 2, 0, Ord(BaseReg), Offset); end;

procedure TJitEmitter.INC_Reg(Reg: EReg);
begin Enc(0, True, [$FF], 3, 0, Ord(Reg), 0); end;

procedure TJitEmitter.ADD_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$01], 3, Ord(SourceReg), Ord(DestReg), 0); end;

procedure TJitEmitter.ADD_Reg_Imm32(Reg: EReg; Value: Int32);
begin
  if (Value >= -128) and (Value <= 127) then
    begin Enc(0, True, [$83], 3, 0, Ord(Reg), 0); WriteBytes([Byte(Int8(Value))]); end
  else if Reg = rax then
    begin WriteBytes([$48,$05]); WriteBytes(@Value,4); end
  else
    begin Enc(0, True, [$81], 3, 0, Ord(Reg), 0); WriteBytes(@Value,4); end;
end;

procedure TJitEmitter.IMUL_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$0F,$AF], 3, Ord(DestReg), Ord(SourceReg), 0); end;

procedure TJitEmitter.IMUL_Reg_Reg_Imm32(DestReg, SourceReg: EReg; Value: Int32);
begin Enc(0, True, [$69], 3, Ord(DestReg), Ord(SourceReg), 0); WriteBytes(@Value, 4); end;

procedure TJitEmitter.SUB_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$29], 3, Ord(SourceReg), Ord(DestReg), 0); end;

procedure TJitEmitter.IDIV_Reg(SourceReg: EReg);
begin Enc(0, True, [$F7], 3, 7, Ord(SourceReg), 0); end;

procedure TJitEmitter.DIV_Reg(SourceReg: EReg);
begin Enc(0, True, [$F7], 3, 6, Ord(SourceReg), 0); end;

procedure TJitEmitter.AND_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$21], 3, Ord(SourceReg), Ord(DestReg), 0); end;

procedure TJitEmitter.OR_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$09], 3, Ord(SourceReg), Ord(DestReg), 0); end;

procedure TJitEmitter.XOR_Reg_Reg(DestReg, SourceReg: EReg);
begin Enc(0, True, [$31], 3, Ord(SourceReg), Ord(DestReg), 0); end;

procedure TJitEmitter.SHL_Reg_CL(DestReg: EReg); begin Enc(0, True, [$D3], 3, 4, Ord(DestReg), 0); end;
procedure TJitEmitter.SHR_Reg_CL(DestReg: EReg); begin Enc(0, True, [$D3], 3, 5, Ord(DestReg), 0); end;
procedure TJitEmitter.SAR_Reg_CL(DestReg: EReg); begin Enc(0, True, [$D3], 3, 7, Ord(DestReg), 0); end;
procedure TJitEmitter.NEG_Reg(Reg: EReg); begin Enc(0, True, [$F7], 3, 3, Ord(Reg), 0); end;

// 32-bit shifts: the CPU masks the count to 5 bits, as the interpreter's
// 8/16/32-bit shifts do, and the upper half of the register is cleared.
procedure TJitEmitter.SHL_Reg32_CL(DestReg: EReg); begin Enc(0, False, [$D3], 3, 4, Ord(DestReg), 0); end;
procedure TJitEmitter.SHR_Reg32_CL(DestReg: EReg); begin Enc(0, False, [$D3], 3, 5, Ord(DestReg), 0); end;
procedure TJitEmitter.SAR_Reg32_CL(DestReg: EReg); begin Enc(0, False, [$D3], 3, 7, Ord(DestReg), 0); end;

// Bring a register back to the canonical form Load_Int_Operand gives a value
// of this type: sign-extended for signed, zero-extended for unsigned. Results
// are computed at 64 bits, so without this an Int32 that overflowed, or a
// UInt8 that wrapped, keeps its extra high bits in the register.
procedure TJitEmitter.Normalize_Int_Reg(Reg: EReg; BaseType: EExpressBaseType);
begin
  case BaseJITType(BaseType) of
    xtInt8:   Enc(0, True, [$0F,$BE], 3, Ord(Reg), Ord(Reg), 0); // movsx  r64, r8
    xtInt16:  Enc(0, True, [$0F,$BF], 3, Ord(Reg), Ord(Reg), 0); // movsx  r64, r16
    xtInt32:  Enc(0, True, [$63], 3, Ord(Reg), Ord(Reg), 0);     // movsxd r64, r32
    xtUInt8:  Enc(0, True, [$0F,$B6], 3, Ord(Reg), Ord(Reg), 0); // movzx  r64, r8
    xtUInt16: Enc(0, True, [$0F,$B7], 3, Ord(Reg), Ord(Reg), 0); // movzx  r64, r16
    xtUInt32: Enc(0, False, [$89], 3, Ord(Reg), Ord(Reg), 0);         // mov    r32, r32
  end;
end;

procedure TJitEmitter.LEA_Reg_Disp(DestReg, BaseReg: EReg; Offset: Int32);
begin
  EmitRex(DestReg, BaseReg, True, False);
  WriteBytes([$8D]);
  EmitMem(DestReg, BaseReg, Offset);
end;

// Jumps when 8 bytes or less from [AddrReg + Offset] on may touch the first
// Size bytes of the frame. Uses r11, which the allocators do not know of.
function TJitEmitter.JumpIfInFrame(AddrReg: EReg; Offset, Size: Int32): PInt32;
begin
  Offset := Offset + 7;
  Size   := Size + 7;
  WriteBytes([$4C or Ord(Ord(AddrReg) >= 8),$8D,$98+(Ord(AddrReg) and 7)]); WriteBytes(@Offset, 4); // lea r11, [AddrReg+Offset]
  WriteBytes([$49,$29,$DB]);                            // sub r11, rbx
  WriteBytes([$49,$81,$FB]); WriteBytes(@Size, 4);      // cmp r11, Size
  Result := Jcc_Rel32(jb);
end;

procedure TJitEmitter.LEA_Reg_Mem(DestReg, BaseReg, IndexReg: EReg; Scale: Byte);
begin
  LEA_Indexed(DestReg, BaseReg, IndexReg, Scale, 0);
end;

// The operand [BaseReg + IndexReg*Scale + Offset]; the opcode and its REX come before it
procedure TJitEmitter.EmitIndexed(Reg: Byte; BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
var sb: Byte;
begin
  case Scale of 1:sb:=0; 2:sb:=1; 4:sb:=2; 8:sb:=3;
  else raise Exception.Create('Invalid index scale');
  end;
  Reg := Reg and 7;
  sb  := (sb shl 6) + ((Ord(IndexReg) and 7) shl 3) + (Ord(BaseReg) and 7);
  if (Offset >= -128) and (Offset <= 127) then
    WriteBytes([$44+(Reg shl 3), sb, Byte(Offset and $FF)])
  else begin
    WriteBytes([$84+(Reg shl 3), sb]);
    WriteBytes(@Offset, 4);
  end;
end;

procedure TJitEmitter.LEA_Indexed(DestReg, BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
begin
  WriteBytes([RexIndexed(True, Ord(DestReg), BaseReg, IndexReg),$8D]);
  EmitIndexed(Ord(DestReg), BaseReg, IndexReg, Scale, Offset);
end;

procedure TJitEmitter.Load_Int_Indexed(BaseType: EExpressBaseType; DestReg, BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
var rex: Byte;
begin
  rex := RexIndexed(BaseJITType(BaseType) <> xtUInt32, Ord(DestReg), BaseReg, IndexReg);
  case BaseJITType(BaseType) of
    xtInt8:   WriteBytes([rex,$0F,$BE]);
    xtInt16:  WriteBytes([rex,$0F,$BF]);
    xtInt32:  WriteBytes([rex,$63]);
    xtUInt8:  WriteBytes([rex,$0F,$B6]);
    xtUInt16: WriteBytes([rex,$0F,$B7]);
    else      WriteBytes([rex,$8B]);
  end;
  EmitIndexed(Ord(DestReg), BaseReg, IndexReg, Scale, Offset);
end;

procedure TJitEmitter.Load_Float_Indexed(BaseType: EExpressBaseType; DestReg: EXMMReg; BaseReg, IndexReg: EReg; Scale: Byte; Offset: Int32);
begin
  if BaseType = xtSingle then WriteBytes([$F3]) else WriteBytes([$F2]);
  if (Ord(BaseReg) >= 8) or (Ord(IndexReg) >= 8) then
    WriteBytes([RexIndexed(False, 0, BaseReg, IndexReg)]);
  WriteBytes([$0F,$10]);
  EmitIndexed(Ord(DestReg), BaseReg, IndexReg, Scale, Offset);
end;

// Both copy the whole register (movaps). movsd and movss between registers keep
// the upper part of DestReg, so the CPU waits for what was in it: in a loop, for
// the last round's division.
procedure TJitEmitter.MOVSD_XMM_XMM(DestReg, SourceReg: EXMMReg);
begin Enc(0, False, [$0F,$28], 3, Ord(DestReg), Ord(SourceReg), 0); end;

procedure TJitEmitter.MOVSS_XMM_XMM(DestReg, SourceReg: EXMMReg);
begin Enc(0, False, [$0F,$28], 3, Ord(DestReg), Ord(SourceReg), 0); end;

procedure TJitEmitter.MOVSD_XMM_Mem(DestReg: EXMMReg; BaseReg: EReg; Offset: Int64);
begin Enc($F2, False, [$0F,$10], 2, Ord(DestReg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSS_XMM_Mem(DestReg: EXMMReg; BaseReg: EReg; Offset: Int64);
begin Enc($F3, False, [$0F,$10], 2, Ord(DestReg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSD_Mem_XMM(BaseReg: EReg; Offset: Int64; SourceReg: EXMMReg);
begin Enc($F2, False, [$0F,$11], 2, Ord(SourceReg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSS_Mem_XMM(BaseReg: EReg; Offset: Int64; SourceReg: EXMMReg);
begin Enc($F3, False, [$0F,$11], 2, Ord(SourceReg), Ord(BaseReg), Offset); end;

procedure TJitEmitter.MOVSD_RegAddr_XMM(AddrReg: EReg; SourceReg: EXMMReg);
begin Enc($F2, False, [$0F,$11], 0, Ord(SourceReg), Ord(AddrReg), 0); end;

procedure TJitEmitter.MOVSS_RegAddr_XMM(AddrReg: EReg; SourceReg: EXMMReg);
begin Enc($F3, False, [$0F,$11], 0, Ord(SourceReg), Ord(AddrReg), 0); end;

procedure TJitEmitter.CVTSS2SD_XMM_XMM(DestReg, SourceReg: EXMMReg);
begin
  if DestReg <> SourceReg then XORPS_XMM_XMM(DestReg, DestReg); // see CVTSI2SD_XMM_Reg
  Enc($F3, False, [$0F,$5A], 3, Ord(DestReg), Ord(SourceReg), 0);
end;

procedure TJitEmitter.CVTSD2SS_XMM_XMM(DestReg, SourceReg: EXMMReg);
begin
  if DestReg <> SourceReg then XORPS_XMM_XMM(DestReg, DestReg); // see CVTSI2SD_XMM_Reg
  Enc($F2, False, [$0F,$5A], 3, Ord(DestReg), Ord(SourceReg), 0);
end;

procedure TJitEmitter.ADDSD_XMM_XMM(D,S: EXMMReg); begin Enc($F2, False, [$0F,$58], 3, Ord(D), Ord(S), 0); end;
procedure TJitEmitter.MULSD_XMM_XMM(D,S: EXMMReg); begin Enc($F2, False, [$0F,$59], 3, Ord(D), Ord(S), 0); end;
procedure TJitEmitter.SUBSD_XMM_XMM(D,S: EXMMReg); begin Enc($F2, False, [$0F,$5C], 3, Ord(D), Ord(S), 0); end;
procedure TJitEmitter.DIVSD_XMM_XMM(D,S: EXMMReg); begin Enc($F2, False, [$0F,$5E], 3, Ord(D), Ord(S), 0); end;

procedure TJitEmitter.ADDSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F2, False, [$0F,$58], 2, Ord(D), Ord(B), O); end;
procedure TJitEmitter.MULSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F2, False, [$0F,$59], 2, Ord(D), Ord(B), O); end;
procedure TJitEmitter.SUBSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F2, False, [$0F,$5C], 2, Ord(D), Ord(B), O); end;
procedure TJitEmitter.DIVSD_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F2, False, [$0F,$5E], 2, Ord(D), Ord(B), O); end;

procedure TJitEmitter.ADDSS_XMM_XMM(D,S: EXMMReg); begin Enc($F3, False, [$0F,$58], 3, Ord(D), Ord(S), 0); end;
procedure TJitEmitter.MULSS_XMM_XMM(D,S: EXMMReg); begin Enc($F3, False, [$0F,$59], 3, Ord(D), Ord(S), 0); end;
procedure TJitEmitter.SUBSS_XMM_XMM(D,S: EXMMReg); begin Enc($F3, False, [$0F,$5C], 3, Ord(D), Ord(S), 0); end;
procedure TJitEmitter.DIVSS_XMM_XMM(D,S: EXMMReg); begin Enc($F3, False, [$0F,$5E], 3, Ord(D), Ord(S), 0); end;

procedure TJitEmitter.ADDSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F3, False, [$0F,$58], 2, Ord(D), Ord(B), O); end;
procedure TJitEmitter.MULSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F3, False, [$0F,$59], 2, Ord(D), Ord(B), O); end;
procedure TJitEmitter.SUBSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F3, False, [$0F,$5C], 2, Ord(D), Ord(B), O); end;
procedure TJitEmitter.DIVSS_XMM_Mem(D: EXMMReg; B: EReg; O: Int64);
begin Enc($F3, False, [$0F,$5E], 2, Ord(D), Ord(B), O); end;

procedure TJitEmitter.ADDSX_XMM_XMM(D,S: EXMMReg; T: EExpressBaseType);
begin if T=xtSingle then ADDSS_XMM_XMM(D,S) else ADDSD_XMM_XMM(D,S); end;
procedure TJitEmitter.MULSX_XMM_XMM(D,S: EXMMReg; T: EExpressBaseType);
begin if T=xtSingle then MULSS_XMM_XMM(D,S) else MULSD_XMM_XMM(D,S); end;
procedure TJitEmitter.SUBSX_XMM_XMM(D,S: EXMMReg; T: EExpressBaseType);
begin if T=xtSingle then SUBSS_XMM_XMM(D,S) else SUBSD_XMM_XMM(D,S); end;
procedure TJitEmitter.DIVSX_XMM_XMM(D,S: EXMMReg; T: EExpressBaseType);
begin if T=xtSingle then DIVSS_XMM_XMM(D,S) else DIVSD_XMM_XMM(D,S); end;

procedure TJitEmitter.ADDSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
begin if T=xtSingle then ADDSS_XMM_Mem(D,B,O) else ADDSD_XMM_Mem(D,B,O); end;
procedure TJitEmitter.MULSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
begin if T=xtSingle then MULSS_XMM_Mem(D,B,O) else MULSD_XMM_Mem(D,B,O); end;
procedure TJitEmitter.SUBSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
begin if T=xtSingle then SUBSS_XMM_Mem(D,B,O) else SUBSD_XMM_Mem(D,B,O); end;
procedure TJitEmitter.DIVSX_XMM_Mem(D: EXMMReg; B: EReg; O: Int64; T: EExpressBaseType);
begin if T=xtSingle then DIVSS_XMM_Mem(D,B,O) else DIVSD_XMM_Mem(D,B,O); end;

procedure TJitEmitter.XORPS_XMM_XMM(D,S: EXMMReg);
begin Enc(0, False, [$0F,$57], 3, Ord(D), Ord(S), 0); end;

procedure TJitEmitter.UCOMISD_XMM_XMM(Reg1, Reg2: EXMMReg);
begin Enc($66, False, [$0F,$2E], 3, Ord(Reg1), Ord(Reg2), 0); end;

procedure TJitEmitter.UCOMISS_XMM_XMM(Reg1, Reg2: EXMMReg);
begin Enc(0, False, [$0F,$2E], 3, Ord(Reg1), Ord(Reg2), 0); end;

// The conversions of an integer keep the upper part of DestReg, so the CPU waits
// for what was in it, often a slow result of the loop's last round. Clearing it
// first ends that wait.
procedure TJitEmitter.CVTSI2SD_XMM_Reg(DestReg: EXMMReg; SourceReg: EReg);
begin XORPS_XMM_XMM(DestReg, DestReg); Enc($F2, True, [$0F,$2A], 3, Ord(DestReg), Ord(SourceReg), 0); end;

// Unsigned 64-bit integer to float. Values below 2^63 convert directly; for
// larger ones, halve (keeping the low bit so rounding stays right), convert
// and double. SourceReg is left unchanged.
procedure TJitEmitter.CVTU64_XMM_Reg(DestReg: EXMMReg; SourceReg, Tmp1, Tmp2: EReg; IsSingle: Boolean);
var
  jBig, jDone: PInt32;
begin
  TEST_Reg_Reg(SourceReg, SourceReg);
  jBig := Jcc_Rel32(js);
  if IsSingle then CVTSI2SS_XMM_Reg64(DestReg, SourceReg)
  else             CVTSI2SD_XMM_Reg(DestReg, SourceReg);
  jDone := JMP_Rel32;
  jBig^ := Int32(PtrInt(p) - PtrInt(jBig) - 4);
  MOV_Reg_Reg(Tmp1, SourceReg);
  Enc(0, True, [$D1], 3, 5, Ord(Tmp1), 0);            // shr Tmp1, 1
  MOV_Reg_Reg(Tmp2, SourceReg);
  Enc(0, True, [$83], 3, 4, Ord(Tmp2), 0); WriteBytes([$01]);        // and Tmp2, 1
  OR_Reg_Reg(Tmp1, Tmp2);
  if IsSingle then
  begin
    CVTSI2SS_XMM_Reg64(DestReg, Tmp1);
    ADDSS_XMM_XMM(DestReg, DestReg);
  end else
  begin
    CVTSI2SD_XMM_Reg(DestReg, Tmp1);
    ADDSD_XMM_XMM(DestReg, DestReg);
  end;
  jDone^ := Int32(PtrInt(p) - PtrInt(jDone) - 4);
end;

procedure TJitEmitter.CVTSI2SS_XMM_Reg32(DestReg: EXMMReg; SourceReg: EReg);
begin XORPS_XMM_XMM(DestReg, DestReg); Enc($F3, False, [$0F,$2A], 3, Ord(DestReg), Ord(SourceReg), 0); end;

procedure TJitEmitter.CVTSI2SS_XMM_Reg64(DestReg: EXMMReg; SourceReg: EReg);
begin XORPS_XMM_XMM(DestReg, DestReg); Enc($F3, True, [$0F,$2A], 3, Ord(DestReg), Ord(SourceReg), 0); end;

procedure TJitEmitter.TEST_Reg_Reg(Reg1, Reg2: EReg);
begin Enc(0, True, [$85], 3, Ord(Reg2), Ord(Reg1), 0); end;

procedure TJitEmitter.TEST_Reg8_Reg8(Reg: EReg);
begin
  // REX prefix to access sil/dil/spl/bpl as 8-bit
  EmitRex(Reg, Reg, False, True);
  WriteBytes([$84, $C0 + (Ord(Reg) and 7) * 9]);
end;

function TJitEmitter.Jcc_Rel32(Condition: EJccCondition): PInt32;
begin
  WriteBytes([$0F,$80+Ord(Condition)]);
  Result := PInt32(p); WriteBytes([$00,$00,$00,$00]);
end;

function TJitEmitter.JMP_Rel32: PInt32;
begin
  WriteBytes([$E9]);
  Result := PInt32(p); WriteBytes([$00,$00,$00,$00]);
end;

procedure TJitEmitter.CMP_Reg_Imm32(Reg: EReg; Value: Int32);
begin
  if Reg = rax then WriteBytes([$48,$3D]) else Enc(0, True, [$81], 3, 7, Ord(Reg), 0);
  WriteBytes(@Value,4);
end;

procedure TJitEmitter.CMP_Reg_Reg(Reg1, Reg2: EReg);
begin Enc(0, True, [$39], 3, Ord(Reg2), Ord(Reg1), 0); end;

procedure TJitEmitter.SETcc(Condition: ESetccCondition; DestReg: EReg);
begin WriteBytes([$40 or Ord(Ord(DestReg) >= 8), $0F,$90+Ord(Condition),$C0+(Ord(DestReg) and 7)]); end;

procedure TJitEmitter.Load_Int_Operand(const arg: TOperand; Reg: EReg);
var ConstVal: Int64;
begin
  if arg.Pos = mpConst then begin
    // a constant is stored at its own width: read it so, as a local is
    case BaseJITType(arg.BaseType) of
      xtInt8:   ConstVal := PInt8  (ConstBase + arg.Data.Addr)^;
      xtInt16:  ConstVal := PInt16 (ConstBase + arg.Data.Addr)^;
      xtInt32:  ConstVal := PInt32 (ConstBase + arg.Data.Addr)^;
      xtUInt8:  ConstVal := PUInt8 (ConstBase + arg.Data.Addr)^;
      xtUInt16: ConstVal := PUInt16(ConstBase + arg.Data.Addr)^;
      xtUInt32: ConstVal := PUInt32(ConstBase + arg.Data.Addr)^;
      else      ConstVal := PInt64 (ConstBase + arg.Data.Addr)^;
    end;
    MOV_Reg_Imm64(Reg, ConstVal);
  end else if arg.Pos = mpLocal then begin
    case BaseJITType(arg.BaseType) of
      xtInt8:   MOVSX_Reg_Mem_i8  (Reg, rbx, arg.Data.Addr);
      xtInt16:  MOVSX_Reg_Mem_i16 (Reg, rbx, arg.Data.Addr);
      xtInt32:  MOVSXD_Reg_Mem_i32(Reg, rbx, arg.Data.Addr);
      xtInt64:  MOV_Reg_Mem_i64   (Reg, rbx, arg.Data.Addr);
      xtUInt8:  MOVZX_Reg_Mem_i8  (Reg, rbx, arg.Data.Addr);
      xtUInt16: MOVZX_Reg_Mem_i16 (Reg, rbx, arg.Data.Addr);
      xtUInt32: MOV_Reg_Mem_i32   (Reg, rbx, arg.Data.Addr);
      xtUInt64: MOV_Reg_Mem_i64   (Reg, rbx, arg.Data.Addr);
      else      MOV_Reg_Mem_i64   (Reg, rbx, arg.Data.Addr);
    end
  end else
    MOV_Reg_Imm64(Reg, arg.Data.arg);
end;

procedure TJitEmitter.Store_Int_Result(const arg: TOperand; Reg: EReg);
begin
  case BaseJITType(arg.BaseType) of
    xtInt8,  xtUInt8:  MOV_Mem_Reg_i8 (rbx, arg.Data.Addr, Reg);
    xtInt16, xtUInt16: MOV_Mem_Reg_i16(rbx, arg.Data.Addr, Reg);
    xtInt32, xtUInt32: MOV_Mem_Reg_i32(rbx, arg.Data.Addr, Reg);
    else               MOV_Mem_Reg_i64(rbx, arg.Data.Addr, Reg);
  end;
end;

procedure TJitEmitter.Load_Float_Operand(const arg: TOperand; Reg: EXMMReg; TmpReg: EReg = rbp);
var ConstVal: Int64; ConstVal32: Int32;
begin
  if arg.Pos = mpLocal then begin
    case BaseJITType(arg.BaseType) of
      xtSingle: MOVSS_XMM_Mem(Reg, rbx, arg.Data.Addr);
      xtDouble: MOVSD_XMM_Mem(Reg, rbx, arg.Data.Addr);
    end;
  end else if arg.Pos = mpConst then begin
    if BaseJITType(arg.BaseType) = xtSingle then begin
      ConstVal32 := PInt32(ConstBase + arg.Data.Addr)^;
      MOV_Reg_Imm32(TmpReg, ConstVal32);
      Enc($66, False, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end else begin
      ConstVal := PInt64(ConstBase + arg.Data.Addr)^;
      MOV_Reg_Imm64(TmpReg, ConstVal);
      Enc($66, True, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end;
  end else if arg.Pos = mpImm then begin
    if BaseJITType(arg.BaseType) = xtSingle then begin
      MOV_Reg_Imm32(TmpReg, arg.Data.i32);
      Enc($66, False, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end else begin
      MOV_Reg_Imm64(TmpReg, arg.Data.arg);
      Enc($66, True, [$0F,$6E], 3, Ord(Reg), Ord(TmpReg), 0);
    end;
  end;
end;

procedure TJitEmitter.Store_Float_Result(const arg: TOperand; Reg: EXMMReg);
begin
  case BaseJITType(arg.BaseType) of
    xtSingle: MOVSS_Mem_XMM(rbx, arg.Data.Addr, Reg);
    xtDouble: MOVSD_Mem_XMM(rbx, arg.Data.Addr, Reg);
  end;
end;

procedure TJitEmitter.Store_Int_Result_To_Addr(const arg: TOperand; ValueReg, AddrReg: EReg; Offset: Int32);
begin
  if Offset <> 0 then
    case BaseJITType(arg.BaseType) of
      xtInt8,  xtUInt8:  MOV_Mem_Reg_i8 (AddrReg, Offset, ValueReg);
      xtInt16, xtUInt16: MOV_Mem_Reg_i16(AddrReg, Offset, ValueReg);
      xtInt32, xtUInt32: MOV_Mem_Reg_i32(AddrReg, Offset, ValueReg);
      else               MOV_Mem_Reg_i64(AddrReg, Offset, ValueReg);
    end
  else
  case BaseJITType(arg.BaseType) of
    xtInt8,  xtUInt8:  MOV_RegAddr_Reg_i8 (AddrReg, ValueReg);
    xtInt16, xtUInt16: MOV_RegAddr_Reg_i16(AddrReg, ValueReg);
    xtInt32, xtUInt32: MOV_RegAddr_Reg_i32(AddrReg, ValueReg);
    else               MOV_RegAddr_Reg_i64(AddrReg, ValueReg);
  end;
end;

procedure TJitEmitter.Store_Float_Result_To_Addr(const arg: TOperand; ValueReg: EXMMReg; AddrReg: EReg; Offset: Int32);
begin
  case BaseJITType(arg.BaseType) of
    xtSingle: MOVSS_Mem_XMM(AddrReg, Offset, ValueReg);
    xtDouble: MOVSD_Mem_XMM(AddrReg, Offset, ValueReg);
    else raise Exception.Create('Store_Float_Result_To_Addr: unexpected type');
  end;
end;


// ===========================================================================
// TXMMRegisterAllocator
// ===========================================================================

const RESERVED_SCRATCH_REGS = 3;

procedure TXMMRegisterAllocator.Unset(Reg: EXMMReg);
begin
  Regs[Reg].VarArg.Data.Addr := -1;
  Regs[Reg].VarArg.BaseType  := xtUnknown;
  Regs[Reg].VarArg.Pos       := mpUnknown;
end;

function TXMMRegisterAllocator.Isset(Reg: EXMMReg): Boolean;
begin
  with Regs[Reg].VarArg do
    Result := not((BaseType = xtUnknown) and (Pos = mpUnknown) and (Data.Addr = -1));
end;

function TXMMRegisterAllocator.isEqual(Reg: EXMMReg; Operand: TOperand): Boolean;
begin
  with Regs[Reg].VarArg do
    Result := (BaseType = Operand.BaseType) and (Pos = Operand.Pos)
          and (Data.Addr = Operand.Data.Addr);
end;

procedure TXMMRegisterAllocator.Init(AEmitter: PJitEmitter);
var i: EXMMReg;
begin
  Self.Emitter := AEmitter; SetLength(Self.VIPMap, 0); Self.SpillCounter := 0;
  for i := Low(EXMMReg) to High(EXMMReg) do begin Unset(i); Regs[i].IsDirty := False; end;
end;

procedure TXMMRegisterAllocator.Spill(Reg: EXMMReg);
begin
  if Regs[Reg].IsDirty and Isset(Reg) and (Regs[Reg].VarArg.Pos = mpLocal) and (Regs[Reg].VarArg.Data.Addr >= 0) then begin
    Emitter^.Store_Float_Result(Regs[Reg].VarArg, Reg);
    Regs[Reg].IsDirty := False;
  end;
end;

function TXMMRegisterAllocator.FindVIP(Operand: TOperand; out Reg: EXMMReg): Boolean;
var i: Integer;
begin
  for i := 0 to High(VIPMap) do
    if (VIPMap[i].VarInfo.Data.Addr = Operand.Data.Addr) and
       (VIPMap[i].VarInfo.BaseType  = Operand.BaseType)  and
       (VIPMap[i].VarInfo.Pos       = Operand.Pos) then
    begin Reg := VIPMap[i].Reg; Result := True; Exit; end;
  Result := False;
end;

function TXMMRegisterAllocator.FindFree(out Reg: EXMMReg): Boolean;
var i: EXMMReg;
begin
  Reg := Low(EXMMReg);
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do
    if not Isset(i) then begin Reg := i; Exit(True); end;
  Result := False;
end;
(*
function TXMMRegisterAllocator.Evict(Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do
    if not (i in Exclude) then begin Spill(i); Unset(i); Exit(i); end;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if not (i in Exclude) then begin Spill(i); Unset(i); Exit(i); end;
  Result := xmm7;
end;
*)

function TXMMRegisterAllocator.Evict(Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  // Only ever evict from the scratch pool (above the VIPs)
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do
    if not (i in Exclude) then
    begin
      Spill(i);
      Unset(i);
      Exit(i);
    end;

  // If we get here, it means EVERY scratch register is actively locked in the Exclude mask!
  // This means the math expression is too complex for the available scratch pool.
  WriteLn('XMM REGISTER ALLOCATOR IS OVERBOOKED - NEED MORE SCRATCH');
  raise Exception.Create('XMM REGISTER ALLOCATOR IS OVERBOOKED');
end;


// Writes back what a pointer may be about to read
procedure TXMMRegisterAllocator.SpillAliased(const Aliased: TFrameRanges);
var i: EXMMReg;
begin
  if Length(Aliased) = 0 then Exit;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if Regs[i].IsDirty and InFrameRanges(Aliased, Regs[i].VarArg.Data.Addr) then Spill(i);
end;

// ... and forgets what one may have written. None of them is a VIP.
procedure TXMMRegisterAllocator.ForgetAliased(const Aliased: TFrameRanges);
var i: EXMMReg;
begin
  if Length(Aliased) = 0 then Exit;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if (Regs[i].VarArg.Pos = mpLocal) and InFrameRanges(Aliased, Regs[i].VarArg.Data.Addr) then
    begin
      Unset(i);
      Regs[i].IsDirty := False;
    end;
end;

// The variable Reg holds, if memory does not have its value yet
function TXMMRegisterAllocator.DirtyLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
begin
  Local  := Regs[Reg].VarArg;
  Result := Regs[Reg].IsDirty and Isset(Reg) and (Local.Pos = mpLocal) and (Local.Data.Addr >= 0);
end;

// The variable Reg holds, whether memory has its value or not
function TXMMRegisterAllocator.CachedLocal(Reg: EXMMReg; out Local: TOperand): Boolean;
begin
  Local  := Regs[Reg].VarArg;
  Result := Isset(Reg) and (Local.Pos = mpLocal) and (Local.Data.Addr >= 0);
end;

// Does Reg have one variable for the whole block?
function TXMMRegisterAllocator.IsVIPReg(Reg: EXMMReg): Boolean;
begin
  Result := Ord(Reg) < Ord(Low(EXMMReg)) + Length(VIPMap);
end;

// Nobody needs what Reg holds: it is not written back
procedure TXMMRegisterAllocator.Drop(Reg: EXMMReg);
begin
  Unset(Reg);
  Regs[Reg].IsDirty := False;
end;

procedure TXMMRegisterAllocator.AnalyzeTrace(CodeList: PBytecodeInstruction; Count: Integer; Settings: PCompilerSettings; const Aliased: TFrameRanges);
type TFreqEntry = record Addr: PtrInt; Pos: EMemPos; Freq: Integer; VarInfo: TOperand; end;
const
  MAX_F = 64;
  LOOP_WEIGHT: array[0..6] of Integer = (1, 10, 100, 1000, 10000, 100000, 1000000);
var
  FM: array[0..MAX_F-1] of TFreqEntry; FC,i,j,k,ri,MaxV: Int32;
  bc: TBytecodeInstruction; arg: TOperand; found: Boolean;
  FL: TVarFrequencyArray; tmp: TVarFrequency;
  CurrentWeight, Depth: Int32;
  WeightDrops: array of Int32;
begin
  FC := 0; FillChar(FM, SizeOf(FM), 0);
  CurrentWeight := 1;

  for i := 0 to Count-1 do
  begin
    Depth := (Settings+i)^.LoopDepth;
    if Depth > High(LOOP_WEIGHT) then Depth := High(LOOP_WEIGHT);
    if Depth < 0 then Depth := 0;

    CurrentWeight := LOOP_WEIGHT[Depth];
    if CurrentWeight < 1 then CurrentWeight := 1;

    bc := (CodeList+i)^;
    for j := 0 to bc.nArgs-1 do
    begin
      arg := bc.Args[j];
      if not (arg.Pos in [mpLocal{, mpConst}]) then Continue;
      if not(BaseJITType(arg.BaseType) in [xtSingle,xtDouble]) or (arg.Data.Addr < 0) then Continue;
      // An address that carries its pointee's type (ref vars, inlined ref
      // params, b[i].x) lives in a GPR, never in an XMM register.
      if ((bc.Code in [bcDREF, bcDREF32, bcDREF64]) and (j = 1)) or
         ((bc.Code in [bcSTORE..bcSTOREF64_f64]) and (j = 0)) or
         ((bc.Code = bcADDR) and (j = 0)) then Continue;
      if InFrameRanges(Aliased, arg.Data.Addr) then Continue;

      found := False;
      for k := 0 to FC-1 do 
        if (FM[k].Addr = arg.Data.Addr) and (FM[k].Pos = arg.Pos) then begin 
          Inc(FM[k].Freq, CurrentWeight * LOOP_WEIGHT[Depth]); 
          found:=True; 
          Break; 
        end;
        
      if not found and (FC < MAX_F) then begin
        FM[FC].Addr   := arg.Data.Addr; 
        FM[FC].Pos    := arg.Pos;
        FM[FC].Freq   := CurrentWeight * LOOP_WEIGHT[Depth]; 
        FM[FC].VarInfo:= arg; 
        Inc(FC);
      end;
    end;
  end;
  
  SetLength(FL, FC);
  for k := 0 to FC-1 do begin
    FL[k].Count := FM[k].Freq;
    FL[k].VarInfo := FM[k].VarInfo;
  end;
  for i := 0 to High(FL)-1 do
    for j := i+1 to High(FL) do
      if FL[j].Count > FL[i].Count then
      begin
        tmp:=FL[i];
        FL[i]:=FL[j];
        FL[j]:=tmp;
      end;
      
  for ri := Ord(Low(EXMMReg)) to Ord(High(EXMMReg)) do
  begin
    Unset(EXMMReg(ri));
    Regs[EXMMReg(ri)].IsDirty:=False;
  end;
  MaxV := Ord(High(EXMMReg))-Ord(Low(EXMMReg))+1-RESERVED_SCRATCH_REGS;
  if MaxV < 0 then MaxV := 0;
  
  SetLength(VIPMap, Min(Length(FL), MaxV));
  for i := 0 to High(VIPMap) do begin
    VIPMap[i].VarInfo := FL[i].VarInfo;
    VIPMap[i].Reg     := EXMMReg(i);
    Regs[EXMMReg(i)].VarArg  := FL[i].VarInfo;
    Regs[EXMMReg(i)].IsDirty := False;
    Emitter^.Load_Float_Operand(FL[i].VarInfo, EXMMReg(i));
  end;
end;

function TXMMRegisterAllocator.FindReg(Offset: PtrInt; out Reg: EXMMReg): Boolean;
var i: EXMMReg;
begin
  for i := Low(EXMMReg) to High(EXMMReg) do
    if Regs[i].VarArg.Data.Addr = Offset then begin Result:=True; Reg:=i; Exit; end;
  Result := False;
end;

// The register holding this local, which is forgotten: not written back
function TXMMRegisterAllocator.Take(Offset: PtrInt; out Reg: EXMMReg): Boolean;
begin
  Result := FindReg(Offset, Reg);
  if Result then
  begin
    Unset(Reg);
    Regs[Reg].IsDirty := False;
  end;
end;

function TXMMRegisterAllocator.GetFreeScratch(MarkAsUsed: Boolean; Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  for i := EXMMReg(Ord(Low(EXMMReg))+Length(Self.VIPMap)) to High(EXMMReg) do begin
    if (i in Exclude) or Isset(i) then Continue;
    Result := i;
    if MarkAsUsed then begin Regs[Result].VarArg.Data.Addr:=-2; Regs[Result].VarArg.Pos:=mpLocal; end;
    Exit;
  end;
  Result := Self.Evict(Exclude);
  if MarkAsUsed then begin Regs[Result].VarArg.Data.Addr:=-2; Regs[Result].VarArg.Pos:=mpLocal; end;
end;

function TXMMRegisterAllocator.GetReg(const arg: TOperand; Exclude: TXMMRegSet): EXMMReg;
var i: EXMMReg;
begin
  if arg.Pos in [mpImm, mpConst] then begin
    Result := GetFreeScratch(False, Exclude);
    Emitter^.Load_Float_Operand(arg, Result);
    Unset(Result); Regs[Result].VarArg.Data.Addr:=-2; Regs[Result].IsDirty:=False; Exit;
  end;
  if FindVIP(arg, Result) then Exit;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if IsEqual(i, arg) then begin Result:=i; Exit; end;
  Result := GetFreeScratch(False, Exclude);
  Emitter^.Load_Float_Operand(arg, Result);
  Regs[Result].VarArg := arg; Regs[Result].IsDirty := False;
end;

function TXMMRegisterAllocator.Allocate(): EXMMReg;
begin
  if not Self.FindFree(Result) then Result := Self.Evict();
end;

procedure TXMMRegisterAllocator.SetResult(Reg: EXMMReg; const dest_arg: TOperand);
var vip_reg, final_reg, other: EXMMReg; is_reg_vip: Boolean; i: Integer;
begin
  is_reg_vip := False;
  for i := 0 to High(VIPMap) do if VIPMap[i].Reg = Reg then begin is_reg_vip:=True; Break; end;
  if FindVIP(dest_arg, vip_reg) then begin
    final_reg := vip_reg;
    if vip_reg <> Reg then begin
      if BaseJITType(dest_arg.BaseType) = xtSingle then Emitter^.MOVSS_XMM_XMM(vip_reg, Reg)
      else Emitter^.MOVSD_XMM_XMM(vip_reg, Reg);
    end;
  end else begin
    if is_reg_vip then begin
      final_reg := GetFreeScratch(False, [Reg]);
      if BaseJITType(dest_arg.BaseType) = xtSingle then Emitter^.MOVSS_XMM_XMM(final_reg, Reg)
      else Emitter^.MOVSD_XMM_XMM(final_reg, Reg);
    end else begin
      if Isset(Reg) and not IsEqual(Reg, dest_arg) then Spill(Reg);
      final_reg := Reg;
    end;
    Regs[final_reg].VarArg := dest_arg;
  end;
  Regs[final_reg].IsDirty := True;

  // another scratch register may still hold the variable's old value
  for i := Length(VIPMap) to Ord(High(EXMMReg)) do
  begin
    other := EXMMReg(i);
    if (other <> final_reg) and (Regs[other].VarArg.Pos = dest_arg.Pos) and
       (Regs[other].VarArg.Data.Addr = dest_arg.Data.Addr) then
    begin
      Unset(other);
      Regs[other].IsDirty := False;
    end;
  end;
end;

procedure TXMMRegisterAllocator.SpillAllDirty;
var i: EXMMReg;
begin for i := Low(EXMMReg) to High(EXMMReg) do Spill(i); end;

procedure TXMMRegisterAllocator.ClearAllConst;
var i: EXMMReg;
begin
  for i := Low(EXMMReg) to High(EXMMReg) do
    if Regs[i].VarArg.Data.Addr = -2 then Unset(i);
end;

procedure TXMMRegisterAllocator.InvalidateAll;
var i: EXMMReg; dummy: EXMMReg;
begin
  SpillAllDirty;
  for i := Low(EXMMReg) to High(EXMMReg) do
    if not FindVIP(Regs[i].VarArg, dummy) then Unset(i);
end;

procedure TXMMRegisterAllocator.InvalidateAllIncludingVIP;
var
  i: EXMMReg;
  v: Integer;
  dummy: EXMMReg;
begin
  for i := Low(EXMMReg) to High(EXMMReg) do
    if not FindVIP(Regs[i].VarArg, dummy) then
    begin
      Spill(i);
      Unset(i);
    end;

  for v := 0 to High(VIPMap) do
  begin
    i := VIPMap[v].Reg;
    Regs[i].IsDirty := False;
    Emitter^.Load_Float_Operand(VIPMap[v].VarInfo, i);
  end;
end;

{$I JIT_x64_gpr.inc}

end.
