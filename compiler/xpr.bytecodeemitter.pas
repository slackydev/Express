unit xpr.BytecodeEmitter;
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
  Compiles the generic intermediate code into a standalone fully allocated
  executable bytecode.

  Everything should be ready for run after this.
  Stack is allocated, constants are populated.
}
{$I header.inc}
{$hints off}

interface

uses
  SysUtils, xpr.Types, xpr.Bytecode, xpr.Intermediate, xpr.Errors,
  xpr.Dictionary;

const
  STACK_SIZE = 16 * 1024 * 1024; // 16MB VM stack: globals and every frame

  // How large can a inline function be?
  INLINE_MAX_FRAME_SZ = 256+128;
  INLINE_MAX_GROWTH = 1024;  // bytes a caller's frame may grow by inlined bodies

type
  EOptimizerFlag = (optCmpFlag, optSpecializeExpr);
  EOptimizerFlags = set of EOptimizerFlag;
  TStackArray = array of Byte;

  EJumpKind = (jkRelative, jkAbsolute, jkAbsoluteLoad);

  TJumpZone = record
    JmpFrom: Int32;
    JmpTo: Int32;
    Kind: EJumpKind;
  end;


  TScopeRanges   = specialize TArrayList<TJumpZone>; // global..global-end, func1..end, func2..end
  TVarLocations  = specialize TArrayList<Int64>;     // stores all references to a local variable
  TLocals        = specialize TDictionary<int64, TVarLocations>; //local[x] = List([x,y,z])
  TScopeLocals   = specialize TArrayList<TLocals>;


  TBytecodeEmitter = record
    Intermediate: TIntermediateCode;
    Bytecode: TBytecode;
    Stack: TStackArray;
    UsedStackSize: SizeInt;

    // for rewrites and optimizations
    JumpZones: specialize TArrayList<TJumpZone>;
    JumpSites: array of Boolean;

    constructor New(IC: TIntermediateCode);

    procedure Compile();
    procedure BuildJumpZones();
    function SameData(x, y: TInstructionData): Boolean;

    function SpecializeBINOP(Arg: TInstruction): EBytecode;
    function SpecializeMOV(var Arg: TInstruction): EBytecode;
    function SpecializeFMA(Arg: TInstruction): EBytecode;
    function SpecializeDREF(Arg: TInstruction): EBytecode;

    procedure GetScopes(out ALocals: TScopeLocals; out AZones: TScopeRanges);
    function IsBasicInstruction(i: Int32): Boolean;

    procedure Fuse();
    procedure CallImportsDirectly();
    procedure FuseCalls();
    procedure Sweep();
    procedure UpdateJumpsAtIR(InsertAt, Offset: Int32);
    procedure ConstantFold();
    procedure OptInlineIR();
  end;

implementation

uses
  Math, Variants,
  xpr.Langdef,
  xpr.FrameInit,
  xpr.tokenizer,
  xpr.Utils;

{$I interpreter.functions.inc}


constructor TBytecodeEmitter.New(IC: TIntermediateCode);
begin
  Self.Intermediate  := IC;
  Self.UsedStackSize := IC.StackPosArr[0];
  Self.Bytecode.Init();
  // Only the globals: the interpreter allocates the full STACK_SIZE itself.
  SetLength(Self.Stack, Self.UsedStackSize);

  Self.Bytecode.FunctionTable := Self.Intermediate.FunctionTable;
  Self.Bytecode.StringTable   := Self.Intermediate.StringTable;
  Self.Bytecode.ClassVMTs     := Self.Intermediate.ClassVMTs;
  Self.Bytecode.NativeImports := Self.Intermediate.NativeImports;
  Self.Bytecode.Constants     := Self.Intermediate.Constants;

  JumpZones.Init([]);
end;

procedure TBytecodeEmitter.Compile();
var
  IR: TInstruction;
  BCInstr: TBytecodeInstruction;
  i, j, k, CONST_OFFSET: Int32;
  C: TConstant;
  BasePtr: PByte;
  PMethods: array [0..511] of PtrInt;
begin
  ResolveFrameInit(Self.Intermediate);
  Self.BuildJumpZones();
  OptInlineIR();
  //ConstantFold(); // <--- outdated DONT USE
  Self.Bytecode.FunctionTable := Self.Intermediate.FunctionTable;
  Self.BuildJumpZones();

  // --- PHASE 1: CONST-LOOKUP-SCALING ---
  // --- The Intermediate should NEVER pollute IR with `imm` as values, const exists for that.
  CONST_OFFSET := Max(0,PtrInt(@C.val_b) - PtrInt(@C.typ));

  for i := 0 to Intermediate.Code.Size - 1 do
  begin
    for j:=0 to Intermediate.Code.Data[i].nArgs - 1 do
    begin
      if (Intermediate.Code.Data[i].Args[j].Pos = mpConst) and not
         (Intermediate.Code.Data[i].Args[j].BaseType in XprStringTypes) then
      begin
        Intermediate.Code.Data[i].Args[j].Addr := CONST_OFFSET + Intermediate.Code.Data[i].Args[j].Addr*SizeOf(TConstant);
      end;
    end;
  end;
  Self.Bytecode.Constants := Self.Intermediate.Constants;

  // --- PHASE 2: SPECIALIZE AND EMIT FINAL BYTECODE ---
  for i := 0 to Intermediate.Code.Size - 1 do
  begin
    IR := Intermediate.Code.Data[i];

    FillChar(BCInstr, SizeOf(BCInstr), 0);

    case IR.Code of
      icNOOP, icPASS:
        BCInstr.Code := bcNOOP;

      icERROR:
        BCInstr.Code := bcERROR;

      icADD, icSUB, icMUL, icDIV, icMOD, icPOW,
      icEQ, icNEQ, icLT, icLTE, icGT, icGTE,
      icBND, icBOR, icSHL, icSHR, icSAR, icXOR:
        BCInstr.Code := SpecializeBinop(IR);

      icNEW:             BCInstr.Code := bcNEW;
      icRELEASE:         BCInstr.Code := bcRELEASE;
      icDYNCAST:         BCInstr.Code := bcDYNCAST;
      icCLASSREF:        BCInstr.Code := bcCLASSREF;
      icIS:              BCInstr.Code := bcIS;
      icFILL:            BCInstr.Code := bcFILL;

      icMOV, icMOVH:
        BCInstr.Code := SpecializeMOV(IR);

      icINCLOCK:         BCInstr.Code := bcINCLOCK;
      icDECLOCK:         BCInstr.Code := bcDECLOCK;
      icUNIQUE_LIT:      BCInstr.Code := bcUNIQUE_LIT;
      icREFCNT:          BCInstr.Code := bcREFCNT; // mpImm was removed, bcREFCNT handles all
      icBCHK:            BCInstr.Code := bcBCHK;
      icFMA:             BCInstr.Code := SpecializeFMA(IR);
      icADDR:            BCInstr.Code := bcADDR;
      icDREF:            BCInstr.Code := SpecializeDREF(IR);

      // conditional jumps
      icJZ:              BCInstr.Code := bcJZ;
      icJNZ:             BCInstr.Code := bcJNZ;
      icJNIL:            BCInstr.Code := bcJNIL;

      // case dispatch: a 32-bit subject is read as it is, others were widened
      icJTABLE:
        if IR.Args[0].BaseType = xtInt32 then BCInstr.Code := bcJTABLE32
        else                                  BCInstr.Code := bcJTABLE;

      // static jump
      icJMP:             BCInstr.Code := bcJMP;

      // reljmp and aliases
      icRELJMP,
      icJBREAK,
      icJCONT,
      icJFUNC:           BCInstr.Code := bcRELJMP;

      icLOAD_GLOBAL:     BCInstr.Code := bcLOAD_GLOBAL;
      icLOAD_EXTERN:     BCInstr.Code := bcLOAD_EXTERN;
      icCOPY_GLOBAL:     BCInstr.Code := bcCOPY_GLOBAL;
      icNEWFRAME:        BCInstr.Code := bcNEWFRAME;

      icPUSH:            BCInstr.Code := bcPUSH;
      icPUSHREF:         BCInstr.Code := bcPUSHREF;
      icPUSH_FP:         BCInstr.Code := bcPUSH_FP;
      icPUSH_CLOSURE:    BCInstr.Code := bcPUSH_CLOSURE;
      icPOP:             BCInstr.Code := bcPOP;
      icPOPH:            BCInstr.Code := bcPOPH;

      icRET:             BCInstr.Code := bcRET;
      icRET_RAISE:       BCInstr.Code := bcRET_RAISE;
      icSPAWN:           BCInstr.Code := bcSPAWN;
      icCREATE_CALLBACK: BCInstr.Code := bcCREATE_CALLBACK;

      icINVOKE:          BCInstr.Code := bcINVOKE;
      icINVOKEX:         BCInstr.Code := bcINVOKEX;
      icINVOKE_VIRTUAL:  BCInstr.Code := bcINVOKE_VIRTUAL;
      icFFICALL:         BCInstr.Code := bcFFICALL;
      icFFICALL_DYN:     BCInstr.Code := bcFFICALL_DYN;

      // exceptions
      icSET_ERRHANDLER:  BCInstr.Code := bcSET_ERRHANDLER;
      icRAISE:           BCInstr.Code := bcRAISE;
      icGET_EXCEPTION:   BCInstr.Code := bcGET_EXCEPTION;
      icUNSET_EXCEPTION: BCInstr.Code := bcUNSET_EXCEPTION;
      icIncTry:          BCInstr.Code := bcIncTry;
      icDecTry:          BCInstr.Code := bcDecTry;

      icPRINT:
        BCInstr.Code := bcPRINT;
    else
      BCInstr.Code := bcNOOP;
    end;

    // INC fastpath detection
    if (IR.Code = icADD) and
       (IR.Args[0].Pos = mpLocal) and (IR.Args[1].Pos = mpConst) and (IR.Args[2].Pos = mpLocal) and
       (Intermediate.Constants.Data[(IR.Args[1].Arg-CONST_OFFSET) div SizeOf(TConstant)].val_i64 = 1) and
       (IR.Args[0].Arg = IR.Args[2].Arg) then
    begin
       case IR.Args[0].BaseType of
         xtInt32: BCInstr.Code := bcINC_i32;
         xtInt64: BCInstr.Code := bcINC_i64;
         xtUInt32:BCInstr.Code := bcINC_u32;
         xtUInt64:BCInstr.Code := bcINC_u64;
       end;
       if BCInstr.Code in [bcINC_i32..bcINC_u64] then
         BCInstr.nArgs := 1
       else
         BCInstr.nArgs := IR.nArgs;
    end else
      BCInstr.nArgs := IR.nArgs;


    for k:=0 to High(IR.Args) do
    begin
      BCInstr.Args[k].BaseType := IR.Args[k].BaseType;
      BCInstr.Args[k].Pos      := IR.Args[k].Pos;
      BCInstr.Args[k].Data.Arg := IR.Args[k].Arg;
    end;

    Bytecode.Settings.Add(Intermediate.Settings.Data[i]);
    Bytecode.Code.Add(BCInstr);
    Bytecode.Docpos.Add(Intermediate.DocPos.Data[i]);
  end;

  Fuse();
  CallImportsDirectly();
  FuseCalls();
  Sweep();

  // --- PHASE 3: VMT AND FUNCTION POPULATION ---
  BasePtr := @stack[0];
  with Bytecode do
  begin
    for i:=0 to High(Bytecode.FunctionTable) do
    begin
      PtrInt(Pointer(BasePtr + FunctionTable[i].DataLocation)^) := FunctionTable[i].CodeLocation;
      if FunctionTable[i].ClassID <> -1 then
        ClassVMTs.Data[FunctionTable[i].ClassID].Methods[FunctionTable[i].VMTIndex] := FunctionTable[i].CodeLocation;
    end;

    // inheritance
    // populate parents VMT into children:
    // iterate FORWARD so each parent is fully resolved before its children
    for i:=1 to ClassVMTs.High do
    begin
      if ClassVMTs.Data[i].ParentID < 0 then
        continue;

      PMethods := ClassVMTs.Data[ClassVMTs.Data[i].ParentID].Methods;
      for j:=0 to High(PMethods) do
        if (ClassVMTs.Data[i].Methods[j] = -1) and (PMethods[j] <> -1) then
          ClassVMTs.Data[i].Methods[j] := PMethods[j];
    end;

    // the methods of the interfaces a class has: where an override in a
    // descendant is already in its slot
    for i := 0 to ClassVMTs.High do
      for j := 0 to High(ClassVMTs.Data[i].IntfMethods) do
        with ClassVMTs.Data[i].IntfMethods[j] do
          if FromSlot >= 0 then
            ClassVMTs.Data[i].Methods[Slot] := ClassVMTs.Data[i].Methods[FromSlot]
          else
            ClassVMTs.Data[i].Methods[Slot] := PPtrInt(BasePtr + Addr)^;

    for i := 0 to ClassVMTs.High do
      if ClassVMTs.Data[i].FreeAddr <> -1 then
        ClassVMTs.Data[i].FreeAddr := PPtrInt(BasePtr + ClassVMTs.Data[i].FreeAddr)^;
  end;
end;

function TBytecodeEmitter.SameData(x, y: TInstructionData): Boolean;
begin
  if not((x.BaseType in XprNumericTypes) and (y.BaseType in XprNumericTypes)) then Exit(False);
  if (x.Pos <> y.Pos) then Exit(False);

  // Note: Constants are now byte offsets, we can just compare .Arg safely
  Exit(CompareMem(@x.Arg, @y.Arg, XprTypeSize[x.BaseType]));
end;

procedure TBytecodeEmitter.BuildJumpZones();
var
  i: Int32;
  Zone: TJumpZone;
begin
  JumpZones.Init([]);
  SetLength(JumpSites, Intermediate.Code.Size);
  FillChar(JumpSites[0], Length(JumpSites), 0);

  for i:=0 to Intermediate.Code.Size-1 do
  begin
    case Intermediate.Code.Data[i].Code of
      icJMP, icIncTry:
        begin
          Zone.JmpFrom := i;
          Zone.JmpTo   := Intermediate.Code.Data[i].Args[0].Addr;
          Zone.Kind    := jkAbsolute;
          JumpZones.Add(Zone);
          JumpSites[Zone.JmpFrom] := True;
          if (Zone.JmpTo >= 0) and (Zone.JmpTo < Length(JumpSites)) then
            JumpSites[Zone.JmpTo] := True;
        end;

      icRELJMP, icJBREAK, icJCONT, icJFUNC:
        begin
          Zone.JmpFrom := i;
          Zone.JmpTo   := i + Intermediate.Code.Data[i].Args[0].Addr; // Standard mapping
          Zone.Kind    := jkRelative;
          JumpZones.Add(Zone);
          JumpSites[Zone.JmpFrom] := True;
          if (Zone.JmpTo >= 0) and (Zone.JmpTo < Length(JumpSites)) then
            JumpSites[Zone.JmpTo]   := True;
        end;

      icJNZ, icJZ, icJNIL:
        begin
          Zone.JmpFrom := i;
          Zone.JmpTo   := i + Intermediate.Code.Data[i].Args[1].Addr; // Standard mapping
          Zone.Kind    := jkRelative;
          JumpZones.Add(Zone);
          JumpSites[Zone.JmpFrom] := True;
          if (Zone.JmpTo >= 0) and (Zone.JmpTo < Length(JumpSites)) then
            JumpSites[Zone.JmpTo] := True;
        end;
    end;
  end;
end;

function TBytecodeEmitter.SpecializeBinop(Arg: TInstruction): EBytecode;
var
  basetype: EExpressBaseType;
begin
  // --- String Concatenation Path ---
  if (Arg.Args[2].BaseType = xtAnsiString) then
  begin
    if (Arg.Args[0].BaseType in [xtAnsiChar, xtAnsiString]) and
       (Arg.Args[1].BaseType in [xtAnsiChar, xtAnsiString]) then
      Exit(bcADD_STR);
  end;
  if (Arg.Args[2].BaseType = xtUnicodeString) then Exit(bcADD_USTR);

  basetype := Arg.Args[0].BaseType;
  if basetype in XprPointerTypes then basetype := BaseIntType(basetype);

  // --- Fast Path (Standard 32/64 bit Math) ---
  case Arg.Code of
    icADD:
      case basetype of
        xtInt32:  Exit(bcADD_i32);
        xtUInt32: Exit(bcADD_u32);
        xtInt64:  Exit(bcADD_i64);
        xtUInt64: Exit(bcADD_u64);
        xtSingle: Exit(bcADD_f32);
        xtDouble: Exit(bcADD_f64);
      end;
    icSUB:
      case basetype of
        xtInt32:  Exit(bcSUB_i32);
        xtUInt32: Exit(bcSUB_u32);
        xtInt64:  Exit(bcSUB_i64);
        xtUInt64: Exit(bcSUB_u64);
        xtSingle: Exit(bcSUB_f32);
        xtDouble: Exit(bcSUB_f64);
      end;
    icMUL:
      case basetype of
        xtInt32:  Exit(bcMUL_i32);
        xtUInt32: Exit(bcMUL_u32);
        xtInt64:  Exit(bcMUL_i64);
        xtUInt64: Exit(bcMUL_u64);
        xtSingle: Exit(bcMUL_f32);
        xtDouble: Exit(bcMUL_f64);
      end;
    icDIV:
      case basetype of
        xtInt32:  Exit(bcDIV_i32);
        xtUInt32: Exit(bcDIV_u32);
        xtInt64:  Exit(bcDIV_i64);
        xtUInt64: Exit(bcDIV_u64);
        xtSingle: Exit(bcDIV_f32);
        xtDouble: Exit(bcDIV_f64);
      end;
    icMOD:
      case basetype of
        xtInt32:  Exit(bcMOD_i32);
        xtUInt32: Exit(bcMOD_u32);
        xtInt64:  Exit(bcMOD_i64);
        xtUInt64: Exit(bcMOD_u64);
        xtSingle: Exit(bcMOD_f32);
        xtDouble: Exit(bcMOD_f64);
      end;
    icPOW:
      case basetype of
        xtInt32:  Exit(bcPOW_i32);
        xtUInt32: Exit(bcPOW_u32);
        xtInt64:  Exit(bcPOW_i64);
        xtUInt64: Exit(bcPOW_u64);
        xtSingle: Exit(bcPOW_f32);
        xtDouble: Exit(bcPOW_f64);
      end;
    icEQ:
      case basetype of
        xtInt32:  Exit(bcEQ_i32);
        xtUInt32: Exit(bcEQ_u32);
        xtInt64:  Exit(bcEQ_i64);
        xtUInt64: Exit(bcEQ_u64);
        xtSingle: Exit(bcEQ_f32);
        xtDouble: Exit(bcEQ_f64);
      end;
    icNEQ:
      case basetype of
        xtInt32:  Exit(bcNE_i32);
        xtUInt32: Exit(bcNE_u32);
        xtInt64:  Exit(bcNE_i64);
        xtUInt64: Exit(bcNE_u64);
        xtSingle: Exit(bcNE_f32);
        xtDouble: Exit(bcNE_f64);
      end;
    icLT:
      case basetype of
        xtInt32:  Exit(bcLT_i32);
        xtUInt32: Exit(bcLT_u32);
        xtInt64:  Exit(bcLT_i64);
        xtUInt64: Exit(bcLT_u64);
        xtSingle: Exit(bcLT_f32);
        xtDouble: Exit(bcLT_f64);
      end;
    icGT:
      case basetype of
        xtInt32:  Exit(bcGT_i32);
        xtUInt32: Exit(bcGT_u32);
        xtInt64:  Exit(bcGT_i64);
        xtUInt64: Exit(bcGT_u64);
        xtSingle: Exit(bcGT_f32);
        xtDouble: Exit(bcGT_f64);
      end;
    icLTE:
      case basetype of
        xtInt32:  Exit(bcLTE_i32);
        xtUInt32: Exit(bcLTE_u32);
        xtInt64:  Exit(bcLTE_i64);
        xtUInt64: Exit(bcLTE_u64);
        xtSingle: Exit(bcLTE_f32);
        xtDouble: Exit(bcLTE_f64);
      end;
    icGTE:
      case basetype of
        xtInt32:  Exit(bcGTE_i32);
        xtUInt32: Exit(bcGTE_u32);
        xtInt64:  Exit(bcGTE_i64);
        xtUInt64: Exit(bcGTE_u64);
        xtSingle: Exit(bcGTE_f32);
        xtDouble: Exit(bcGTE_f64);
      end;
    icBND:
      case basetype of
        xtInt32:  Exit(bcBND_i32);
        xtUInt32: Exit(bcBND_u32);
        xtInt64:  Exit(bcBND_i64);
        xtUInt64: Exit(bcBND_u64);
      end;
    icBOR:
      case basetype of
        xtInt32:  Exit(bcBOR_i32);
        xtUInt32: Exit(bcBOR_u32);
        xtInt64:  Exit(bcBOR_i64);
        xtUInt64: Exit(bcBOR_u64);
      end;
    icXOR:
      case basetype of
        xtInt32:  Exit(bcXOR_i32);
        xtUInt32: Exit(bcXOR_u32);
        xtInt64:  Exit(bcXOR_i64);
        xtUInt64: Exit(bcXOR_u64);
      end;
    icSHL:
      case basetype of
        xtInt32:  Exit(bcSHL_i32);
        xtUInt32: Exit(bcSHL_u32);
        xtInt64:  Exit(bcSHL_i64);
        xtUInt64: Exit(bcSHL_u64);
      end;
    icSHR:
      case basetype of
        xtInt32:  Exit(bcSHR_i32);
        xtUInt32: Exit(bcSHR_u32);
        xtInt64:  Exit(bcSHR_i64);
        xtUInt64: Exit(bcSHR_u64);
      end;
    icSAR:
      case basetype of
        xtInt32:  Exit(bcSAR_i32);
        xtUInt32: Exit(bcSAR_u32);
        xtInt64:  Exit(bcSAR_i64);
        xtUInt64: Exit(bcSAR_u64);
      end;
  end;

  // --- Slowpath Fallback ---
  case Arg.Code of
    icADD: Result := bcADD;
    icSUB: Result := bcSUB;
    icMUL: Result := bcMUL;
    icDIV: Result := bcDIV;
    icMOD: Result := bcMOD;
    icPOW: Result := bcPOW;
    icEQ:  Result := bcEQ;
    icNEQ: Result := bcNE;
    icLT:  Result := bcLT;
    icGT:  Result := bcGT;
    icLTE: Result := bcLTE;
    icGTE: Result := bcGTE;
    icBND: Result := bcBND;
    icBOR: Result := bcBOR;
    icXOR: Result := bcXOR;
    icSHL: Result := bcSHL;
    icSHR: Result := bcSHR;
    icSAR: Result := bcSAR;
    else   Result := bcNOOP;
  end;
end;

function TBytecodeEmitter.SpecializeMOV(var Arg: TInstruction): EBytecode;
var
  SrcType, DestType: EExpressBaseType;
  SrcSize, DestSize: Int32;
  IsStore: Boolean;
begin
  Result := bcNOOP;

  SrcType  := Arg.Args[1].BaseType;
  DestType := Arg.Args[0].BaseType;
  IsStore  := Arg.Code = icMOVH; // True for bcSTORE, False for bcMOV

  // Handle strings
  if (DestType = xtAnsiString) and (SrcType = xtAnsiString) and (Arg.Args[1].Pos = mpConst) then Exit(bcLOAD_STR);
  if (DestType = xtAnsiString) and (SrcType = xtAnsiChar) then Exit(bcCh2Str);
  if (DestType = xtUnicodeString) and (SrcType = xtUnicodeString) and (Arg.Args[1].Pos = mpConst) then Exit(bcLOAD_USTR);
  if (DestType = xtUnicodeString) and (SrcType = xtUnicodeChar) then Exit(bcCh2UStr);


  if SrcType in XprPointerTypes then SrcType := BaseIntType(SrcType);
  if DestType in XprPointerTypes then DestType := BaseIntType(DestType);

  SrcSize := XprTypeSize[SrcType];
  DestSize := XprTypeSize[DestType];

  // Floats
  if (DestType in XprFloatTypes) then
  begin
    if DestType = xtSingle then
    begin
      if not IsStore then begin
        case SrcType of
          xtInt32:  Exit(bcMOVF32_i32);
          xtUInt32: Exit(bcMOVF32_u32);
          xtInt64:  Exit(bcMOVF32_i64);
          xtUInt64: Exit(bcMOVF32_u64);
          xtSingle: Exit(bcMOVF32_f32);
          xtDouble: Exit(bcMOVF32_f64);
        end;
      end else begin
        case SrcType of
          xtInt32:  Exit(bcSTOREF32_i32);
          xtUInt32: Exit(bcSTOREF32_u32);
          xtInt64:  Exit(bcSTOREF32_i64);
          xtUInt64: Exit(bcSTOREF32_u64);
          xtSingle: Exit(bcSTOREF32_f32);
          xtDouble: Exit(bcSTOREF32_f64);
        end;
      end;
    end else if DestType = xtDouble then
    begin
      if not IsStore then begin
        case SrcType of
          xtInt32:  Exit(bcMOVF64_i32);
          xtUInt32: Exit(bcMOVF64_u32);
          xtInt64:  Exit(bcMOVF64_i64);
          xtUInt64: Exit(bcMOVF64_u64);
          xtSingle: Exit(bcMOVF64_f32);
          xtDouble: Exit(bcMOVF64_f64);
        end;
      end else begin
        case SrcType of
          xtInt32:  Exit(bcSTOREF64_i32);
          xtUInt32: Exit(bcSTOREF64_u32);
          xtInt64:  Exit(bcSTOREF64_i64);
          xtUInt64: Exit(bcSTOREF64_u64);
          xtSingle: Exit(bcSTOREF64_f32);
          xtDouble: Exit(bcSTOREF64_f64);
        end;
      end;
    end;

    // still here? Fallback path to generic MOV/STORE
    if not IsStore then Exit(bcMOV) else Exit(bcSTORE);
  end;

  // Integers: Exact size or Truncating (Narrowing)
  if DestSize <= SrcSize then
  begin
    if not IsStore then begin
      case DestSize of
        1: Exit(bcMOV8);
        2: Exit(bcMOV16);
        4: Exit(bcMOV32);
        8: Exit(bcMOV64);
      end;
    end else begin
      case DestSize of
        1: Exit(bcSTORE8);
        2: Exit(bcSTORE16);
        4: Exit(bcSTORE32);
        8: Exit(bcSTORE64);
      end;
    end;
  end;

  // Widening
  if SrcType in [xtInt8, xtInt16, xtInt32] then
  begin
    // Signed Widening
    if not IsStore then begin
      if (SrcSize = 1) and (DestSize = 2) then Exit(bcMOVSX16_8);
      if (SrcSize = 1) and (DestSize = 4) then Exit(bcMOVSX32_8);
      if (SrcSize = 2) and (DestSize = 4) then Exit(bcMOVSX32_16);
      if (SrcSize = 1) and (DestSize = 8) then Exit(bcMOVSX64_8);
      if (SrcSize = 2) and (DestSize = 8) then Exit(bcMOVSX64_16);
      if (SrcSize = 4) and (DestSize = 8) then Exit(bcMOVSX64_32);
    end else begin
      if (SrcSize = 1) and (DestSize = 2) then Exit(bcSTORESX16_8);
      if (SrcSize = 1) and (DestSize = 4) then Exit(bcSTORESX32_8);
      if (SrcSize = 2) and (DestSize = 4) then Exit(bcSTORESX32_16);
      if (SrcSize = 1) and (DestSize = 8) then Exit(bcSTORESX64_8);
      if (SrcSize = 2) and (DestSize = 8) then Exit(bcSTORESX64_16);
      if (SrcSize = 4) and (DestSize = 8) then Exit(bcSTORESX64_32);
    end;
  end else
  begin
    // Unsigned Widening
    if not IsStore then begin
      if (SrcSize = 1) and (DestSize = 2) then Exit(bcMOVZX16_8);
      if (SrcSize = 1) and (DestSize = 4) then Exit(bcMOVZX32_8);
      if (SrcSize = 2) and (DestSize = 4) then Exit(bcMOVZX32_16);
      if (SrcSize = 1) and (DestSize = 8) then Exit(bcMOVZX64_8);
      if (SrcSize = 2) and (DestSize = 8) then Exit(bcMOVZX64_16);
      if (SrcSize = 4) and (DestSize = 8) then Exit(bcMOVZX64_32);
    end else begin
      if (SrcSize = 1) and (DestSize = 2) then Exit(bcSTOREZX16_8);
      if (SrcSize = 1) and (DestSize = 4) then Exit(bcSTOREZX32_8);
      if (SrcSize = 2) and (DestSize = 4) then Exit(bcSTOREZX32_16);
      if (SrcSize = 1) and (DestSize = 8) then Exit(bcSTOREZX64_8);
      if (SrcSize = 2) and (DestSize = 8) then Exit(bcSTOREZX64_16);
      if (SrcSize = 4) and (DestSize = 8) then Exit(bcSTOREZX64_32);
    end;
  end;

  // Fallback
  if not IsStore then Exit(bcMOV) else Exit(bcSTORE);
end;

function TBytecodeEmitter.SpecializeFMA(Arg: TInstruction): EBytecode;
begin
  // Base offset mapping directly matches EExpressBaseType order:
  // xtInt8, xtInt16, xtInt32, xtInt64, xtUInt8, xtUInt16, xtUInt32, xtUInt64
  case BaseIntType(Arg.Args[0].BaseType) of
    xtInt8:   Result := bcFMA_i8;
    xtUInt8:  Result := bcFMA_u8;
    xtInt16:  Result := bcFMA_i16;
    xtUInt16: Result := bcFMA_u16;
    xtInt32:  Result := bcFMA_i32;
    xtUInt32: Result := bcFMA_u32;
    xtInt64:  Result := bcFMA_i64;
    xtUInt64: Result := bcFMA_u64;
  else
    Result := bcNOOP;
  end;
end;

function TBytecodeEmitter.SpecializeDREF(Arg: TInstruction): EBytecode;
begin
  case XprTypeSize[Arg.Args[0].BaseType] of
    4: Result := bcDREF32;
    8: Result := bcDREF64;
  else
    Result := bcDREF;
  end;
end;

function BinaryOp(Code:EIntermediate; Left, Right: Variant; BaseType: EExpressBaseType): Variant;
begin
  case Code of
    icADD: Result := Left + Right;
    icSUB: Result := Left - Right;
    icMUL: Result := Left * Right;
    icDIV:
      if BaseType in[xtInt8..xtInt64, xtUInt8..xtUInt64] then
        Result := Left div Right
      else
        Result := Left / Right;
    icMOD:
      if BaseType in [xtInt8..xtInt64] then
        Result := Int64(Left) mod Int64(Right)
      else if BaseType in [xtUInt8..xtUInt64] then
        Result := UInt64(Left) mod UInt64(Right)
      else if BaseType in [xtSingle..xtDouble] then
        Result := Double(Left) mod Double(Right)
      else
        Exit(Null);
    icPOW:
      if BaseType in[xtInt8..xtInt64] then
        Result := ipow(Int64(Left), Int64(Right))
      else if BaseType in[xtUInt8..xtUInt64] then
        Result := ipow(UInt64(Left), UInt64(Right))
      else if BaseType in[xtSingle..xtDouble] then
        Result := Power(Double(Left), Double(Right))
      else
        Exit(Null);
    icEQ:  Result := (Left =  Right);
    icNEQ: Result := (Left <> Right);
    icLT:  Result := (Left <  Right);
    icLTE: Result := (Left <= Right);
    icGT:  Result := (Left >  Right);
    icGTE: Result := (Left >= Right);
  else
    Result := Null;
  end;
end;

procedure TBytecodeEmitter.GetScopes(out ALocals: TScopeLocals; out AZones: TScopeRanges);
var
  i, j, k: Integer;
  CurrentLocals: TLocals;
  CurrentZone: TJumpZone;
  VarLocations: TVarLocations;
  VarAddr: PtrInt;
  Instr: TInstruction;
  IsUse: Boolean;
begin
  ALocals.Init([]);
  AZones.Init([]);

  if Intermediate.Code.Size = 0 then
    Exit;

  i := 0;
  while i <= Intermediate.Code.High do
  begin
    CurrentZone.JmpFrom := i;
    CurrentLocals := TLocals.Create(@HashInt64);

    j := i;
    while j <= Intermediate.Code.High do
    begin
      Instr := Intermediate.Code.Data[j];

      for k := 0 to Instr.nArgs - 1 do
      begin
        if Instr.Args[k].Pos <> mpLocal then
          Continue;

        IsUse := True;
        case Instr.Code of
          icLOAD_GLOBAL:
            if k > 0 then IsUse := False;
          icINVOKE:
            if (k > 0) or ((Instr.nArgs <> 3) and (Instr.Args[2].i32 <> 0)) then
              IsUse := False;
          icERROR:
            IsUse := False;
        end;

        if not IsUse then
          Continue;

        VarAddr := Instr.Args[k].Addr;
        if CurrentLocals.Get(VarAddr, VarLocations) then
        begin
          VarLocations.Add(j);
          CurrentLocals.AddOrModify(VarAddr, VarLocations);
        end
        else
        begin
          VarLocations.Init([]);
          VarLocations.Add(j);
          CurrentLocals.Add(VarAddr, VarLocations);
        end;
      end;

      if (j + 1 <= Intermediate.Code.High) and (Intermediate.Code.Data[j + 1].Code = icNEWFRAME) then
      begin
        CurrentZone.JmpTo := j;
        break;
      end;
      if j = Intermediate.Code.High then
      begin
        CurrentZone.JmpTo := j;
        break;
      end;
      Inc(j);
    end;

    ALocals.Add(CurrentLocals);
    AZones.Add(CurrentZone);
    i := j + 1;
  end;
end;

function TBytecodeEmitter.IsBasicInstruction(i: Int32): Boolean;
begin
  Result := (Self.Intermediate.Code.Data[i].Code in[icADD..icINV, icMOV, icMOVH, icDREF, icADDR]);
end;

procedure TBytecodeEmitter.Fuse();
var
  i, removals, tableEnd: Int32;

  // FMA+DREF may only fuse when the address is consumed by the DREF alone.
  // ManagedAssign reuses it later for the STORE (DREF old value, Collect
  // old, STORE new), so look for any use up to the end of the function.
  // A fixed window is not enough: what sits between can be an inlined
  // body (arr[i] := nil, with the release of the old value inlined).
  // A nested function's body is skipped over, not taken as the end.
  function AddrUsedLater(at: Int32): Boolean;
  var
    k, a, depth: Int32;
    Addr: TOperand;
  begin
    Addr := Bytecode.Code.Data[at].Args[3];
    depth := 0;
    for k := at + 2 to Bytecode.Code.High do
    begin
      if Bytecode.Code.Data[k].Code = bcNEWFRAME then
        Inc(depth)
      else if Bytecode.Code.Data[k].Code = bcRET_RAISE then
      begin
        if depth = 0 then Exit(False);
        Dec(depth);
      end;
      for a := 0 to Bytecode.Code.Data[k].nArgs - 1 do
        if (Bytecode.Code.Data[k].Args[a].Pos = Addr.Pos) and
           (Bytecode.Code.Data[k].Args[a].Data.Addr = Addr.Data.Addr) then
          Exit(True);
    end;
    Result := False;
  end;

begin
  removals := 0;
  tableEnd := -1;
  if Bytecode.Code.Size < 3 then Exit;

  for i:=0 to Bytecode.Code.Size-3 do
  begin
    // a jump table's entries are its slots, whatever they jump to: step over them
    if i <= tableEnd then continue;
    if Bytecode.Code.Data[i].Code in [bcJTABLE, bcJTABLE32] then
    begin
      tableEnd := i + Bytecode.Code.Data[i].Args[2].Data.Arg + 1;
      continue;
    end;

    // DEAD JUMP REMOVAL
    if (Bytecode.Code.Data[i].Code = bcRELJMP) and (Bytecode.Code.Data[i].Args[0].Data.Addr = 0) then
    begin
      Bytecode.Code.Data[i].Code := bcERROR;
      Inc(removals);
    end;

    if not (InRange(Ord(Bytecode.Code.Data[i+0].Code), Ord(bcFMA_i32), Ord(bcFMA_i64)) and
            InRange(Ord(Bytecode.Code.Data[i+1].Code), Ord(bcDREF32), Ord(bcDREF64))) then
      continue;

    if (Bytecode.Code.Data[i].Args[3].Pos <> Bytecode.Code.Data[i+1].Args[1].Pos) or
       (Bytecode.Code.Data[i].Args[3].Data.Addr <> Bytecode.Code.Data[i+1].Args[1].Data.Addr) then
      continue;

    if Bytecode.Code.Data[i+2].Code = bcINCLOCK then
      continue;

    if AddrUsedLater(i) then
      continue;

    if not Intermediate.Code.Data[i].Args[3].IsTemporary then
      continue;

    if (Bytecode.Code.Data[i+0].Code = bcFMA_i64) and (Bytecode.Code.Data[i+1].Code = bcDREF64) then
    begin
      Bytecode.Code.Data[i+0].Code := bcFMAD64_64;
      Bytecode.Code.Data[i+0].Args[3] := Bytecode.Code.Data[i+1].Args[0];
      Bytecode.Code.Data[i+1].Code := bcERROR;
      Inc(removals);
    end
    else if (Bytecode.Code.Data[i+0].Code = bcFMA_i64) and (Bytecode.Code.Data[i+1].Code = bcDREF32)then
    begin
      Bytecode.Code.Data[i+0].Code := bcFMAD32_64;
      Bytecode.Code.Data[i+0].Args[3] := Bytecode.Code.Data[i+1].Args[0];
      Bytecode.Code.Data[i+1].Code := bcERROR;
      Inc(removals);
    end
    else if (Bytecode.Code.Data[i+0].Code = bcFMA_i32) and (Bytecode.Code.Data[i+1].Code = bcDREF64)then
    begin
      Bytecode.Code.Data[i+0].Code := bcFMAD64_32;
      Bytecode.Code.Data[i+0].Args[3] := Bytecode.Code.Data[i+1].Args[0];
      Bytecode.Code.Data[i+1].Code := bcERROR;
      Inc(removals);
    end
    else if (Bytecode.Code.Data[i+0].Code = bcFMA_i32) and (Bytecode.Code.Data[i+1].Code = bcDREF32)then
    begin
      Bytecode.Code.Data[i+0].Code := bcFMAD32_32;
      Bytecode.Code.Data[i+0].Args[3] := Bytecode.Code.Data[i+1].Args[0];
      Bytecode.Code.Data[i+1].Code := bcERROR;
      Inc(removals);
    end;
  end;
end;

(*
  An imported function is NOOP; NEWFRAME; FFICALL; RET around the native one,
  so that it can be a function value. A call of it by name does the FFICALL
  itself: the arguments are on the ArgStack the same way.

  Not when the script may have put another function in its place. Its variable
  is then used other than to call it or to copy it, in a function as mpGlobal
  and at the top level (where globals are locals) as either.
*)
procedure TBytecodeEmitter.CallImportsDirectly();
var
  Imports: array of record Loc: PtrInt; Code: Int32; end; // Code < 0: not to be trusted
  InFunction: array of Boolean;
  i, j, k: Int32;
  Instr: ^TBytecodeInstruction;

  // the import whose variable these bytes are in, or -1 (Imports is sorted)
  function ImportAt(Loc: PtrInt): Int32;
  var lo, hi, mid: Int32;
  begin
    lo := 0;
    hi := Length(Imports);
    while lo < hi do
    begin
      mid := (lo + hi) div 2;
      if Imports[mid].Loc <= Loc - SizeOf(Pointer) then lo := mid + 1 else hi := mid;
    end;
    Result := -1;
    if (lo < Length(Imports)) and (Imports[lo].Loc < Loc + SizeOf(Pointer)) then Result := lo;
  end;

  function OnlyRead(Code: EBytecode; Arg: Int32): Boolean;
  begin
    Result := ((Code >= bcMOV) and (Code <= bcMOVF64_f64) and (Arg > 0)) or
              ((Code = bcCREATE_CALLBACK) and (Arg = 0));
  end;

begin
  Imports := nil;
  for i := 0 to High(Bytecode.FunctionTable) do
  begin
    k := Bytecode.FunctionTable[i].CodeLocation;
    if (Bytecode.FunctionTable[i].ClassID <> -1) or (k + 2 > Bytecode.Code.High) or
       (Bytecode.Code.Data[k + 1].Code <> bcNEWFRAME) or (Bytecode.Code.Data[k + 2].Code <> bcFFICALL) then Continue;
    SetLength(Imports, Length(Imports) + 1);
    j := High(Imports); // nearly always the place for it
    while (j > 0) and (Imports[j - 1].Loc > PtrInt(Bytecode.FunctionTable[i].DataLocation)) do
    begin
      Imports[j] := Imports[j - 1];
      Dec(j);
    end;
    Imports[j].Loc  := PtrInt(Bytecode.FunctionTable[i].DataLocation);
    Imports[j].Code := k + 2;
  end;
  if Length(Imports) = 0 then Exit;

  SetLength(InFunction, Bytecode.Code.Size);
  for i := 0 to High(InFunction) do InFunction[i] := False;
  for i := 0 to High(Bytecode.FunctionTable) do
  begin
    k := Bytecode.FunctionTable[i].CodeLocation;
    if (k + 1 > Bytecode.Code.High) or (Bytecode.Code.Data[k + 1].Code <> bcNEWFRAME) then Continue;
    j := k + 2;
    while (j <= Bytecode.Code.High) and not (Bytecode.Code.Data[j].Code in [bcRET_RAISE, bcNEWFRAME]) do Inc(j);
    if (j <= Bytecode.Code.High) and (Bytecode.Code.Data[j].Code = bcRET_RAISE) then
      for j := k to j do InFunction[j] := True;
  end;

  for i := 0 to Bytecode.Code.High do
  begin
    Instr := @Bytecode.Code.Data[i];
    if Instr^.Code = bcERROR then Continue;
    for j := 0 to Min(Instr^.nArgs - 1, High(Instr^.Args)) do
    begin
      if not ((Instr^.Args[j].Pos = mpGlobal) or ((Instr^.Args[j].Pos = mpLocal) and not InFunction[i])) then Continue;
      if (j = 0) and (Instr^.Code = bcINVOKE) or OnlyRead(Instr^.Code, j) then Continue;
      k := ImportAt(PtrInt(Instr^.Args[j].Data.Addr));
      if k >= 0 then Imports[k].Code := -1;
    end;
  end;

  for i := 0 to Bytecode.Code.High do
  begin
    Instr := @Bytecode.Code.Data[i];
    if (Instr^.Code <> bcINVOKE) or (Instr^.Args[0].Pos <> mpGlobal) then Continue;
    k := ImportAt(PtrInt(Instr^.Args[0].Data.Addr));
    if (k >= 0) and (Imports[k].Loc = PtrInt(Instr^.Args[0].Data.Addr)) and (Imports[k].Code >= 0) then
      Instr^ := Bytecode.Code.Data[Imports[k].Code];
  end;
end;

(*
  Folds a static call into one bcCALL:

    PUSH a0 .. PUSH an   (other code may sit between them)
    INVOKE f             ->  CALL f, a0 .. an

  A PUSHREF (a ref parameter passed on: the operand holds the pointer) is
  folded too, marked in the CALL's RefArgs.

  The callee starts `NOOP; NEWFRAME; POP/POPH × k`. Its pops copy the pushed
  values into fixed slots of the new frame, so bcCALL can write them there
  itself and enter the callee after its prologue, skipping the ArgStack and
  2+k dispatches. The callee is unchanged: every other caller (virtual calls,
  closures, threads, host calls, FFI callbacks) still enters through the
  prologue.

  Only plain code may sit between the pushes and the INVOKE (no jumps, no
  jump targets, nothing else that uses the ArgStack), so the k pushes nearest
  the INVOKE are exactly this call's arguments.
*)
procedure TBytecodeEmitter.FuseCalls();
const
  MAX_CALL_ARGS = 4;   // operand slots 1..4
  MAX_SPAN      = 64;  // instructions searched back for the pushes
  BARRIERS = [bcPUSH_FP, bcPUSH_CLOSURE, bcPOP, bcRPOP, bcPOPH,
              bcINVOKE, bcINVOKEX, bcINVOKE_VIRTUAL, bcCALL, bcNEWFRAME,
              bcRET, bcRET_RAISE, bcJMP, bcRELJMP, bcJZ, bcJNZ, bcJNIL, bcJTABLE, bcJTABLE32,
              bcIncTry, bcDecTry, bcRAISE, bcSPAWN, bcFFICALL, bcFFICALL_DYN,
              bcCREATE_CALLBACK, bcJIT, bcSUPER];
var
  i, j, f, k, n, entry, first: Int32;
  IsTarget: array of Boolean;
  Pushes: array[0..MAX_CALL_ARGS-1] of Int32;
  Code: ^TBytecodeInstruction;
  ok: Boolean;
  // FunctionTable sorted by DataLocation (first entry of a location kept),
  // built on the first call of CalleePops
  FnLoc: array of PtrInt;
  FnEntry: array of Int32;
  FnCount: Int32;
  FnBuilt: Boolean;

  procedure BuildFnIndex();
  var a, b, m: Int32; loc: PtrInt;
  begin
    FnBuilt := True;
    FnCount := 0;
    SetLength(FnLoc, Length(Bytecode.FunctionTable));
    SetLength(FnEntry, Length(Bytecode.FunctionTable));
    for a := 0 to High(Bytecode.FunctionTable) do
    begin
      loc := PtrInt(Bytecode.FunctionTable[a].DataLocation);
      // insertion point in the sorted part; an equal location keeps the first
      m := FnCount;
      b := 0;
      while b < m do
        if FnLoc[(b + m) div 2] < loc then b := (b + m) div 2 + 1 else m := (b + m) div 2;
      if (b < FnCount) and (FnLoc[b] = loc) then Continue;
      for m := FnCount downto b + 1 do
      begin
        FnLoc[m] := FnLoc[m - 1];
        FnEntry[m] := FnEntry[m - 1];
      end;
      FnLoc[b] := loc;
      FnEntry[b] := Bytecode.FunctionTable[a].CodeLocation;
      Inc(FnCount);
    end;
  end;

  procedure Mark(t: Int32);
  begin
    if (t >= 0) and (t < Length(IsTarget)) then IsTarget[t] := True;
  end;

  // the callee's pop count, or -1 if its prologue is not the expected one
  function CalleePops(DataLoc: PtrInt; out Entry: Int32): Int32;
  var p, lo, hi: Int32;
  begin
    Result := -1;
    Entry := -1;
    if not FnBuilt then BuildFnIndex();
    lo := 0; hi := FnCount;
    while lo < hi do
      if FnLoc[(lo + hi) div 2] < DataLoc then lo := (lo + hi) div 2 + 1 else hi := (lo + hi) div 2;
    if (lo < FnCount) and (FnLoc[lo] = DataLoc) then
      Entry := FnEntry[lo];
    if (Entry < 0) or (Entry + 1 > Bytecode.Code.High) then Exit;
    if Bytecode.Code.Data[Entry + 1].Code <> bcNEWFRAME then Exit;

    Result := 0;
    p := Entry + 2;
    while (p <= Bytecode.Code.High) and (Bytecode.Code.Data[p].Code in [bcPOP, bcPOPH]) do
    begin
      if (Bytecode.Code.Data[p].Code = bcPOP)  and (Bytecode.Code.Data[p].Args[1].Pos <> mpLocal) then Exit(-1);
      if (Bytecode.Code.Data[p].Code = bcPOPH) and (Bytecode.Code.Data[p].Args[0].Pos <> mpLocal) then Exit(-1);
      Inc(Result);
      Inc(p);
    end;
  end;

begin
  FnBuilt := False;
  if Bytecode.Code.Size = 0 then Exit;

  // A relative jump (JZ, RELJMP, ...) resumes right after JmpTo. Absolute
  // jumps and try handlers differ, so for them treat both as entry points.
  // (Marking JmpTo of an `if ... then f(x)` would rule out the call itself.)
  SetLength(IsTarget, Bytecode.Code.Size + 1);
  for i := 0 to JumpZones.High do
  begin
    if JumpZones.Data[i].Kind <> jkRelative then
      Mark(JumpZones.Data[i].JmpTo);
    Mark(JumpZones.Data[i].JmpTo + 1);
  end;

  for i := 0 to Bytecode.Code.High do
  begin
    Code := @Bytecode.Code.Data[i];
    if (Code^.Code <> bcINVOKE) or (Code^.Args[0].Pos <> mpGlobal) then Continue;

    k := CalleePops(Code^.Args[0].Data.Addr, entry);
    // k = 0: INVOKE + NEWFRAME inline in Run are cheaper than the call to
    // EnterCall, so there is nothing to gain
    if (k < 1) or (k > MAX_CALL_ARGS) then Continue;

    // collect the k nearest pushes, nearest = last pushed
    ok := not IsTarget[i];
    n := 0;
    first := i;
    j := i - 1;
    while ok and (n < k) do
    begin
      if (j < 0) or (i - j > MAX_SPAN) then begin ok := False; Break; end;
      if Bytecode.Code.Data[j].Code in BARRIERS then begin ok := False; Break; end;
      if Bytecode.Code.Data[j].Code in [bcPUSH, bcPUSHREF] then
      begin
        Pushes[k - 1 - n] := j;
        Inc(n);
        first := j;
      end;
      Dec(j);
    end;
    if not ok then Continue;

    // no way into the middle of the sequence
    for j := first + 1 to i do
      if IsTarget[j] then begin ok := False; Break; end;
    if not ok then Continue;

    Code^.Code := bcCALL;
    Code^.RefArgs := 0;
    for f := 0 to k - 1 do
    begin
      Code^.Args[1 + f] := Bytecode.Code.Data[Pushes[f]].Args[0];
      if Bytecode.Code.Data[Pushes[f]].Code = bcPUSHREF then
        Code^.RefArgs := Code^.RefArgs or Byte(1 shl (1 + f));
      Bytecode.Code.Data[Pushes[f]].Code := bcERROR;
    end;
    Code^.nArgs := 1 + k;
  end;
end;

procedure TBytecodeEmitter.Sweep();
var
  NewIndex: array of Int32;
  removalCount, i: Int32;
  zone: TJumpZone;
  instr: ^TBytecodeInstruction;
  newRelativeOffset, newAbsoluteOffset: Int32;
  funcEntry: TFunctionEntry;
  writeIdx: Int32;
begin
  if Bytecode.Code.Size = 0 then Exit;

  SetLength(NewIndex, Bytecode.Code.Size);
  removalCount := 0;
  for i := 0 to Bytecode.Code.High do
  begin
    if Bytecode.Code.Data[i].Code = bcERROR then
    begin
      NewIndex[i] := i - removalCount;
      Inc(removalCount);
    end
    else
      NewIndex[i] := i - removalCount;
  end;

  if removalCount = 0 then Exit;

  for i := 0 to JumpZones.High do
  begin
    zone := JumpZones.Data[i];

    if Bytecode.Code.Data[zone.JmpFrom].Code = bcERROR then
      Continue;

    instr := @Bytecode.Code.Data[zone.JmpFrom];

    case zone.Kind of
      jkAbsolute:
      begin
        if zone.JmpTo >= Length(NewIndex) then
          newAbsoluteOffset := Bytecode.Code.Size - removalCount
        else
          newAbsoluteOffset := NewIndex[zone.JmpTo];

        instr^.Args[0].Data.Arg := newAbsoluteOffset;
      end;

      jkRelative:
      begin
        // If the instruction exactly AT the target was removed, find the NEXT valid target index!
        if zone.JmpTo + 1 >= Length(NewIndex) then
          newAbsoluteOffset := Bytecode.Code.Size - removalCount
        else
          newAbsoluteOffset := NewIndex[zone.JmpTo + 1] - 1;

        newRelativeOffset := newAbsoluteOffset - NewIndex[zone.JmpFrom];

        case instr^.Code of
          bcRELJMP:
            instr^.Args[0].Data.Arg := newRelativeOffset;

          bcJZ, bcJNZ, bcJNIL:
            instr^.Args[1].Data.Arg := newRelativeOffset;
        end;
      end;
    end;
  end;

  for i := 0 to High(Bytecode.FunctionTable) do
  begin
    funcEntry := Bytecode.FunctionTable[i];
    if funcEntry.CodeLocation < Length(NewIndex) then
      funcEntry.CodeLocation := NewIndex[funcEntry.CodeLocation];
    Bytecode.FunctionTable[i] := funcEntry;
  end;

  writeIdx := 0;
  for i := 0 to Bytecode.Code.High do
  begin
    if Bytecode.Code.Data[i].Code <> bcERROR then
    begin
      if i <> writeIdx then
      begin
        Bytecode.Code.Data[writeIdx] := Bytecode.Code.Data[i];
        Bytecode.Docpos.Data[writeIdx] := Bytecode.Docpos.Data[i];
        Bytecode.Settings.Data[writeIdx] := Bytecode.Settings.Data[i];
      end;
      Inc(writeIdx);
    end;
  end;

  Bytecode.Code.FTop := writeIdx - 1;
  Bytecode.Docpos.FTop := writeIdx - 1;
  Bytecode.Settings.FTop := writeIdx - 1;
end;

procedure TBytecodeEmitter.UpdateJumpsAtIR(InsertAt, Offset: Int32);
var
  NewIndex: array of Int32;
  i, oldFrom, newFrom, newTo: Int32;
  zone: TJumpZone;
  instrIR: ^TInstruction;
  newRelativeOffset: Int32;
  fEntry: TFunctionEntry;
begin
  if Intermediate.Code.Size = 0 then Exit;
  if Offset = 0 then Exit;

  SetLength(NewIndex, Intermediate.Code.Size + 1);
  for i := 0 to Intermediate.Code.Size do
    if i < InsertAt then NewIndex[i] := i else NewIndex[i] := i + Offset;

  for i := 0 to JumpZones.High do
  begin
    zone := JumpZones.Data[i];

    if (zone.JmpFrom < 0) or (zone.JmpFrom >= Intermediate.Code.Size) then Continue;
    if (zone.JmpTo   < 0) or (zone.JmpTo   >= Intermediate.Code.Size) then Continue;

    oldFrom := zone.JmpFrom;
    newFrom := NewIndex[zone.JmpFrom];
    newTo   := NewIndex[zone.JmpTo];

    instrIR := @Intermediate.Code.Data[oldFrom];

    case zone.Kind of
      jkAbsolute:
        case instrIR^.Code of
          icJMP, icIncTry: instrIR^.Args[0].Arg := newTo;
        end;
      jkRelative:
      begin
        newRelativeOffset := newTo - newFrom;

        case instrIR^.Code of
          icRELJMP, icJCONT, icJBREAK, icJFUNC:
            instrIR^.Args[0].Arg := newRelativeOffset;
          icJZ, icJNZ, icJNIL:
            instrIR^.Args[1].Arg := newRelativeOffset;
        end;
      end;
    end;

    zone.JmpFrom := newFrom;
    zone.JmpTo   := newTo;
    JumpZones.Data[i] := zone;
  end;

  for i := 0 to High(Intermediate.FunctionTable) do
  begin
    fEntry := Intermediate.FunctionTable[i];
    if fEntry.CodeLocation >= InsertAt then
      fEntry.CodeLocation := fEntry.CodeLocation + Offset;
    Intermediate.FunctionTable[i] := fEntry;
  end;
end;

procedure TBytecodeEmitter.ConstantFold();
var
  i: Int32;
  IR: ^TInstruction;
  left, right, result_v: Variant;
  destType: EExpressBaseType;

  // Read a compile-time value from an operand.
  // Only valid when Pos is mpImm or mpConst.
  function ReadOperand(const D: TInstructionData): Variant;
  var
    c: TConstant;
    tmp1: single;
    tmp2: double;
  begin
    if D.Pos = mpImm then
    begin
      case D.BaseType of
        xtInt8..xtInt64:   Result := D.Arg;
        xtUInt8..xtUInt64: Result := UInt64(D.Arg);
        xtSingle:
          begin
            Move(D.Arg, tmp1, SizeOf(Single));
            Result := tmp1;
          end;
        xtDouble:
          begin
            Move(D.Arg, tmp2, SizeOf(Double));
            Result := tmp2;
          end;
      else
        Result := Null;
      end;
    end
    else // mpConst
    begin
      c := Intermediate.Constants.Data[D.Arg];
      case D.BaseType of
        xtInt8..xtInt64:   Result := c.val_i64;
        xtUInt8..xtUInt64: Result := UInt64(c.val_i64);
        xtSingle:          Result := Single(c.val_f64);
        xtDouble:          Result := c.val_f64;
      else
        Result := Null;
      end;
    end;
  end;

  // Write a folded value back as mpImm into an instruction arg.
  procedure WriteImm(var D: TInstructionData; const V: Variant;
                     AType: EExpressBaseType);
  var
    i64: Int64;
    f32: Single;
    f64: Double;
  begin
    D.Pos      := mpImm;
    D.BaseType := AType;
    D.Arg      := 0;
    case AType of
      xtInt8..xtInt64:
        begin
          i64 := Int64(V);
          Move(i64, D.Arg, SizeOf(Int64));
        end;
      xtUInt8..xtUInt64:
        begin
          i64 := Int64(UInt64(V));
          Move(i64, D.Arg, SizeOf(Int64));
        end;
      xtSingle:
        begin
          f32 := Single(V);
          Move(f32, D.Arg, SizeOf(Single));
        end;
      xtDouble:
        begin
          f64 := Double(V);
          Move(f64, D.Arg, SizeOf(Double));
        end;
    end;
  end;

  function IsFoldableType(T: EExpressBaseType): Boolean;
  begin
    Result := T in (XprIntTypes + XprFloatTypes);
  end;

  function IsFoldablePos(Pos: EMemPos): Boolean;
  begin
    Result := Pos in [mpImm, mpConst];
  end;

begin
  for i := 0 to Intermediate.Code.High do
  begin
    IR := @Intermediate.Code.Data[i];

    // Only fold binary arithmetic and comparison ops
    if not (IR^.Code in [icADD, icSUB, icMUL, icDIV, icMOD, icPOW,
                          icEQ, icNEQ, icLT, icLTE, icGT, icGTE]) then
      Continue;

    // Both source operands must be compile-time constants
    if not IsFoldablePos(IR^.Args[0].Pos) then Continue;
    if not IsFoldablePos(IR^.Args[1].Pos) then Continue;

    // Only fold numeric types - no strings, pointers, managed types
    if not IsFoldableType(IR^.Args[0].BaseType) then Continue;
    if not IsFoldableType(IR^.Args[1].BaseType) then Continue;

    // Destination must be a local (something to write to)
    if IR^.Args[2].Pos <> mpLocal then Continue;

    // Guard against division by zero
    if (IR^.Code in [icDIV, icMOD]) then
    begin
      right := ReadOperand(IR^.Args[1]);
      if (VarType(right) in [varInteger, varInt64, varShortInt,
                              varSmallint, varByte, varWord,
                              varLongWord]) and (Int64(right) = 0) then
        Continue;
      if (VarType(right) in [varSingle, varDouble]) and (Double(right) = 0.0) then
        Continue;
    end;

    left     := ReadOperand(IR^.Args[0]);
    right    := ReadOperand(IR^.Args[1]);
    destType := IR^.Args[0].BaseType;

    if VarIsNull(left) or VarIsNull(right) then Continue;

    result_v := BinaryOp(IR^.Code, left, right, destType);

    if VarIsNull(result_v) then Continue;

    // Comparisons produce a boolean result
    if IR^.Code in [icEQ, icNEQ, icLT, icLTE, icGT, icGTE] then
      destType := xtBool;

    // Rewrite as icMOV dest, imm[folded_value]
    IR^.Code  := icMOV;
    IR^.nArgs := 2;
    // Args[0] = destination (keep as-is, it's already mpLocal)
    // Shift: dest moves to Args[0], result into Args[1]
    IR^.Args[0] := IR^.Args[2];  // dest local
    WriteImm(IR^.Args[1], result_v, destType);
  end;
end;

procedure TBytecodeEmitter.OptInlineIR();
type
  TPushRec = record
    OldIdx: Int32;
    Instr:  TInstruction;
  end;
var
  CSI, i, j, k: Int32;
  CallInstr, Repl: TInstruction;
  CFunc: TFunctionEntry;
  CBody: TInstructionList;
  CFrameSize, CallerNFIdx, CallerSTop, LOffset: Int32;
  ZeroFrom, ZeroLen: Int64;
  PushRecs: array of TPushRec;
  PushCount: Int32;
  PopIdx: array of Int32;
  PopCount: Int32;
  BodyLen, pi, target, funcIdx: Int32;
  Sites: array of record CSI, PushStart, PushCount: Int32; Body: TInstructionList; end;
  nSites, site, shift, OldSz, Extra: Int32;
  ExtraFrame, NewPos: array of Int32;
  ip: ^TInstruction;
  NewCode: TInstructionList;
  NewDocPos: TDocPosList;
  NewSettings: TSettingsList;

  // Setup for binary search: FnOrder holds the function table's indices
  // sorted by DataLocation. The table itself is not in that order once
  // imported units and generic specializations are compiled, and cutting
  // the search at the first entry out of order left nearly every callee
  // unfound (5 of 4124 in the self-host), so nothing was inlined.
  FnOrder: array of Int32;
  procedure SetFunctionTableTop();
  var i, j, gap, t: Int32; key: PtrUInt;
  begin
    SetLength(FnOrder, Length(Self.Intermediate.FunctionTable));
    for i := 0 to High(FnOrder) do FnOrder[i] := i;
    // shell sort by DataLocation (no nested routine: plain loops)
    gap := 1;
    while gap < Length(FnOrder) div 3 do gap := gap * 3 + 1;
    while gap > 0 do
    begin
      for i := gap to High(FnOrder) do
      begin
        t := FnOrder[i];
        key := Self.Intermediate.FunctionTable[t].DataLocation;
        j := i;
        while (j >= gap) and (Self.Intermediate.FunctionTable[FnOrder[j - gap]].DataLocation > key) do
        begin
          FnOrder[j] := FnOrder[j - gap];
          Dec(j, gap);
        end;
        FnOrder[j] := t;
      end;
      gap := gap div 3;
    end;
  end;

  // binary search over FnOrder
  function FindFunc(VarAddr: Int32): Int32;
  var
    LowIdx, HighIdx, MidIdx: Int32;
    CurrentLoc: PtrUInt;
  begin
    Result := -1;
    if VarAddr < 0 then Exit;

    LowIdx := 0;
    HighIdx := High(FnOrder);

    while LowIdx <= HighIdx do
    begin
      MidIdx := LowIdx + (HighIdx - LowIdx) div 2;
      CurrentLoc := Self.Intermediate.FunctionTable[FnOrder[MidIdx]].DataLocation;

      if CurrentLoc = PtrUInt(VarAddr) then
        Exit(FnOrder[MidIdx])
      else if CurrentLoc < PtrUInt(VarAddr) then
        LowIdx := MidIdx + 1
      else
        HighIdx := MidIdx - 1;
    end;
  end;

  // Every function body is wrapped in one try (its cleanup handler). A second
  // IncTry means a user try/except/finally, which Clone cannot carry over:
  // it turns the handlers into icERROR and cuts the body short.
  function HasUserTry(From: Int32): Boolean;
  var
    k, nTry: Int32;
    Instr: TInstruction;
  begin
    Result := False;
    nTry := 0;
    for k := From to Self.Intermediate.Code.Size - 1 do
    begin
      Instr := Self.Intermediate.Code.Data[k];
      if (Instr.Code = icPASS) and (Instr.nArgs > 0) and
         (Instr.Args[0].Pos in [mpImm, mpConst]) and
         (Instr.Args[0].BaseType in XprStringTypes) then
        Exit;
      if Instr.Code in [icIncTry, icGET_EXCEPTION, icUNSET_EXCEPTION] then
      begin
        if Instr.Code <> icIncTry then Exit(True);
        Inc(nTry);
        if nTry > 1 then Exit(True);
      end;
    end;
  end;

  function IsCandidate(const Instr: TInstruction; CallAt: Int32): Boolean;
  var
    funcIdx, fl: Int32;
  begin
    Result := False;
    if Instr.Code <> icINVOKE then Exit;
    if Instr.Args[0].Pos = mpLocal then Exit;

    funcIdx := FindFunc(Instr.Args[0].Addr);
    if funcIdx < 0 then Exit;

    fl := Self.Intermediate.FunctionTable[funcIdx].CodeLocation + 1;
    if fl >= Self.Intermediate.Code.Size then Exit;
    // explicit only: {$inline on} at the call allows it, @inline on the
    // callee asks for it
    if not Self.Intermediate.Settings.Data[CallAt].CanInline then Exit;
    if not Self.Intermediate.Settings.Data[fl].InlineMarked then Exit;
    if Self.Intermediate.Code.Data[fl].Code <> icNEWFRAME then Exit;
    if HasUserTry(fl) then Exit;
    Result := Self.Intermediate.Code.Data[fl].Args[0].Arg <= INLINE_MAX_FRAME_SZ;
  end;

  function Clone(const AFunc: TFunctionEntry): TInstructionList;
  var
    S, cur, E, B, N, i: Int32;
    exceptStart, exceptInClone: Int32;
    Instr: TInstruction;
  begin
    Result.Init([]);

    S   := AFunc.CodeLocation;
    cur := S + 1;
    E   := Self.Intermediate.Code.Size - 1;

    while cur < Self.Intermediate.Code.Size do
    begin
      Instr := Self.Intermediate.Code.Data[cur];
      if (Instr.Code = icPASS) and (Instr.nArgs > 0) and
         (Instr.Args[0].Pos in [mpImm, mpConst]) and
         (Instr.Args[0].BaseType in XprStringTypes) then
        begin E := cur - 1; break; end;
      Inc(cur);
    end;

    B := S + 1;
    N := E - B + 1;
    if N <= 0 then Exit;

    SetLength(Result.Data, N);
    Result.FTop := N - 1;
    System.Move(Self.Intermediate.Code.Data[B], Result.Data[0], N * SizeOf(TInstruction));

    exceptStart   := -1;
    exceptInClone := -1;

    for i := 0 to Result.Size - 1 do
      case Result.Data[i].Code of
        icNEWFRAME: ;
        icIncTry:
        begin
          exceptStart   := Result.Data[i].Args[0].Addr;
          exceptInClone := exceptStart - B;
          Result.Data[i].Code  := icERROR;
          Result.Data[i].nArgs := 0;
        end;
        icDecTry, icRET_RAISE:
        begin
          Result.Data[i].Code  := icERROR;
          Result.Data[i].nArgs := 0;
        end;
      end;

    if (exceptInClone > 0) and (exceptInClone < Result.Size) then
      for i := exceptInClone to Result.Size - 1 do
      begin
        Result.Data[i].Code  := icERROR;
        Result.Data[i].nArgs := 0;
      end;
  end;

  // The NEWFRAME of the function the code at From belongs to. A nested
  // function's body sits inside its parent's code, ended by its RET_RAISE:
  // walking back, a site after it must skip that whole body, or the
  // nested function's frame grows while the parent's frame, which the
  // inlined body's locals are laid out in, stays too small.
  function FindNF(From: Int32): Int32;
  var k, depth: Int32;
  begin
    depth := 0;
    for k := From downto 0 do
      case Self.Intermediate.Code.Data[k].Code of
        icRET_RAISE: if k < From then Inc(depth);
        icNEWFRAME:
          if depth = 0 then Exit(k) else Dec(depth);
      end;
    Result := -1;
  end;

  function BodyNF(const Body: TInstructionList): Int32;
  var k: Int32;
  begin
    for k := 0 to Body.Size - 1 do
      if Body.Data[k].Code = icNEWFRAME then Exit(Body.Data[k].Args[0].Arg);
    Result := -1;
  end;

  procedure SweepIntermediate();
  var
    NewIdx: array of Int32;
    removed, k: Int32;
    zone2: TJumpZone;
    ip: ^TInstruction;
    newRel, newAbs: Int32;
    fe: TFunctionEntry;
    writeIdx: Int32;
  begin
    if Self.Intermediate.Code.Size = 0 then Exit;

    SetLength(NewIdx, Self.Intermediate.Code.Size);
    removed := 0;
    for k := 0 to Self.Intermediate.Code.High do
    begin
      if Self.Intermediate.Code.Data[k].Code = icERROR then
      begin
        NewIdx[k] := k - removed;
        Inc(removed);
      end
      else
        NewIdx[k] := k - removed;
    end;

    if removed = 0 then Exit;

    Self.BuildJumpZones();

    for k := 0 to JumpZones.High do
    begin
      zone2 := JumpZones.Data[k];

      if Self.Intermediate.Code.Data[zone2.JmpFrom].Code = icERROR then Continue;

      ip := @Self.Intermediate.Code.Data[zone2.JmpFrom];

      case zone2.Kind of
        jkAbsolute:
        begin
          if zone2.JmpTo >= Length(NewIdx) then
            newAbs := Self.Intermediate.Code.Size - removed
          else
            newAbs := NewIdx[zone2.JmpTo];

          case ip^.Code of
            icJMP, icIncTry: ip^.Args[0].Arg := newAbs;
          end;
        end;
        jkRelative:
        begin
          if zone2.JmpTo + 1 >= Length(NewIdx) then
            newAbs := Self.Intermediate.Code.Size - removed
          else
            newAbs := NewIdx[zone2.JmpTo + 1] - 1;

          newRel := newAbs - NewIdx[zone2.JmpFrom];
          case ip^.Code of
            icRELJMP, icJCONT, icJBREAK, icJFUNC: ip^.Args[0].Arg := newRel;
            icJZ, icJNZ, icJNIL:                  ip^.Args[1].Arg := newRel;
          end;
        end;
      end;
    end;

    for k := 0 to High(Self.Intermediate.FunctionTable) do
    begin
      fe := Self.Intermediate.FunctionTable[k];
      if (fe.CodeLocation < Length(NewIdx)) then
        fe.CodeLocation := NewIdx[fe.CodeLocation];
      Self.Intermediate.FunctionTable[k] := fe;
    end;

    writeIdx := 0;
    for k := 0 to Self.Intermediate.Code.High do
    begin
      if Self.Intermediate.Code.Data[k].Code <> icERROR then
      begin
        if k <> writeIdx then
        begin
          Self.Intermediate.Code.Data[writeIdx] := Self.Intermediate.Code.Data[k];
          Self.Intermediate.DocPos.Data[writeIdx] := Self.Intermediate.DocPos.Data[k];
          Self.Intermediate.Settings.Data[writeIdx] := Self.Intermediate.Settings.Data[k];
        end;
        Inc(writeIdx);
      end;
    end;

    Self.Intermediate.Code.FTop := writeIdx - 1;
    Self.Intermediate.DocPos.FTop := writeIdx - 1;
    Self.Intermediate.Settings.FTop := writeIdx - 1;

    SetFunctionTableTop(); // recompute;
  end;

begin
  SetFunctionTableTop();

  // Pass 1 reads the code as it came in and decides every call site to
  // inline, with its cloned body. Pass 2 then rebuilds the code once with
  // all bodies in place. Inserting one body at a time cost a copy of the
  // whole program and a rebuild of every jump zone per call site, which
  // was quadratic and never finished on the self-host (thousands of
  // Length/High call sites).
  SetLength(ExtraFrame, Self.Intermediate.Code.Size);
  nSites := 0;
  CSI := 0;
  while CSI < Self.Intermediate.Code.Size do
  begin
    CallInstr := Self.Intermediate.Code.Data[CSI];

    if not IsCandidate(CallInstr, CSI) then
    begin
      Inc(CSI);
      Continue;
    end;

    CallerNFIdx := FindNF(CSI);
    if CallerNFIdx = -1 then begin Inc(CSI); Continue; end;

    funcIdx := FindFunc(CallInstr.Args[0].Addr);
    if funcIdx < 0 then begin Inc(CSI); Continue; end;

    CFunc := Self.Intermediate.FunctionTable[funcIdx];
    CBody := Clone(CFunc);

    if CBody.Size = 0 then begin Inc(CSI); Continue; end;

    CFrameSize := BodyNF(CBody);
    if CFrameSize < 0 then begin Inc(CSI); Continue; end;

    // each inlined body gets its own region past the caller's frame, and a
    // caller grows by at most INLINE_MAX_GROWTH: deep recursion should not
    // run out of VM stack because of what was inlined
    if ExtraFrame[CallerNFIdx] + CFrameSize > INLINE_MAX_GROWTH then begin Inc(CSI); Continue; end;
    CallerSTop := Self.Intermediate.Code.Data[CallerNFIdx].Args[0].Arg + ExtraFrame[CallerNFIdx];
    LOffset    := CallerSTop;

    j := CSI - 1;
    while (j >= 0) and (Self.Intermediate.Code.Data[j].Code in[icPUSH, icPUSHREF]) do
      Dec(j);
    Inc(j);
    PushCount := CSI - j;

    SetLength(PushRecs, PushCount);
    for i := 0 to PushCount - 1 do
    begin
      PushRecs[i].OldIdx := j + i;
      PushRecs[i].Instr  := Self.Intermediate.Code.Data[j + i];
    end;

    for i := 0 to CBody.Size - 1 do
      for k := 0 to CBody.Data[i].nArgs - 1 do
        if CBody.Data[i].Args[k].Pos = mpLocal then
          Inc(CBody.Data[i].Args[k].Arg, LOffset);

    // The body's NEWFRAME becomes a fill over what the call would have zeroed,
    // if anything (see xpr.FrameInit): also right for a body in a loop.
    ZeroFrom := FrameZeroLo(CBody.Data[0].Args[4].Arg);
    ZeroLen  := Max(FrameZeroHi(CBody.Data[0].Args[4].Arg), FrameZeroHi(CBody.Data[0].Args[3].Arg));
    ZeroLen  := Min(ZeroLen, CFrameSize) - ZeroFrom;
    FillChar(CBody.Data[0], SizeOf(TInstruction), 0);
    CBody.Data[0].Code := icERROR;
    if ZeroLen > 0 then
    begin
      CBody.Data[0].Code  := icFILL;
      CBody.Data[0].nArgs := 3;
      CBody.Data[0].Args[0].Pos := mpLocal;
      CBody.Data[0].Args[0].Arg := LOffset + ZeroFrom;
      CBody.Data[0].Args[1].Pos := mpImm;
      CBody.Data[0].Args[1].Arg := ZeroLen;
      CBody.Data[0].Args[2].Pos := mpImm;
    end;

    PopCount := 0;
    i := 1;
    while (i < CBody.Size) and (CBody.Data[i].Code in[icPOP, icPOPH]) do
      begin Inc(PopCount); Inc(i); end;

    if PopCount <> PushCount then begin Inc(CSI); Continue; end;

    SetLength(PopIdx, PopCount);
    for i := 0 to PopCount - 1 do
      PopIdx[i] := 1 + i;

    for k := 0 to PopCount - 1 do
    begin
      pi := PushCount - 1 - k;
      FillChar(Repl, SizeOf(Repl), 0);

      // PUSH pushes the variable's address, PUSHREF the address it holds.
      if (CBody.Data[PopIdx[k]].Code = icPOPH) and
         (PushRecs[pi].Instr.Code = icPUSHREF) then
      begin
        // the parameter takes the pointer held by the caller's ref variable
        Repl.Code    := icMOV;
        Repl.nArgs   := 3;
        Repl.Args[0] := CBody.Data[PopIdx[k]].Args[0];
        Repl.Args[1] := PushRecs[pi].Instr.Args[0];
        Repl.Args[0].BaseType := xtPointer;
        Repl.Args[1].BaseType := xtPointer;
        Repl.Args[2] := Repl.Args[1];
        Repl.Args[2].Pos  := mpImm;
        Repl.Args[2].Arg  := SizeOf(Pointer);
        Repl.Args[2].BaseType := xtUnknown;
      end
      else if CBody.Data[PopIdx[k]].Code = icPOPH then
      begin
        Repl.Code    := icADDR;
        Repl.nArgs   := 2;
        Repl.Args[0] := CBody.Data[PopIdx[k]].Args[0];
        Repl.Args[1] := PushRecs[pi].Instr.Args[0];
      end
      else if PushRecs[pi].Instr.Code = icPUSHREF then
      begin
        // the parameter takes a copy of the value the caller's ref points to
        Repl.Code    := icDREF;
        Repl.nArgs   := 3;
        Repl.Args[0] := CBody.Data[PopIdx[k]].Args[1];
        Repl.Args[1] := PushRecs[pi].Instr.Args[0];
        Repl.Args[2] := CBody.Data[PopIdx[k]].Args[0]; //POP size
      end
      else {if icPOP then}
      begin
        Repl.Code             := icMOV;
        Repl.nArgs            := 3;
        Repl.Args[0]          := CBody.Data[PopIdx[k]].Args[1];
        Repl.Args[0].BaseType := CBody.Data[PopIdx[k]].Args[1].BaseType;
        Repl.Args[1]          := PushRecs[pi].Instr.Args[0];
        Repl.Args[2]          := CBody.Data[PopIdx[k]].Args[0]; //POP size
      end;

      CBody.Data[PopIdx[k]] := Repl;
    end;

    for i := 0 to CBody.Size - 1 do
      if CBody.Data[i].Code = icRET then
      begin
        FillChar(CBody.Data[i].Args[0], SizeOf(TInstructionData), 0);
        CBody.Data[i].Code        := icRELJMP;
        CBody.Data[i].Args[0].Arg := $7FFFFFFE; // sentinel
        CBody.Data[i].Args[0].Pos := mpImm;
        CBody.Data[i].Args[0].BaseType := xtUnknown;
        CBody.Data[i].nArgs       := 1;
      end;

    BodyLen := CBody.Size;

    // a return leaves the body for the instruction after it: the call
    // slot, which pass 2 puts right after the body
    for i := 0 to BodyLen - 1 do
      if (CBody.Data[i].Code = icRELJMP) and (CBody.Data[i].Args[0].Arg = $7FFFFFFE) then
        CBody.Data[i].Args[0].Arg := BodyLen - i - 1;

    Inc(ExtraFrame[CallerNFIdx], CFrameSize);

    if nSites = Length(Sites) then SetLength(Sites, 2 * nSites + 16);
    Sites[nSites].CSI       := CSI;
    Sites[nSites].PushStart := j;
    Sites[nSites].PushCount := PushCount;
    Sites[nSites].Body      := CBody;
    Inc(nSites);

    Inc(CSI);
  end;

  if nSites > 0 then
  begin
    OldSz := Self.Intermediate.Code.Size;
    Extra := 0;
    for k := 0 to nSites - 1 do Inc(Extra, Sites[k].Body.Size);

    // NewPos[i]: where old instruction i lands; a body goes in before its call
    SetLength(NewPos, OldSz + 1);
    site := 0; shift := 0;
    for i := 0 to OldSz - 1 do
    begin
      if (site < nSites) and (Sites[site].CSI = i) then
      begin
        Inc(shift, Sites[site].Body.Size);
        Inc(site);
      end;
      NewPos[i] := i + shift;
    end;
    NewPos[OldSz] := OldSz + shift;

    // jumps of the old code, to their new places
    for i := 0 to OldSz - 1 do
    begin
      ip := @Self.Intermediate.Code.Data[i];
      case ip^.Code of
        icJMP, icIncTry:
          if (ip^.Args[0].Arg >= 0) and (ip^.Args[0].Arg <= OldSz) then
            ip^.Args[0].Arg := NewPos[ip^.Args[0].Arg];
        icRELJMP, icJBREAK, icJCONT, icJFUNC:
          begin
            target := i + ip^.Args[0].Arg;
            if (target >= 0) and (target <= OldSz) then
              ip^.Args[0].Arg := NewPos[target] - NewPos[i];
          end;
        icJZ, icJNZ, icJNIL:
          begin
            target := i + ip^.Args[1].Arg;
            if (target >= 0) and (target <= OldSz) then
              ip^.Args[1].Arg := NewPos[target] - NewPos[i];
          end;
      end;
    end;

    for i := 0 to High(Self.Intermediate.FunctionTable) do
    begin
      CFunc := Self.Intermediate.FunctionTable[i];
      if CFunc.CodeLocation < PtrUInt(OldSz) then
        CFunc.CodeLocation := NewPos[CFunc.CodeLocation];
      Self.Intermediate.FunctionTable[i] := CFunc;
    end;

    for i := 0 to OldSz - 1 do
      if ExtraFrame[i] <> 0 then
        Inc(Self.Intermediate.Code.Data[i].Args[0].Arg, ExtraFrame[i]);

    // the pushes and the call itself are gone: the body took their place
    for k := 0 to nSites - 1 do
    begin
      for i := 0 to Sites[k].PushCount - 1 do
        Self.Intermediate.Code.Data[Sites[k].PushStart + i].Code := icERROR;
      Self.Intermediate.Code.Data[Sites[k].CSI].Code := icERROR;
    end;

    // sized once, with room for the lists to grow after
    NewCode.Init([]);
    NewDocPos.Init([]);
    NewSettings.Init([]);
    SetLength(NewCode.Data, OldSz + Extra + 32);
    SetLength(NewDocPos.Data, OldSz + Extra + 32);
    SetLength(NewSettings.Data, OldSz + Extra + 32);
    j := 0;
    site := 0;
    for i := 0 to OldSz - 1 do
    begin
      if (site < nSites) and (Sites[site].CSI = i) then
      begin
        for k := 0 to Sites[site].Body.Size - 1 do
        begin
          NewCode.Data[j]     := Sites[site].Body.Data[k];
          NewDocPos.Data[j]   := Self.Intermediate.DocPos.Data[i];
          NewSettings.Data[j] := Self.Intermediate.Settings.Data[i];
          Inc(j);
        end;
        Inc(site);
      end;
      NewCode.Data[j]     := Self.Intermediate.Code.Data[i];
      NewDocPos.Data[j]   := Self.Intermediate.DocPos.Data[i];
      NewSettings.Data[j] := Self.Intermediate.Settings.Data[i];
      Inc(j);
    end;
    NewCode.FTop     := j - 1;
    NewDocPos.FTop   := j - 1;
    NewSettings.FTop := j - 1;

    Self.Intermediate.Code     := NewCode;
    Self.Intermediate.DocPos   := NewDocPos;
    Self.Intermediate.Settings := NewSettings;
    Self.BuildJumpZones();
  end;
  SweepIntermediate();
end;

end.
