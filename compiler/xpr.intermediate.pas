unit xpr.Intermediate;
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
  Intermediate representation for Expr language
  Simplified, generic operations before final bytecode lowering
}
{$I header.inc}

interface

uses 
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.Dictionary;

type
  EIntermediate = (
    icNOOP,
    icERROR,

    icPASS,
    // Runs a section of a unit's code, by its number. The linker makes it a jump.
    icSECTION,
    // Control flow
    icJMP, icRELJMP, icJFUNC, icJCONT, icJBREAK,
    // Dynamic Object
    icNEW,
    icRELEASE,
    icDYNCAST,
    icCLASSREF,
    icIS,
    // Function frame allocation
    icNEWFRAME,
    // Stack manipulation
    icPUSH, icPUSHREF,
    icPUSH_FP,icPUSH_CLOSURE,
    icPOP, icRPOP,
    icPOPH, icPOPPtr,
    icLOAD_GLOBAL, icLOAD_EXTERN, icCOPY_GLOBAL,
    // Function calls
    icPRINT,
    icINVOKE, icINVOKEX, icINVOKE_VIRTUAL,
    icFFICALL, icFFICALL_DYN,
    icRET,
    icRET_RAISE,
    icSPAWN,
    icCREATE_CALLBACK,

    // Conditional jumps
    icJZ, icJNZ, icJNIL,
    // Jump table: [subject, low, count], followed by count+1 RELJMPs, see XTree_Case
    icJTABLE,
    // try-except
    icRAISE,
    icGET_EXCEPTION,
    icUNSET_EXCEPTION,
    icSET_ERRHANDLER,
    icIncTry,
    icDecTry,
    // Data movement and management
    icFILL,
    icMOV,
    icMOVH,
    icADDR,
    icDREF,
    // Array management
    icREFCNT, icINCLOCK, icDECLOCK,
    icUNIQUE_LIT,
    icBCHK,
    // Fused multiply-add (generic)
    icFMA,
    // Unary minus
    icUSUB,
    // Binary arithmetic and logic
    icADD, icSUB, icMUL, icDIV, icMOD, icPOW,
    icEQ, icGTE, icGT, icLT, icLTE, icNEQ,
    icBND, icBOR, icSHL, icSHR, icXOR, icSAR,
    icNOT, icINV
  );

  TConstant = packed record
    typ: EExpressBaseType;
    case Byte of
      0: (raw: array[0..7] of Byte);
      1: (val_b: Boolean);
      2: (val_c: AnsiChar);
      3: (val_uc: WideChar);
      4: (val_i8: Int8);
      5: (val_i16: Int16);
      6: (val_i32: Int32);
      7: (val_i64: Int64);
      8: (val_u8: UInt8);
      9: (val_u16: UInt16);
      10: (val_u32: UInt32);
      11: (val_u64: UInt64);
      12: (val_f32: Single);
      13: (val_f64: Double);
      14: (val_p: Pointer);
  end;
  TConstantList = specialize TArrayList<TConstant>;

  // Instruction argument metadata
  TInstructionData = packed record
    Pos: EMemPos;
    BaseType: EExpressBaseType;

    Reference: Boolean;    // ref arguments for example
    IsTemporary: Boolean;  // Difference is that temp vars are **unmanaged**
    NestingLevel: Integer; // scope = nonlocal

    case Byte of
      0: (Arg: Int64);
      1: (Addr: PtrInt);
      2: (i32: Int32);
  end;
  TInstructionDataList = specialize TArrayList<TInstructionData>;

  TInstruction = record
    Args: array[0..4] of TInstructionData;
    Code: EIntermediate;
    nArgs: Byte;
  end;
  TInstructionList = specialize TArrayList<TInstruction>;
  TDocPosList      = specialize TArrayList<TDocPos>;
  TSettingsList    = specialize TArrayList<TCompilerSettings>;

  // A variable's place in its function's frame, for xpr.FrameInit
  EFrameVarKind = (fvPlain, fvStatic {a static array, its header is before it});
  TFrameVar = record
    Addr, Size: Int64;
    Kind: EFrameVarKind;
  end;
  TFrameVarArray = array of TFrameVar;

const
  // What icSECTION runs in a unit of a group (TCodeUnit.Linked), beside the
  // imports: what waited for its interface, and what comes after that
  SECTION_WAITING = Low(Int32);
  SECTION_REST    = Low(Int32) + 1;

type
  // Every unit is compiled to code of its own (see xpr.linker). What one unit
  // numbers for itself is written as unit shl 32 + number: the offset of a
  // global variable, a constant, a string. So any unit can refer to another's
  // globals before the linker has placed them.
  ESectionKind = (
    skInit,     // top-level code, run where the unit is imported
    skFinish,   // a finalization section, at program exit
    skRelease,  // the release of the unit's globals, after those
    skFunction  // the body of one function
  );

  TCodeSection = record
    Kind: ESectionKind;
    UnitID: Int32;
    Code: TInstructionList;
    DocPos: TDocPosList;
    Settings: TSettingsList;
    // skFunction: its variable, and its place in a class's VMT
    DataLocation: Int64;
    ClassID, VMTIndex: Int32;
  end;
  TCodeSectionArray = array of TCodeSection;

  // An import as it was asked for: enough to do it again
  TUnitImport = record
    Path, Alias: string;
    UsesUnit: Boolean;          // a `uses` of a unit that keeps a namespace of its own
    ByUses: Boolean;            // a `uses` of any other: TCompilerContext.ImportUnit
    ForItself: Boolean;         // who imports the importer does not get its names
    IsSystem: Boolean;          // what it declares is Express's own (TCompilerContext.SystemDecl)
    NS: string;                 // the namespace of the importer
    Settings: TCompilerSettings; // in force there: the unit starts with them
    Key: string;                // see TCodeUnit.Key
    ResolvedPath: string;
    Implicit: string;           // the unit that the file uses without asking (TCompilerContext.ImplicitUnit)
    InitSection: Int32;         // from a file: what this import runs, or -1
  end;
  TUnitImportArray = array of TUnitImport;

  TCodeUnit = record
    Name: string;       // the file it came from
    Ident: string;      // what it calls itself: `unit Ident`
    FrameTop: Int64;    // end of its globals, a unit address
    Constants: TConstantList;
    StringTable: TStringArray;
    StringMap: TStringToIntDict;
    FrameVars: array of TFrameVarArray;
    UsesUnits: array of Int32;  // the units it imports
    // and by what name: '' for `as *`, whose names it has as if they were its own
    Links: array of record
      Alias: string;
      UnitID: Int32;
      ForItself: Boolean; // not for those that have the names of this unit
    end;
    Key: string;        // of the import that made it (TCompilerContext.UnitIDs)
    NS: string;         // what its names are declared with
    Imports: array of TUnitImport; // all it imports, in order
    SourceHash: UInt64;
    Included: TStringArray;        // files its source includes (Pascal)
    EndSettings: TCompilerSettings; // in force after its import
    ReleaseSection: Int32; // read from a file (xpr.unitfile): its skRelease, else -1
    FileHash: UInt64;      // and what its importers depend on, else 0
    // One of a group of units that use each other, compiled for their files.
    // Which of them the program imports first decides what runs where: its
    // code only marks the places (SECTION_REST, .. and -1 - n for import n).
    Linked: Boolean;
    IfaceImports: Int32;   // the imports of its interface; -1: it has none
    RestSection: Int32;    // the section after its interface, or -1
  end;
  TCodeUnitArray = array of TCodeUnit;

  TIntermediateCode = record
    Code: TInstructionList;
    DocPos: TDocPosList;
    Constants: TConstantList;
    Settings: TSettingsList;
    StackPosArr: array of SizeInt;
    FunctionTable: TFunctionTable;
    StringTable: TStringArray;
    ClassVMTs: specialize TArrayList<TVirtualMethodTable>;
    CycleHeap: TObject; // TCycleHeap, when a class needs one
    NativeImports: array of Pointer; // PXprNativeImport
    FrameVars: array of TFrameVarArray; // a NEWFRAME's Args[3] is its index + 1

    procedure Init();
    procedure Free();

    function AddInstruction(const OP: TInstruction; Pos: TDocPos; Setting: TCompilerSettings): Int32; inline;
    function AddNativeImport(Import: Pointer{PXprNativeImport}): Int32;
    function RemoveInstructionId(Index: Int32): TInstruction; inline;
    function GetTop(): EIntermediate;
    function ToString(Colorize: Boolean = False): string;
  end;

function Constant(constref Value: Variant; Typ: EExpressBaseType): TConstant;
procedure Swap(var x,y: TInstructionData); inline;

// The two parts of a unit address. An offset may be a little below zero: the
// address of item 0 of an array that starts at 1000.
function UnitAddr(UnitID: Int32; Offset: Int64): Int64; inline;
function UnitOfAddr(Addr: Int64): Int32; inline;
function OffsetOfAddr(Addr: Int64): Int64; inline;

operator = (Left, Right: TInstructionData): Boolean;

implementation

uses typinfo, xpr.Utils;

operator = (Left, Right: TInstructionData): Boolean;
begin
  // Dont check basetype, as it might be irrelevant, legal casts.
  Result := (Left.Pos = Right.Pos) and (Left.Arg = Right.Arg);
end;

procedure Swap(var x,y: TInstructionData);
var t: TInstructionData;
begin
  t := y;
  y := x;
  x := t;
end;

function UnitAddr(UnitID: Int32; Offset: Int64): Int64;
begin
  Result := (Int64(UnitID) shl 32) + Offset;
end;

function UnitOfAddr(Addr: Int64): Int32;
begin
  Result := Int32((Addr + $80000000) shr 32);
end;

function OffsetOfAddr(Addr: Int64): Int64;
begin
  Result := Addr - (Int64(UnitOfAddr(Addr)) shl 32);
end;

function Constant(constref Value: Variant; Typ: EExpressBaseType): TConstant;
begin
  Result.Typ := Typ;
  Result.val_i64 := 0; // zero fill
  case Typ of
    xtBool:       Result.val_b   := Boolean(Value);
    xtAnsiChar:   Result.val_c   := AnsiChar(Value);
    xtUnicodeChar:Result.val_uc  := UnicodeChar(Value);
    xtInt8:       Result.val_i8  := Int8(Value);
    xtInt16:      Result.val_i16 := Int16(Value);
    xtInt32:      Result.val_i32 := Int32(Value);
    xtInt64:      Result.val_i64 := Int64(Value);
    xtUInt8:      Result.val_u8  := UInt8(Value);
    xtUInt16:     Result.val_u16 := UInt16(Value);
    xtUInt32:     Result.val_u32 := UInt32(Value);
    xtUInt64:     Result.val_u64 := UInt64(Value);
    xtSingle:     Result.val_f32 := Single(Value);
    xtDouble:     Result.val_f64 := Double(Value);
    xtPointer:    Result.val_p   := Pointer(PtrInt(Value));
    xtAnsiString,
    xtUnicodeString: Result.val_p := @Value;
  end;
end;

procedure TIntermediateCode.Init();
begin
  ClassVMTs.Init([]);
  Code.Init([]);
  DocPos.Init([]);
  Settings.Init([]);
  Constants.Init([]);
  SetLength(FunctionTable, 0);
  SetLength(StringTable, 0);
  SetLength(FrameVars, 0);
end;

procedure TIntermediateCode.Free();
var i: Int32;
begin
  Code.Free;
  DocPos.Free;
  Constants.Free;

  for i := 0 to High(NativeImports) do
    if NativeImports[i] <> nil then
      FreeMem(NativeImports[i]);
  NativeImports := nil;
end;

function TIntermediateCode.AddInstruction(const OP: TInstruction; Pos: TDocPos; Setting: TCompilerSettings): Int32;
begin
  DocPos.Add(Pos);
  Settings.Add(Setting);
  Result := Code.Add(OP);
end;

function TIntermediateCode.AddNativeImport(Import: Pointer): Int32;
begin
  Result := Length(NativeImports);
  SetLength(NativeImports, Result + 1);
  NativeImports[Result] := Import;
end;

function TIntermediateCode.RemoveInstructionId(Index: Int32): TInstruction;
begin
  DocPos.Delete(Index);
  Result := Code.Pop(Index);
end;

function TIntermediateCode.GetTop(): EIntermediate;
begin
  if Code.High < 0 then
    Exit(icNOOP);
  Result := Code.Data[Code.High].Code;
end;

function TIntermediateCode.ToString(Colorize: Boolean = False): string;
var
  i, j: Integer;
  this: TInstruction;
  lineStr, idxStr, opStr, argStr, posColor, posName, typeStr, valStr: string;
  TSA: TStringArray;
begin
  Result := '';
  for i := 0 to Code.High do
  begin
    this := Code.Data[i];

    if (this.Code = icPASS) and (this.nArgs = 1) and (this.Args[0].BaseType = xtString) then
    begin
      Result += 'Function body: '+Self.StringTable[this.Args[0].Addr] + LineEnding;
      continue;
    end;

    // Format line and index
    if Colorize then
    begin
      lineStr := _LWHITE_ + 'L' + DocPos.Data[i].Line.ToString + _WHITE_;
      idxStr  := _LWHITE_ + '#' + i.ToString + _WHITE_;
      opStr   := _AQUA_    + GetEnumName(TypeInfo(EIntermediate), Ord(this.Code)) + _WHITE_;
    end
    else
    begin
      lineStr := 'L' + DocPos.Data[i].Line.ToString;
      idxStr  := '#' + i.ToString;
      opStr   := GetEnumName(TypeInfo(EIntermediate), Ord(this.Code));
    end;

    // Build aligned argument string: pos(type:value)
    argStr := '';
    for j := 0 to this.nArgs - 1 do
    begin
      with this.Args[j] do
      begin
        // Memory position label
        case Pos of
          mpImm:    begin posName := 'imm  '; if Colorize then posColor := _PURPLE_ else posColor := ''; end;
          mpLocal:  begin posName := 'loc  '; if Colorize then posColor := _YELLOW_ else posColor := ''; end;
          mpHeap:   begin posName := 'heap '; if Colorize then posColor := _GREEN_  else posColor := ''; end;
          mpConst:  begin posName := 'const'; if Colorize then posColor := _BLUE_   else posColor := ''; end;
          mpGlobal: begin posName := 'glob ';  if Colorize then posColor := _AQUA_   else posColor := ''; end;
          else      begin posName := 'unk  '; if Colorize then posColor := _RED_    else posColor := ''; end;
        end;

        // Type and value
        typeStr := BT2SM(BaseType);
        if (this.Code = icINVOKE) and (j = 0) and (this.Args[2].BaseType = xtString) then
        begin
          valStr := Self.StringTable[this.Args[2].Addr];
        end else  begin
          valStr := IntToStr(Arg);
        end;
        if Length(valStr) > 8 then begin SetLength(ValStr, 6); valStr += '..'; end;

        // Compose formatted argument string
        argStr += Format('%s%s[%-3s:%s] %s|',
          [posColor, posName, typeStr, valStr, _WHITE_]);
      end;
    end;

    // Final line assembly
    lineStr := Format('%-15s %-12s %-28s', [lineStr, idxStr, opStr]);

    TSA := argStr.Split('|');
    argStr := '';
    for j:=0 to High(TSA)-1 do
      argStr += '%-29s';
    argStr += '%s';

    case Length(TSA) of
      1: argStr := Format(argStr, [TSA[0]]);
      2: argStr := Format(argStr, [TSA[0], TSA[1]]);
      3: argStr := Format(argStr, [TSA[0], TSA[1], TSA[2]]);
      4: argStr := Format(argStr, [TSA[0], TSA[1], TSA[2], TSA[3]]);
      5: argStr := Format(argStr, [TSA[0], TSA[1], TSA[2], TSA[3], TSA[4]]);
      6: argStr := Format(argStr, [TSA[0], TSA[1], TSA[2], TSA[3], TSA[4], TSA[5]]);
    else argStr := '';
    end;

    Result += lineStr + argStr + LineEnding;
  end;
end;


end.
