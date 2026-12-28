unit xpr.UnitFile;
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
  Precompiled units: one file for each imported unit, with what the compiler
  made of it. An import whose file is up to date is read from there, and its
  source is not parsed or compiled.

  A unit is compiled on its own to make its file (TUnitCache.OnBuild), so that
  nothing in it depends on the program that uses it. Then it is read back,
  also the first time.

  The file
    head        version, checksum, what it was made from and with (TUnitData)
    interface   the types and names the unit declares, and its generics. Its
                hash (IfaceHash, with those of its imports) is what importers
                depend on: they stay valid when only code changes.
    code        constants, strings and sections (see xpr.linker)

  What belongs to someone else is named, never copied:
    - a global: the unit's place in the list `units` of the file, and offset
    - a type: likewise, and its number in that unit's table (ctx.UnitTypes)
    - a class ID: the type of the class
    - a native routine or variable of the host: its name
    - the header of a static array (StaticRangeHeader): its count
    - an object that stands for an address (ConstObject): the address
    - a C function: its library and name
  The system library and the host's names have fixed numbers, as they are the
  same in every compile by the same host (TUnitCache.PreludeHash).

  Generics are kept as the tokens they were parsed from, and parsed again
  (PutTemplates, GetTemplates: nothing else knows how they are stored). In
  Pascal those are the tokens of the unit's declarations, with the bodies of
  the generics' methods and of no other routine (PutPascal,
  ParsePascalSource).

  Units that use each other are a group (TUnitCache.FindGroup). They are
  compiled together, always from the same one of them, and each gets a file.
  Those are made, checked and read together: all types first, then the names,
  then the code. Which of them a program uses first decides the order that
  their code runs in, so that is worked out when they are read (TGroupReader).

  Raises EUnitFile for what cannot be written: the unit is then always
  compiled from source, and so is what imports it.

  An exported unit (TUnitCache.ExportUnit) is one file with the files of the
  unit and of all it imports, for Express programs that import it and for
  Pascal programs that use it. It needs no source, so what is wrong with it is
  an error (EExportedUnit). It has nothing of where it was made: strings in it
  with ExportMark stand for something of the importer (TImporter):
    mark                the name it is imported as
    mark ::             the namespace that is
    mark / file.xpr     a source file, now `<path>.xpu:file.xpr`
    mark % number       the source file of a unit of the system library
}
{$I header.inc}

interface

uses
  SysUtils, TypInfo, xpr.Types, xpr.Tokenizer, xpr.Dictionary, xpr.Intermediate,
  xpr.CompilerContext;

const
  // Raise this when the format, or what the compiler puts in it, changes
  UNIT_FILE_VERSION = 25;
  UNIT_FILE_MAGIC   = 'XPRUNIT';
  EXPORT_FILE_MAGIC = 'XPREXPORT';
  UNIT_FILE_EXT     = '.xpu';

type
  EUnitFile = class(Exception);
  // An exported unit cannot be imported: there is no source instead
  EExportedUnit = class(EUnitFile);

  // What the marks in the file of an exported unit stand for
  TImporter = record
    ctx: TCompilerContext;     // nil: a file without marks
    Alias, Namespace: string;
    Path, Source: string;      // the file, and the name of the unit's source
  end;

  TUnitDependency = record
    Import: TUnitImport;
    IfaceHash: UInt64;
  end;

  // A unit file that has been read and checked, not yet in a context
  TUnitData = class(TObject)
    Importer: TImporter;
    Request: string;       // what it was made for (TUnitCache.RequestKey)
    SourceHash: UInt64;
    Included: TStringArray;
    UnitPaths: TStringArray;     // of its {$unitpath}
    IncludedHash: array of UInt64;
    Imports: array of TUnitDependency;
    IfaceHash: UInt64;
    // Not '': why the unit cannot have a file. There is nothing else in it
    // then, and Included has the sources that this depends on.
    Refusal: string;
    // More than one: the group it is of (with their Path, Key and
    // ResolvedPath), itself too. Stamp is the same in all their files.
    Group: TUnitImportArray;
    Stamp: UInt64;
    Members: array of TUnitData; // likewise, once read
    IfaceImports, Rest: Int32;   // see TCodeUnit; Rest is counted in the file
    Iface, GenericSettings, Code: string;
    function IsMember(const Import: TUnitImport): Boolean;
  end;
  TUnitDataArray = array of TUnitData;

  // Compiles the unit alone, or the group it is of, and returns the file of
  // each in Group
  TBuildUnitEvent = function(ctx: TCompilerContext; const Import: TUnitImport; const Group: TUnitImportArray; const Requests: TStringArray): TStringArray of object;

  TUnitCache = class(TObject)
  private
    FUnits: array of TUnitData;
    FKnown: TStringToIntDict;   // request to index in FUnits, -1: no file
    FRefused: TStringToIntDict; // source file to index in FUnits
    FBuilding: TStringArray;    // source files, the innermost last
    FTouched: TStringArray;     // the units asked for since the innermost began
    FUses: array of record      // what each source file that was looked at uses
      Path: string;
      Units: TUnitImportArray;
    end;
    FUsesOf: TStringToIntDict;  // source file to index in FUses
    FDirectory: string;
    // while a unit is exported
    FExported: array of record  // the files so far, in the order they are needed
      Request, Bytes: string;
    end;
    FSources: array of record   // and their source files
      Path, Mark: string;
    end;
    FSourceOf: TStringToIntDict;
    procedure Note(const Problem: string);
    function RequestKey(ctx: TCompilerContext; const Import: TUnitImport): string;
    function FileNameOf(const Import: TUnitImport; const Request: string): string;
    function IsCurrent(ctx: TCompilerContext; const Import: TUnitImport; Data: TUnitData; const Request: string): Boolean;
    function RefusalSources(): TStringArray;
    function UsesOf(ctx: TCompilerContext; const Path: string): Int32;
    function FindGroup(ctx: TCompilerContext; const Import: TUnitImport): TUnitImportArray;
    function Fetch(const Import: TUnitImport; const Request: string): string;
    procedure Store(const Import: TUnitImport; const Request, Bytes: string);
    procedure NoteSource(const Path, Mark: string);
    procedure NoteSources(ctx: TCompilerContext);
    function OpenExported(ctx: TCompilerContext; const Import: TUnitImport): TUnitData;
    function Open(ctx: TCompilerContext; const Import: TUnitImport; const Request: string): TUnitData;
    function Ensure(ctx: TCompilerContext; const Import: TUnitImport): TUnitData;
    function Fits(ctx: TCompilerContext; Data: TUnitData; out Other: string): Boolean;
  public
    HostKey: string;            // the names and types the host adds
    OnBuild: TBuildUnitEvent;
    Built, Loaded: Int32;       // units compiled for a file, and units of the
                                // program that came from one, since Reset
    Problems: TStringArray;     // why a unit was compiled from source

    constructor Create(const ADirectory: string);
    destructor Destroy; override;
    procedure Reset();
    function PreludeHash(ctx: TCompilerContext; Exported: Boolean = False): UInt64;
    // for TCompilerContext.OnLoadUnit
    function Load(ctx: TCompilerContext; const Import: TUnitImport; const DocPos: TDocPos): Int32;
    // The unit and what it imports, as a part of an exported file. ctx is
    // compiled up to the program. Raises EUnitFile.
    function ExportUnit(ctx: TCompilerContext; const Path: string; UsesUnit: Boolean): string;
    function IsExporting(): Boolean;

    property Directory: string read FDirectory;
  end;

// The file of an exported unit, of the parts that ExportUnit made
procedure SaveExported(const FileName, Source: string; const Parts: TStringArray);

// The files of units of ctx, which was compiled with RecordUnits. More than
// one: a group.
function WriteUnits(ctx: TCompilerContext; const Group: TUnitImportArray; const Requests: TStringArray): TStringArray;

implementation

uses
  Classes, Math, xpr.Utils, xpr.Errors, xpr.Vartypes, xpr.Tree, xpr.ConstObject, xpr.Parser, xpr.PascalParser, xpr.PascalTokenizer, xpr.libffi, xpr.ffi;

type
  TPointerToInt = specialize TDictionary<PtrUInt, Int64>;

  TByteWriter = record
    Data: string;
    Size: SizeInt;
    procedure Clear();
    procedure PutByte(V: Byte);
    procedure Put(V: Int64);        // small numbers take little space
    procedure PutHash(V: UInt64);
    procedure PutBool(V: Boolean);
    procedure PutPart(const S: string);  // bytes, of another writer
    procedure PutStr(const S: string);
    procedure Append(var Other: TByteWriter);
    function Text(): string;
  end;

  TByteReader = record
    Data: string;
    Pos: SizeInt;
    procedure Start(const AData: string);
    function GetByte(): Byte;
    function Get(): Int64;
    function GetCount(): Int32;
    function GetHash(): UInt64;
    function GetBool(): Boolean;
    function GetPart(): string;     // bytes, for another reader
    function GetStr(): string;
  end;

  // What class of type an entry is
  ETypeKind = (tyPlain, tyNumeric, tyBool, tyChar, tyInteger, tyFloat, tyRecord,
               tyStaticArray, tySet, tyPointer, tyArray, tyString, tyMethod,
               tyLambda, tyEnum, tyClass, tyWideBool, tyShortString);

  ETemplateKind = (tkFunction, tkTypeDecl, tkClassDecl);

  TUnitWriter = record
    ctx: TCompilerContext;
    UnitID: Int32;
    Listing: Boolean;            // only list the types (ListPrelude)
    Types: XTypeArray;           // the table
    TypeCount, TypesDone: Int32;
    OwnTypes: TPointerToInt;     // a type to its number
    ForeignTypes: TPointerToInt; // a type to unit shl 32 + number
    UnitRefs: array of Int32;    // the list `units`
    HeapKeys: TPointerToInt;     // an address of the host to index in HeapNames
    HeapNames: array of record Key: string; Nth: Int32; end;
    Iface, Code, Units1, Units2: TByteWriter;
    GenericSettings: TByteWriter;       // of the generics
    IfaceUnits: Int32;

    function UnitRef(AUnitID: Int32): Int32;
    procedure PutUnits(var W: TByteWriter; First: Int32);
    procedure PutType(var W: TByteWriter; T: XType);
    procedure PutAddr(var W: TByteWriter; Addr: Int64);
    procedure PutVar(var W: TByteWriter; const V: TXprVar);
    procedure PutTypeBody(var W: TByteWriter; T: XType);
    procedure PutTypes(var W: TByteWriter);
    procedure FindForeignTypes();
    procedure FindHeapNames();
    procedure PutConstant(var W: TByteWriter; const C: TConstant);
    procedure PutDeclared(var W: TByteWriter);
    procedure PutClasses(var W: TByteWriter);
    function PascalSource(): Int32;
    procedure PutPascal(var W: TByteWriter);
    procedure PutGenericSettings(var W: TByteWriter; const S: TCompilerSettings);
    procedure PutTemplates(var W: TByteWriter);
    procedure PutArg(var W: TByteWriter; const Arg: TInstructionData);
    procedure PutSections(var W: TByteWriter);
    procedure PutCode(var W: TByteWriter);
    procedure Start(ACTX: TCompilerContext; AUnitID: Int32);
    procedure Finish();
    procedure WriteIface();
    procedure WriteCode();
    function Body(): string;
  end;

  TUnitReader = record
    ctx: TCompilerContext;
    UnitID: Int32;
    Types: XTypeArray;
    TypesRead: Int32;
    IsMapped: array of Boolean;  // the type was there already
    UnitRefs: array of Int32;
    Inits: array of Int32;       // by import: the section to run, or -1
    Generics: XNodeArray;        // and types of a Pascal unit, not yet declared
    MappedTypes: TPointerToInt;  // all of IsMapped, of the whole group
    Data: TUnitData;
    Alias: string;
    IfaceTypes: Int32;
    InitUnits: array of Int32;   // by import: the unit of the group to run, or -1
    Waiting: array of Int32;     // of the group: what runs after its interface
    RunsRest: Boolean;           // its own rest runs right after that
    FirstSection, LastSection: Int32;
    Finalizer: XTree_RunSection;
    TypeNames, Classes, Vars, Rest: TByteReader; // places in Iface
    GenericSettings: TByteReader;       // of the generics
    Pascal: string;

    procedure GetUnits(var R: TByteReader);
    function GetType(var R: TByteReader): XType;
    function GetAddr(var R: TByteReader): Int64;
    function GetVar(var R: TByteReader): TXprVar;
    procedure GetTypeBody(var R: TByteReader; T: XType);
    procedure GetTypes(var R: TByteReader);
    function GetConstant(var R: TByteReader): TConstant;
    procedure Split();
    function OwnerOf(N: Int64): Int32;
    procedure NameTypes();
    procedure PatchSections();
    procedure GetDeclaredVars(var R: TByteReader);
    procedure GetClasses(var R: TByteReader);
    procedure ParsePascalSource();
    procedure GetTemplates(var R: TByteReader);
    procedure GetArg(var R: TByteReader; out Arg: TInstructionData);
    procedure GetSections(var R: TByteReader);
    procedure GetCode(var R: TByteReader);
  end;

  // Puts units into a context: one, or a group
  TGroupReader = record
    ctx: TCompilerContext;
    Units: array of TUnitReader;
    InInterface: Int32;          // how many units are in theirs now
    Queue: array of Int32;       // the units whose rest waits until none is

    function IndexOf(UnitID: Int32): Int32;
    procedure Enter(k: Int32);
    procedure Leave(Previous: Int32);
    procedure ImportsOf(k, First, Last: Int32);
    procedure Rest(k: Int32);
    procedure Visit(k: Int32);
    procedure FindMapped(var R: TUnitReader);
    procedure RunWaiting(k: Int32);
  end;

procedure Refuse(const Why: string);
begin
  raise EUnitFile.Create(Why);
end;

procedure Damaged();
begin
  raise EUnitFile.Create('a unit file is damaged');
end;

var
  // The unit that is exported now, and who the file that is read is for
  Exporting: TUnitCache = nil;
  ReadFor: TImporter;

function ExportMark(): string;
begin
  Result := Chr(1) + 'xpu' + Chr(2);
end;

// addresses are multiples of 8 or 16
function HashAddress(constref k: PtrUInt): UInt32;
begin
  Result := UInt32((k shr 4) xor (k shr 20));
end;

// ----------------------------------------------------------------------------
// Bytes

procedure TByteWriter.Clear();
begin
  Data := '';
  Size := 0;
end;

procedure TByteWriter.PutByte(V: Byte);
begin
  if Size >= Length(Data) then SetLength(Data, Size * 2 + 256);
  Inc(Size);
  Data[Size] := Chr(V);
end;

// 7 bits a byte, the sign in the lowest bit
procedure TByteWriter.Put(V: Int64);
var U: UInt64;
begin
  U := UInt64(V) shl 1;
  if V < 0 then U := not U;
  while U >= 128 do
  begin
    PutByte(Byte(U and 127) or 128);
    U := U shr 7;
  end;
  PutByte(Byte(U));
end;

procedure TByteWriter.PutHash(V: UInt64);
var i: Int32;
begin
  for i := 0 to 7 do
    PutByte(Byte((V shr (i * 8)) and 255));
end;

procedure TByteWriter.PutBool(V: Boolean);
begin
  PutByte(Ord(V));
end;

procedure TByteWriter.PutStr(const S: string);
var Known: SizeInt;
begin
  if (Exporting <> nil) and Exporting.FSourceOf.Get(S, Known) then
    PutPart(Exporting.FSources[Known].Mark)
  else
    PutPart(S);
end;

procedure TByteWriter.PutPart(const S: string);
var i, n: SizeInt;
begin
  n := Length(S);
  Put(n);
  if Size + n > Length(Data) then SetLength(Data, (Size + n) * 2 + 256);
  for i := 1 to n do
    Data[Size + i] := S[i];
  Inc(Size, n);
end;

procedure TByteWriter.Append(var Other: TByteWriter);
begin
  PutPart(Other.Text());
end;

function TByteWriter.Text(): string;
begin
  Result := Copy(Data, 1, Size);
end;

procedure TByteReader.Start(const AData: string);
begin
  Data := AData;
  Pos  := 0;
end;

function TByteReader.GetByte(): Byte;
begin
  if Pos >= Length(Data) then Damaged();
  Inc(Pos);
  Result := Ord(Data[Pos]);
end;

function TByteReader.Get(): Int64;
var
  U: UInt64;
  B: Byte;
  Shift: Int32;
begin
  U := 0;
  Shift := 0;
  repeat
    B := GetByte();
    U := U or (UInt64(B and 127) shl Shift);
    Inc(Shift, 7);
  until (B < 128) or (Shift > 63);
  if (U and 1) <> 0 then
    Result := Int64(not (U shr 1))
  else
    Result := Int64(U shr 1);
end;

// the length of a list: nothing takes less than a byte
function TByteReader.GetCount(): Int32;
var n: Int64;
begin
  n := Get();
  if (n < 0) or (n > Length(Data) - Pos) then Damaged();
  Result := Int32(n);
end;

function TByteReader.GetHash(): UInt64;
var i: Int32;
begin
  Result := 0;
  for i := 0 to 7 do
    Result := Result or (UInt64(GetByte()) shl (i * 8));
end;

function TByteReader.GetBool(): Boolean;
begin
  Result := GetByte() <> 0;
end;

function TByteReader.GetPart(): string;
var n: Int32;
begin
  n := GetCount();
  Result := Copy(Data, Pos + 1, n);
  Inc(Pos, n);
end;

function TByteReader.GetStr(): string;
var
  Mark: string;
  i: Int32;
begin
  Result := GetPart();
  if (ReadFor.ctx = nil) or (System.Pos(Chr(1), Result) = 0) then Exit;
  Mark := ExportMark();
  if Result.StartsWith(Mark + '%') then
  begin
    i := StrToIntDef(Copy(Result, Length(Mark) + 2, Length(Result)), 0);
    if (i < 2) or (i > ReadFor.ctx.PreludeUnits) then Damaged();
    Exit(ReadFor.ctx.Units[i].Name);
  end;

  if Exporting <> nil then
  begin
    // the marks stay, but the sources are looked at
    for i := 0 to High(Exporting.FSources) do
      if Exporting.FSources[i].Mark = Result then Exit(Exporting.FSources[i].Path);
    Exit;
  end;

  if Result.StartsWith(Mark + '/') then
  begin
    Delete(Result, 1, Length(Mark) + 1);
    if Result = ReadFor.Source then
      Result := ReadFor.Path
    else
      Result := ReadFor.Path + ':' + Result;
    Exit;
  end;
  Result := StringReplace(Result, Mark + '::', ReadFor.Namespace, [rfReplaceAll]);
  Result := StringReplace(Result, Mark, ReadFor.Alias, [rfReplaceAll]);
end;

procedure PutSettings(var W: TByteWriter; const S: TCompilerSettings);
var Flags: Int32;
begin
  Flags := Ord(S.RangeChecks) or (Ord(S.CanInline) shl 1) or (Ord(S.InlineMarked) shl 2) or
           (Ord(S.Assertions) shl 3) or (Ord(S.NoHints) shl 4) or (Ord(S.NoWarnings) shl 5) or
           (Ord(S.OneBasedStrings) shl 6) or (Ord(S.PascalInts) shl 7) or
           (Ord(S.NoCallbacks) shl 8) or (Ord(S.UnscopedEnums) shl 9) or
           (Ord(S.LapeMode) shl 10);
  W.Put(Flags);
  W.Put(S.JIT);
  W.Put(S.Optimizations);
  W.Put(S.LoopDepth);
  W.Put(S.JITPenalty);
end;

function GetSettings(var R: TByteReader): TCompilerSettings;
var Flags: Int64;
begin
  Result := Default(TCompilerSettings);
  Flags := R.Get();
  Result.RangeChecks     := (Flags and 1) <> 0;
  Result.CanInline       := (Flags and 2) <> 0;
  Result.InlineMarked    := (Flags and 4) <> 0;
  Result.Assertions      := (Flags and 8) <> 0;
  Result.NoHints         := (Flags and 16) <> 0;
  Result.NoWarnings      := (Flags and 32) <> 0;
  Result.OneBasedStrings := (Flags and 64) <> 0;
  Result.PascalInts      := (Flags and 128) <> 0;
  Result.NoCallbacks     := (Flags and 256) <> 0;
  Result.UnscopedEnums   := (Flags and 512) <> 0;
  Result.LapeMode        := (Flags and 1024) <> 0;
  Result.JIT           := Int8(R.Get());
  Result.Optimizations := Int32(R.Get());
  Result.LoopDepth     := Int32(R.Get());
  Result.JITPenalty    := Int32(R.Get());
end;

// ----------------------------------------------------------------------------
// Writing

function KindOf(T: XType): ETypeKind;
begin
  if T is XType_Class            then Result := tyClass
  else if T is XType_Enum        then Result := tyEnum
  else if T is XType_Lambda      then Result := tyLambda
  else if T is XType_Method      then Result := tyMethod
  else if T is XType_String      then Result := tyString
  else if T is XType_Array       then Result := tyArray
  else if T is XType_Pointer     then Result := tyPointer
  else if T is XType_Set         then Result := tySet
  else if T is XType_ShortString then Result := tyShortString
  else if T is XType_StaticArray then Result := tyStaticArray
  else if T is XType_Record      then Result := tyRecord
  else if T is XType_Float       then Result := tyFloat
  else if T is XType_Char        then Result := tyChar
  else if T is XType_Bool        then Result := tyBool
  else if T is XType_WideBool    then Result := tyWideBool
  else if T is XType_Integer     then Result := tyInteger
  else if T is XType_Numeric     then Result := tyNumeric
  else                                Result := tyPlain;
end;

function TUnitWriter.UnitRef(AUnitID: Int32): Int32;
var i: Int32;
begin
  for i := 0 to High(UnitRefs) do
    if UnitRefs[i] = AUnitID then Exit(i);
  Result := Length(UnitRefs);
  SetLength(UnitRefs, Result + 1);
  UnitRefs[Result] := AUnitID;
end;

// The list `units` from First on: this unit, one of the system library (or the
// host's, 1), or an imported one by the key of its import
// and its file
procedure TUnitWriter.PutUnits(var W: TByteWriter; First: Int32);
var i, U: Int32;
begin
  W.Put(Length(UnitRefs) - First);
  for i := First to High(UnitRefs) do
  begin
    U := UnitRefs[i];
    if U = UnitID then
      W.PutByte(0)
    else if U <= ctx.PreludeUnits then
    begin
      W.PutByte(1);
      W.Put(U);
    end else
    begin
      if ctx.Units[U].Key = '' then Refuse('it refers to a unit without a name');
      W.PutByte(2);
      W.PutStr(ctx.Units[U].Key);
      W.PutStr(ctx.Units[U].Name);
    end;
  end;
end;

procedure TUnitWriter.PutType(var W: TByteWriter; T: XType);
var n: Int64;
begin
  if T = nil then
  begin
    W.Put(0);
    Exit;
  end;

  if ForeignTypes.Get(PtrUInt(T), n) then
  begin
    W.Put(-1 - UnitRef(Int32(n shr 32)));
    W.Put(n and $FFFFFFFF);
    Exit;
  end;

  if not OwnTypes.Get(PtrUInt(T), n) then
  begin
    n := TypeCount;
    if TypeCount = Length(Types) then SetLength(Types, TypeCount * 2 + 64);
    Types[TypeCount] := T;
    Inc(TypeCount);
    OwnTypes[PtrUInt(T)] := n;
  end;
  W.Put(1 + n);
end;

// A place in a function's frame, or of a unit
procedure TUnitWriter.PutAddr(var W: TByteWriter; Addr: Int64);
begin
  if UnitOfAddr(Addr) = 0 then
    W.Put(0)
  else
    W.Put(1 + UnitRef(UnitOfAddr(Addr)));
  W.Put(OffsetOfAddr(Addr));
end;

procedure TUnitWriter.PutVar(var W: TByteWriter; const V: TXprVar);
begin
  PutType(W, V.VarType);
  W.PutByte(Ord(V.MemPos));
  if V.MemPos in [mpLocal, mpGlobal, mpConst] then
    PutAddr(W, V.Addr)
  else if (V.MemPos = mpHeap) and not Listing then
    Refuse('a declared name is a place in memory of the host')
  else
    W.Put(V.Addr);
  W.PutByte(Ord(V.Reference) or (Ord(V.IsGlobal) shl 1) or (Ord(V.NonWriteable) shl 2) or
            (Ord(V.IsBorrowedRef) shl 3) or (Ord(V.IsTemporary) shl 4) or (Ord(V.KnownValue) shl 5));
  if V.KnownValue then W.Put(V.ConstValue);
  W.Put(V.NestingLevel);
end;

procedure TUnitWriter.PutTypeBody(var W: TByteWriter; T: XType);
var
  i, k, m: Int32;
  Rec: XType_Record;
  M_: XType_Method;
  C: XType_Class;
  Entries: TVMList;
begin
  W.PutStr(T.DeclAs);
  PutType(W, T.StrictOf);
  PutType(W, T.SubOf);
  if T.SubOf <> nil then
  begin
    W.Put(T.RangeLo);
    W.Put(T.RangeHi);
  end;
  case KindOf(T) of
    tyRecord, tyLambda, tySet:
      begin
        Rec := XType_Record(T);
        W.PutBool(Rec.Aligned);
        W.PutStr(Rec.UnitDoc);
        W.Put(Rec.FieldNames.Size);
        for i := 0 to Rec.FieldNames.High do
        begin
          W.PutStr(Rec.FieldNames.Data[i]);
          PutType(W, Rec.FieldTypes.Data[i]);
        end;
        W.Put(Length(Rec.FieldVisibility));
        for i := 0 to High(Rec.FieldVisibility) do
          W.PutByte(Ord(Rec.FieldVisibility[i]));
        W.Put(Length(Rec.FieldArm));
        for i := 0 to High(Rec.FieldArm) do
          W.Put(Rec.FieldArm[i]);
        if T is XType_Set then
        begin
          PutType(W, XType_Set(T).ElemType);
          W.Put(XType_Set(T).Lo);
          W.Put(XType_Set(T).Hi);
        end;
      end;

    tyStaticArray, tyShortString:
      begin
        PutType(W, XType_StaticArray(T).ItemType);
        W.Put(XType_StaticArray(T).Lo);
        W.Put(XType_StaticArray(T).Count);
        W.PutStr(XType_StaticArray(T).IndexTypeName);
      end;

    tyPointer, tyString:
      PutType(W, XType_Pointer(T).ItemType);

    tyArray:
      begin
        PutType(W, XType_Array(T).ItemType);
      end;

    tyMethod:
      begin
        M_ := XType_Method(T);
        PutType(W, M_.ItemType);
        W.Put(Length(M_.Params));
        for i := 0 to High(M_.Params) do
          PutType(W, M_.Params[i]);
        W.Put(Length(M_.Passing));
        for i := 0 to High(M_.Passing) do
          W.PutByte(Ord(M_.Passing[i]));
        W.Put(Length(M_.ParamNames));
        for i := 0 to High(M_.ParamNames) do
          W.PutStr(M_.ParamNames[i]);
        W.Put(Length(M_.ParamDefaults));
        for i := 0 to High(M_.ParamDefaults) do
        begin
          W.PutBool(M_.ParamDefaults[i].VarType <> nil);
          if M_.ParamDefaults[i].VarType <> nil then
            PutVar(W, M_.ParamDefaults[i]);
        end;
        PutType(W, M_.ReturnType);
        W.Put(Length(M_.TypeArgs));
        for i := 0 to High(M_.TypeArgs) do
          PutType(W, M_.TypeArgs[i]);
        W.PutByte(Ord(M_.TypeMethod) or (Ord(M_.ClassMethod) shl 1) or (Ord(M_.IsNested) shl 2) or
                  (Ord(M_.IsAutocast) shl 3) or (Ord(M_.IsCtor) shl 4) or (Ord(M_.IsForward) shl 5) or (Ord(M_.ExactArgs) shl 6));
        W.Put(M_.NestingLevel);
        W.Put(M_.RealParamcount);
        W.PutStr(M_.CallingConvention);
        W.PutByte(Ord(M_.AccessStyle));
        W.PutStr(M_.ReadsField);
        W.PutByte(Ord(M_.Visibility));
        W.PutStr(M_.UnitDoc);
      end;

    tyEnum:
      begin
        W.PutStr(XType_Enum(T).Scope);
        W.PutStr(XType_Enum(T).Invalid);
        W.Put(Length(XType_Enum(T).MemberNames));
        for i := 0 to High(XType_Enum(T).MemberNames) do
        begin
          W.PutStr(XType_Enum(T).MemberNames[i]);
          W.Put(XType_Enum(T).MemberValues[i]);
        end;
      end;

    tyClass:
      begin
        C := XType_Class(T);
        if C.IsForwardShell and not Listing then
          Refuse('class ' + C.Name + ' has no body');
        PutType(W, C.Parent);
        W.Put(Length(C.NestedNames));
        for i := 0 to High(C.NestedNames) do
        begin
          W.PutStr(C.NestedNames[i]);
          PutType(W, C.NestedTypes[i]);
        end;
        PutType(W, C.ItemType);
        W.PutStr(C.UID);
        W.PutBool(C.IsPascal);
        W.Put(C.FinalFieldCount);
        W.PutBool(C.FinalParent <> nil);
        W.Put(C.FieldNames.Size);
        for i := 0 to C.FieldNames.High do
        begin
          W.PutStr(C.FieldNames.Data[i]);
          PutType(W, C.FieldTypes.Data[i]);
          W.PutByte(Ord(C.FieldInfo.Data[i].IsWritable) or (Ord(C.FieldInfo.Data[i].IsPrivate) shl 1));
          W.PutByte(Ord(C.FieldInfo.Data[i].Visibility));
          W.PutStr(C.FieldInfo.Data[i].UnitDoc);
        end;
        // the methods that can be overridden
        k := 0;
        for i := 0 to C.VMT.RealSize - 1 do
          Inc(k, Length(C.VMT.Items[i]));
        W.Put(k);
        for i := 0 to C.VMT.RealSize - 1 do
          for k := 0 to High(C.VMT.Items[i]) do
          begin
            Entries := C.VMT.Items[i][k].val;
            W.PutStr(C.VMT.Items[i][k].key);
            W.Put(Entries.Size);
            for m := 0 to Entries.High do
            begin
              W.Put(Entries.Data[m].Index);
              PutType(W, Entries.Data[m].MethodDef);
            end;
          end;
      end;
  else
    // only its base type
  end;
end;

// The types that were referred to since the last time, and those they refer to
procedure TUnitWriter.PutTypes(var W: TByteWriter);
var
  Bodies: TByteWriter;
  First, i: Int32;
begin
  First := TypesDone;
  Bodies.Clear();
  while TypesDone < TypeCount do
  begin
    if (Types[TypesDone].BaseType = xtUnknown) and not Listing then
      Refuse('type ' + Types[TypesDone].Name + ' is not known');
    PutTypeBody(Bodies, Types[TypesDone]);
    Inc(TypesDone);
  end;

  W.Put(TypeCount - First);
  for i := First to TypeCount - 1 do
  begin
    W.PutByte(Ord(KindOf(Types[i])));
    W.PutByte(Ord(Types[i].BaseType));
    W.PutStr(Types[i].Name);
  end;
  W.Append(Bodies);
end;

// Gives the types that are there before every program their numbers
procedure ListPrelude(ctx: TCompilerContext);
var
  W: TUnitWriter;
  Out_: TByteWriter;
  i: Int32;
  Typ: XType;
begin
  if (Length(ctx.UnitTypes) > 0) and (ctx.UnitTypes[0] <> nil) then Exit;
  W := Default(TUnitWriter);
  W.ctx := ctx;
  W.Listing := True;
  W.OwnTypes     := TPointerToInt.Create(@HashAddress, 1024);
  W.ForeignTypes := TPointerToInt.Create(@HashAddress);
  try
    Out_.Clear();
    for i := 0 to ctx.PreludeDeclared - 1 do
    begin
      Typ := ctx.Declared[i].Typ;
      if ctx.Declared[i].Index >= 0 then
        Typ := ctx.Variables.Data[ctx.Declared[i].Index].VarType;
      W.PutType(Out_, Typ);
    end;
    for i := 0 to ctx.FirstOwnVar - 1 do
      if ctx.Variables.Data[i].MemPos = mpHeap then
        W.PutType(Out_, ctx.Variables.Data[i].VarType);
    W.PutTypes(Out_);
    SetLength(W.Types, W.TypeCount);
    if Length(ctx.UnitTypes) = 0 then SetLength(ctx.UnitTypes, 1);
    ctx.UnitTypes[0] := W.Types;
  finally
    W.OwnTypes.Free();
    W.ForeignTypes.Free();
  end;
end;

procedure TUnitWriter.FindForeignTypes();
var u, i: Int32;
begin
  for u := High(ctx.UnitTypes) downto 0 do
    if u <> UnitID then
      for i := High(ctx.UnitTypes[u]) downto 0 do
        if ctx.UnitTypes[u][i] <> nil then
          // the prelude counts as unit 1, the host's
          ForeignTypes[PtrUInt(ctx.UnitTypes[u][i])] := (Int64(Max(u, 1)) shl 32) or i;
end;

procedure TUnitWriter.FindHeapNames();
var
  i, k, j, n, Index: Int32;
  Addr: PtrUInt;
  Known: Int64;
  Map: TVarDeclDictionary;
begin
  Map := ctx.VarDecl[0];
  for i := 0 to Map.RealSize - 1 do
    for k := 0 to High(Map.Items[i]) do
    begin
      n := 0;
      for j := 0 to Map.Items[i][k].val.High do
      begin
        Index := DecodeVarIndex(Map.Items[i][k].val.Data[j]).Index;
        if ctx.Variables.Data[Index].MemPos <> mpHeap then Continue;
        Addr := PtrUInt(ctx.Variables.Data[Index].Addr);
        if not HeapKeys.Get(Addr, Known) then
        begin
          Known := Length(HeapNames);
          SetLength(HeapNames, Known + 1);
          HeapNames[Known].Key := Map.Items[i][k].key;
          HeapNames[Known].Nth := n;
          HeapKeys[Addr] := Known;
        end
        // of several names always the same one
        else if Map.Items[i][k].key < HeapNames[Known].Key then
        begin
          HeapNames[Known].Key := Map.Items[i][k].key;
          HeapNames[Known].Nth := n;
        end;
        Inc(n);
      end;
    end;
end;

procedure TUnitWriter.PutConstant(var W: TByteWriter; const C: TConstant);
var n, Value: Int64;
begin
  W.PutByte(Ord(C.Typ));
  if C.Typ in XprPointerTypes then
  begin
    n := -1;
    if C.val_p <> nil then
    begin
      n := StaticRangeCount(C.val_p);
      if (n < 0) and ConstObjectAddress(C.val_p, Value) then
      begin
        W.Put(-2);
        W.Put(Value);
        Exit;
      end;
      if n < 0 then Refuse('a constant is an address');
    end;
    W.Put(n);
  end else
    W.Put(C.val_i64);
end;

// Names the compiler made for one compile: the number of a type in them is its
// address. What was compiled with them needs them no more.
function IsPassingName(const Key: string): Boolean;
begin
  Result := (Pos('__rangeitem_', Key) > 0) or (Pos('__setelem_', Key) > 0);
end;

// A type declared in a Pascal generic, of the generic's own parameters
// (type TItems = array of T)
function IsOpen(T: XType; Depth: Int32 = 0): Boolean;
var i: Int32;
begin
  Result := False;
  if (T = nil) or (Depth > 8) then Exit;
  case KindOf(T) of
    tyRecord:
      for i := 0 to XType_Record(T).FieldTypes.High do
        if IsOpen(XType_Record(T).FieldTypes.Data[i], Depth + 1) then Exit(True);
    tyPointer:     Result := IsOpen(XType_Pointer(T).ItemType, Depth + 1);
    tyArray:       Result := IsOpen(XType_Array(T).ItemType, Depth + 1);
    tyStaticArray, tyShortString: Result := IsOpen(XType_StaticArray(T).ItemType, Depth + 1);
    tyMethod:
      begin
        Result := IsOpen(XType_Method(T).ReturnType, Depth + 1);
        for i := 0 to High(XType_Method(T).Params) do
          if IsOpen(XType_Method(T).Params[i], Depth + 1) then Exit(True);
      end;
  else
    Result := T.BaseType = xtUnknown;
  end;
end;

procedure TUnitWriter.PutDeclared(var W: TByteWriter);
var
  i, k, n: Int32;
  D: ^TDeclared;
  V: TXprVar;
  C: TConstant;
  List: XIntList;
  Out_: TByteWriter;
  Standing: Boolean;
begin
  // types; a later one of the same name replaces the earlier
  Out_.Clear();
  n := 0;
  for i := ctx.PreludeDeclared to ctx.DeclaredCount - 1 do
  begin
    D := @ctx.Declared[i];
    if (D^.UnitID <> UnitID) or (D^.Index >= 0) or IsPassingName(D^.Key) then Continue;
    if D^.Generated then k := D^.Owner else k := UnitID;
    if ctx.TypeOfUnit(D^.Key, k) <> D^.Typ then Continue;
    // left out: declared again with the generics (GetTemplates)
    if (PascalSource() >= 0) and IsOpen(D^.Typ) then Continue;
    Inc(n);
    Out_.PutStr(D^.Key);
    Out_.PutStr(ctx.Spelled(D^.Key));
    // 0, or whose a generated one is: 1 all units', 2 + a number in UnitRefs
    if not D^.Generated then
      Out_.Put(0)
    else if D^.Owner = 0 then
      Out_.Put(1)
    else
      Out_.Put(2 + UnitRef(D^.Owner));
    PutType(Out_, D^.Typ);
  end;
  W.Put(n);
  W.Append(Out_);

  // variables, constants and routines
  Out_.Clear();
  n := 0;
  for i := ctx.PreludeDeclared to ctx.DeclaredCount - 1 do
  begin
    D := @ctx.Declared[i];
    if (D^.UnitID <> UnitID) or (D^.Index < 0) then Continue;
    if (D^.Index <= High(ctx.NestedVars)) and (ctx.NestedVars[D^.Index] <> 0) then Continue;
    // gone: a header that got its body, a name of a block
    Standing := False;
    if ctx.VarDecl[0].Get(D^.Key, List) then
      for k := 0 to List.High do
        if List.Data[k] = EncodeVarIndex(0, D^.Index) then Standing := True;
    if not Standing then Continue;

    Inc(n);
    V := ctx.Variables.Data[D^.Index];
    Out_.PutStr(D^.Key);
    Out_.PutStr(ctx.Spelled(D^.Key));
    Out_.PutByte(Ord(D^.Generated) or (Ord(ctx.IsSystemVar(D^.Index)) shl 1));
    if ctx.VarUnit(D^.Index) = 0 then Out_.Put(1) else Out_.Put(2 + UnitRef(ctx.VarUnit(D^.Index)));
    PutVar(Out_, V);
    // the value of a constant is part of the interface
    if V.MemPos = mpConst then
    begin
      if V.VarType.BaseType in XprStringTypes then
        Out_.PutStr(ctx.Units[UnitOfAddr(V.Addr)].StringTable[OffsetOfAddr(V.Addr)])
      else if ctx.GetConst(V.Addr, C) then
        PutConstant(Out_, C);
    end;
  end;
  W.Put(n);
  W.Append(Out_);
end;

// The unit's classes, a parent before its children
procedure TUnitWriter.PutClasses(var W: TByteWriter);
var
  i, n: Int32;
  Known: Int64;
  Out_: TByteWriter;
begin
  Out_.Clear();
  n := 0;
  for i := 0 to ctx.Intermediate.ClassVMTs.High do
    if not ForeignTypes.Get(PtrUInt(ctx.Intermediate.ClassVMTs.Data[i].DeclType), Known) then
    begin
      Inc(n);
      PutType(Out_, XType(ctx.Intermediate.ClassVMTs.Data[i].DeclType));
      Out_.PutStr(ctx.Intermediate.ClassVMTs.Data[i].Name);
    end;
  W.Put(n);
  W.Append(Out_);
end;

// The tokens, in runs of the same source file
procedure PutTokens(var W: TByteWriter; const Tokens: TTokenArray);
var i, First, Last, Line: Int32;
begin
  First := 0;
  while First < Length(Tokens) do
  begin
    Last := First;
    while (Last < High(Tokens)) and (Tokens[Last + 1].DocPos.Document = Tokens[First].DocPos.Document) do
      Inc(Last);
    W.Put(Last - First + 1);
    W.PutStr(Tokens[First].DocPos.Document);
    Line := 0;
    for i := First to Last do
    begin
      W.PutByte(Ord(Tokens[i].Token));
      W.Put(Tokens[i].DocPos.Line - Line);
      W.Put(Tokens[i].DocPos.Column);
      W.PutStr(Tokens[i].Value);
      Line := Tokens[i].DocPos.Line;
    end;
    First := Last + 1;
  end;
  W.Put(0);
end;

function GetTokens(var R: TByteReader): TTokenizer;
var
  i, n, First, Line: Int32;
  Document: string;
begin
  Result := Default(TTokenizer);
  Document := '';
  Line := 0;
  repeat
    First := Length(Result.Tokens);
    n := R.GetCount();
    if n = 0 then Break;
    Document := R.GetStr();
    Line := 0;
    SetLength(Result.Tokens, First + n);
    for i := First to High(Result.Tokens) do
    begin
      Result.Tokens[i].Token := ETokenKind(R.GetByte());
      Inc(Line, R.Get());
      Result.Tokens[i].DocPos.Document := Document;
      Result.Tokens[i].DocPos.Line     := Line;
      Result.Tokens[i].DocPos.Column   := Int32(R.Get());
      Result.Tokens[i].Value           := R.GetStr();
    end;
  until False;

  // the end, also for a look ahead
  SetLength(Result.Tokens, First + 3);
  for i := First to High(Result.Tokens) do
  begin
    Result.Tokens[i].Token := tkUNKNOWN;
    Result.Tokens[i].DocPos.Document := Document;
    Result.Tokens[i].DocPos.Line     := Line + 1;
  end;
  Result.FArrHigh := Length(Result.Tokens);
end;

// The settings of a generic are its importer's that made the unit. Those that
// change what it does are part of the interface. The others are not, so a unit
// fits to one that was made with another {$jit} or {$inline}.
procedure TUnitWriter.PutGenericSettings(var W: TByteWriter; const S: TCompilerSettings);
begin
  W.PutByte(Ord(S.RangeChecks) or (Ord(S.Assertions) shl 1) or (Ord(S.OneBasedStrings) shl 2) or
            (Ord(S.PascalInts) shl 3) or (Ord(S.NoCallbacks) shl 4) or (Ord(S.LapeMode) shl 5));
  PutSettings(GenericSettings, S);
end;

// Where the unit's source is in ctx.PascalSources, or -1
function TUnitWriter.PascalSource(): Int32;
begin
  Result := High(ctx.PascalSources);
  while (Result >= 0) and (ctx.PascalSources[Result].UnitID <> UnitID) do Dec(Result);
end;

procedure TUnitWriter.PutPascal(var W: TByteWriter);
var
  i: Int32;
  Out_: TByteWriter;
begin
  Out_.Clear(); // empty: it declares none
  i := PascalSource();
  if i >= 0 then
  begin
    PutGenericSettings(Out_, ctx.PascalSources[i].Settings);
    PutTokens(Out_, ctx.PascalSources[i].Tokens);
  end;
  W.Append(Out_);
end;

procedure TUnitWriter.PutTemplates(var W: TByteWriter);
var
  i, n: Int32;
  Out_: TByteWriter;
  Node: XTree_Node;
begin
  Out_.Clear();
  n := 0;
  for i := 0 to High(ctx.Templates) do
  begin
    if ctx.Templates[i].UnitID <> UnitID then Continue;
    Node := ctx.Templates[i].Node;
    if ctx.Templates[i].Tokens = nil then
    begin
      if PascalSource() < 0 then Refuse('the source of a generic was not kept');
      Continue;
    end;
    Inc(n);
    if Node is XTree_GenericFunction then
    begin
      Out_.PutByte(Ord(tkFunction));
      Out_.PutStr(XTree_GenericFunction(Node).GenericFunction.Name);
    end
    else if Node is XTree_ClassDecl then
    begin
      Out_.PutByte(Ord(tkClassDecl));
      Out_.PutStr(XTree_ClassDecl(Node).ClassDeclName);
    end else
    begin
      Out_.PutByte(Ord(tkTypeDecl));
      Out_.PutStr((Node as XTree_TypeDecl).Name);
    end;
    PutGenericSettings(Out_, Node.FSettings);
    PutTokens(Out_, ctx.Templates[i].Tokens);
  end;
  W.Put(n);
  W.Append(Out_);
end;

const
  ARG_REFERENCE = 8;
  ARG_TEMPORARY = 16;
  ARG_NESTED    = 32;
  ARG_OF_UNIT   = 64;

// Which argument of an instruction is a class ID
function ClassArg(Code: EIntermediate): Int32;
begin
  case Code of
    icNEW, icCLASSREF: Result := 1;
    icDYNCAST, icIS:  Result := 2;
  else
    Result := -1;
  end;
end;

// How many arguments to keep: some are set past nArgs (NEWFRAME: the frame)
function UsedArgs(const P: TInstruction): Int32;
var k: Int32;
begin
  Result := Min(P.nArgs, Length(P.Args));
  for k := Result to High(P.Args) do
    if (P.Args[k].Arg <> 0) or (P.Args[k].Pos <> EMemPos(0)) then
      Result := k + 1;
end;

procedure TUnitWriter.PutArg(var W: TByteWriter; const Arg: TInstructionData);
var
  Flags: Int32;
  n: Int64;
begin
  Flags := Ord(Arg.Pos);
  if Arg.Reference         then Flags := Flags or ARG_REFERENCE;
  if Arg.IsTemporary       then Flags := Flags or ARG_TEMPORARY;
  if Arg.NestingLevel <> 0 then Flags := Flags or ARG_NESTED;
  if (Arg.Pos in [mpLocal, mpGlobal]) and (UnitOfAddr(Arg.Arg) <> 0) then
    Flags := Flags or ARG_OF_UNIT;
  W.PutByte(Flags);
  W.PutByte(Ord(Arg.BaseType));
  if Arg.NestingLevel <> 0 then W.Put(Arg.NestingLevel);

  case Arg.Pos of
    mpLocal, mpGlobal:
      if (Flags and ARG_OF_UNIT) <> 0 then
        PutAddr(W, Arg.Arg)
      else
        W.Put(Arg.Arg);
    mpConst:
      begin
        if UnitOfAddr(Arg.Arg) <> UnitID then Refuse('a constant is of another unit');
        W.Put(OffsetOfAddr(Arg.Arg));
      end;
    mpHeap:
      begin
        if not HeapKeys.Get(PtrUInt(Arg.Arg), n) then Refuse('an address of the host has no name');
        W.PutStr(HeapNames[n].Key);
        W.Put(HeapNames[n].Nth);
      end;
  else
    begin
      // (nothing else is that large)
      if (Arg.Arg <> 0) and ((Arg.BaseType in XprPointerTypes) or (Abs(Arg.Arg) > High(UInt32))) then
        Refuse('an instruction holds an address');
      W.Put(Arg.Arg);
    end;
  end;
end;

procedure TUnitWriter.PutSections(var W: TByteWriter);
var
  s, i, k, n, Line, Doc, Setting, Target, Used: Int32;
  Numbers: array of Int32;      // the unit's sections, from 0; -1 for others
  Settings: array of TCompilerSettings;
  Docs: TStringArray;
  P: ^TInstruction;
  Pos: ^TDocPos;
  Out_: TByteWriter;
  Owner: Int64;

  procedure PutClass(ClassID: Int64);
  begin
    if (ClassID < 0) or (ClassID > ctx.Intermediate.ClassVMTs.High) then Refuse('an unknown class');
    PutType(Out_, XType(ctx.Intermediate.ClassVMTs.Data[ClassID].DeclType));
  end;

  function SettingNumber(const V: TCompilerSettings): Int32;
  var j: Int32;
  begin
    for j := High(Settings) downto 0 do
      if CompareMem(@Settings[j], @V, SizeOf(V)) then Exit(j);
    Result := Length(Settings);
    SetLength(Settings, Result + 1);
    Settings[Result] := V;
  end;

  function DocNumber(const V: string): Int32;
  var j: Int32;
  begin
    for j := High(Docs) downto 0 do
      if Docs[j] = V then Exit(j);
    Result := Length(Docs);
    SetLength(Docs, Result + 1);
    Docs[Result] := V;
  end;

  // the native import P was made for: library, name and type
  procedure PutNative(Import: Pointer);
  var j: Int32;
  begin
    for j := 0 to High(ctx.NativeCalls) do
      if ctx.NativeCalls[j].Import = Import then
      begin
        Out_.PutStr(ctx.NativeCalls[j].Lib);
        Out_.PutStr(ctx.NativeCalls[j].Sym);
        PutType(Out_, ctx.NativeCalls[j].Typ);
        Out_.PutByte(Ord(PXprNativeImport(Import)^.Waits));
        Exit;
      end;
    Refuse('an unknown C function');
  end;

  // what C passes to an Express function it calls
  procedure PutCallback(Info: PXprCallbackTypeInfo);
  var j: Int32;
  begin
    Out_.Put(Info^.ArgCount);
    for j := 0 to Info^.ArgCount - 1 do
    begin
      Out_.PutByte(Ord(Info^.ArgTypes[j]));
      Out_.PutBool(Info^.ArgIsRef[j]);
    end;
    Out_.PutBool(Info^.HasReturn);
    Out_.PutByte(Ord(Info^.RetType));
    Out_.PutByte(Ord(Info^.ABI));
    Out_.PutBool(Info^.Shared);
  end;

  // -1 - the import that brought the section
  function ImportOf(Section: Int32): Int32;
  var j: Int32;
  begin
    for j := 0 to High(ctx.Units[UnitID].Imports) do
      if ctx.Units[UnitID].Imports[j].InitSection = Section then Exit(-1 - j);
    Refuse('it runs code of another unit');
  end;

begin
  SetLength(Numbers, Length(ctx.Sections));
  n := 0;
  for s := 0 to High(ctx.Sections) do
  begin
    Numbers[s] := -1;
    if ctx.Sections[s].UnitID <> UnitID then Continue;
    Numbers[s] := n;
    Inc(n);
  end;

  Settings := nil;
  Docs     := nil;
  Out_.Clear();
  for s := 0 to High(ctx.Sections) do
  begin
    if Numbers[s] < 0 then Continue;
    Out_.PutByte(Ord(ctx.Sections[s].Kind));
    Out_.Put(ctx.Sections[s].Code.Size);
    if ctx.Sections[s].Kind = skFunction then
    begin
      PutAddr(Out_, ctx.Sections[s].DataLocation);
      Out_.PutBool(ctx.Sections[s].ClassID >= 0);
      if ctx.Sections[s].ClassID >= 0 then
      begin
        // (an override declared outside the class: its table is not ours)
        if ForeignTypes.Get(PtrUInt(ctx.Intermediate.ClassVMTs.Data[ctx.Sections[s].ClassID].DeclType), Owner) and
           not ctx.Units[Owner shr 32].Linked then
          Refuse('it adds a virtual method to a class of another unit');
        PutClass(ctx.Sections[s].ClassID);
        Out_.Put(ctx.Sections[s].VMTIndex);
      end;
    end;

    Line    := 0;
    Doc     := -1;
    Setting := -1;
    for i := 0 to ctx.Sections[s].Code.High do
    begin
      P := @ctx.Sections[s].Code.Data[i];
      Out_.Put(Ord(P^.Code));
      Out_.PutByte(P^.nArgs);

      // where it is, and its settings: 0 when both are as before
      Pos := @ctx.Sections[s].DocPos.Data[i];
      k := DocNumber(Pos^.Document);
      n := SettingNumber(ctx.Sections[s].Settings.Data[i]);
      Used := UsedArgs(P^);
      Out_.PutByte(Ord(k <> Doc) or (Ord(n <> Setting) shl 1) or (Used shl 2));
      if k <> Doc     then Out_.Put(k);
      if n <> Setting then Out_.Put(n);
      Doc     := k;
      Setting := n;
      Out_.Put(Pos^.Line - Line);
      Out_.Put(Pos^.Column);
      Line := Pos^.Line;

      for k := 0 to Used - 1 do
        if k = ClassArg(P^.Code) then
          PutClass(P^.Args[k].Arg)
        else if (P^.Code = icSECTION) and (k = 0) then
        begin
          Target := P^.Args[0].Arg;
          if Target < 0 then // of a group
            Out_.Put(Target)
          else if Numbers[Target] >= 0 then
            Out_.Put(Numbers[Target])
          else
            Out_.Put(ImportOf(Target));
        end
        else if (P^.Code in [icFFICALL, icFFICALL_DYN]) and (k = 0) then
          PutNative(Pointer(PtrUInt(P^.Args[0].Arg)))
        else if (P^.Code = icCREATE_CALLBACK) and (k = 1) then
          PutCallback(Pointer(PtrUInt(P^.Args[1].Arg)))
        else
          PutArg(Out_, P^.Args[k]);
    end;
  end;

  // the types that only the code refers to
  PutTypes(W);

  W.Put(Length(Settings));
  for i := 0 to High(Settings) do
    PutSettings(W, Settings[i]);
  W.Put(Length(Docs));
  for i := 0 to High(Docs) do
    W.PutStr(Docs[i]);
  n := 0;
  for s := 0 to High(ctx.Sections) do
    if Numbers[s] >= 0 then Inc(n);
  W.Put(n);
  W.Append(Out_);
  // the rest of a unit of a group
  n := ctx.Units[UnitID].RestSection;
  if n >= 0 then n := Numbers[n];
  W.Put(n);
end;

// Text for people, which can name a source file: an exported unit keeps just
// the file's name
function WithoutFolders(const Text: string): string;
var i: Int32;
begin
  Result := Text;
  if Exporting = nil then Exit;
  for i := 0 to High(Exporting.FSources) do
    Result := StringReplace(Result, Exporting.FSources[i].Path, ExtractFileName(Exporting.FSources[i].Path), [rfReplaceAll]);
end;

procedure TUnitWriter.PutCode(var W: TByteWriter);
var
  i, k: Int32;
  U: ^TCodeUnit;

  function OfUnit(const Document: string): Boolean;
  var j: Int32;
  begin
    Result := Document = U^.Name;
    for j := 0 to High(U^.Included) do
      if U^.Included[j] = Document then Result := True;
  end;

begin
  U := @ctx.Units[UnitID];
  W.PutStr(U^.Ident);
  W.Put(OffsetOfAddr(U^.FrameTop));
  W.Put(U^.Constants.Size);
  for i := 0 to U^.Constants.High do
    PutConstant(W, U^.Constants.Data[i]);
  W.Put(Length(U^.StringTable));
  for i := 0 to High(U^.StringTable) do
    W.PutStr(U^.StringTable[i]);
  W.Put(Length(U^.FrameVars));
  for i := 0 to High(U^.FrameVars) do
  begin
    W.Put(Length(U^.FrameVars[i]));
    for k := 0 to High(U^.FrameVars[i]) do
    begin
      W.Put(U^.FrameVars[i][k].Addr);
      W.Put(U^.FrameVars[i][k].Size);
      W.PutByte(Ord(U^.FrameVars[i][k].Kind));
    end;
  end;
  PutSettings(W, U^.EndSettings);

  // its hints and warnings, said again when it is loaded
  k := 0;
  for i := 0 to High(ctx.Diagnostics) do
    if OfUnit(ctx.Diagnostics[i].DocPos.Document) then Inc(k);
  W.Put(k);
  for i := 0 to High(ctx.Diagnostics) do
    if OfUnit(ctx.Diagnostics[i].DocPos.Document) then
    begin
      W.PutByte(Ord(ctx.Diagnostics[i].Kind));
      W.PutStr(WithoutFolders(ctx.Diagnostics[i].Msg));
      W.PutStr(ctx.Diagnostics[i].DocPos.Document);
      W.Put(ctx.Diagnostics[i].DocPos.Line);
      W.Put(ctx.Diagnostics[i].DocPos.Column);
    end;

  PutSections(W);
end;

procedure PutImport(var W: TByteWriter; const Import: TUnitImport);
begin
  W.PutStr(Import.Path);
  W.PutStr(Import.Alias);
  W.PutBool(Import.UsesUnit);
  W.PutBool(Import.ByUses);
  W.PutBool(Import.ForItself);
  W.PutBool(Import.IsSystem);
  W.PutStr(Import.NS);
  PutSettings(W, Import.Settings);
  W.PutStr(Import.Key);
  W.PutStr(Import.ResolvedPath);
  W.PutStr(Import.Implicit);
end;

function GetImport(var R: TByteReader): TUnitImport;
begin
  Result := Default(TUnitImport);
  Result.Path         := R.GetStr();
  Result.Alias        := R.GetStr();
  Result.UsesUnit     := R.GetBool();
  Result.ByUses       := R.GetBool();
  Result.ForItself    := R.GetBool();
  Result.IsSystem     := R.GetBool();
  Result.NS           := R.GetStr();
  Result.Settings     := GetSettings(R);
  Result.Key          := R.GetStr();
  Result.ResolvedPath := R.GetStr();
  Result.Implicit     := R.GetStr();
  Result.InitSection  := -1;
end;

function WholeFile(var Head: TByteWriter): string;
var W: TByteWriter;
begin
  W.Clear();
  W.PutStr(UNIT_FILE_MAGIC);
  W.Put(UNIT_FILE_VERSION);
  W.PutHash(HashText(Head.Text()));
  W.Append(Head);
  Result := W.Text();
end;

// The file of a unit that cannot have one: not to try each time
function WriteRefusal(const Request, Why, Source: string; const Sources: TStringArray): string;
var
  Head, Body: TByteWriter;
  i: Int32;
begin
  Head.Clear();
  Head.PutStr(Request);
  Head.PutStr(Why);
  Head.Put(0);
  Body.Clear();
  Body.PutHash(HashText(LoadFileContents(Source)));
  Body.Put(Length(Sources));
  for i := 0 to High(Sources) do
  begin
    Body.PutStr(Sources[i]);
    Body.PutHash(HashText(LoadFileContents(Sources[i])));
  end;
  Head.Append(Body);
  Result := WholeFile(Head);
end;

procedure TUnitWriter.Start(ACTX: TCompilerContext; AUnitID: Int32);
begin
  ctx    := ACTX;
  UnitID := AUnitID;
  OwnTypes     := TPointerToInt.Create(@HashAddress, 1024);
  ForeignTypes := TPointerToInt.Create(@HashAddress, 4096);
  HeapKeys     := TPointerToInt.Create(@HashAddress, 1024);
  FindHeapNames();
end;

procedure TUnitWriter.Finish();
begin
  OwnTypes.Free();
  ForeignTypes.Free();
  HeapKeys.Free();
end;

procedure TUnitWriter.WriteIface();
begin
  FindForeignTypes();
  Iface.Clear();
  GenericSettings.Clear();
  PutPascal(Iface);
  PutDeclared(Iface);
  PutClasses(Iface);
  PutTypes(Iface);
  PutTemplates(Iface);
  IfaceUnits := Length(UnitRefs);
  Units1.Clear();
  PutUnits(Units1, 0);
end;

procedure TUnitWriter.WriteCode();
begin
  FindForeignTypes();
  Code.Clear();
  PutCode(Code);
  Units2.Clear();
  PutUnits(Units2, IfaceUnits);
end;

// The file from the hash of the source on
function TUnitWriter.Body(): string;
var
  W: TByteWriter;
  U: ^TCodeUnit;
  i, n: Int32;
  Known: SizeInt;
begin
  U := @ctx.Units[UnitID];
  W.Clear();
  W.PutHash(U^.SourceHash);
  W.Put(Length(U^.Included));
  for i := 0 to High(U^.Included) do
  begin
    W.PutStr(U^.Included[i]);
    W.PutHash(HashText(LoadFileContents(U^.Included[i])));
  end;
  // the folders of its {$unitpath}. (an exported unit has what it imports with it)
  n := 0;
  if Exporting = nil then
    for i := 0 to High(ctx.UnitPaths) do
      if ctx.UnitPaths[i].Source = U^.Name then Inc(n);
  W.Put(n);
  if n > 0 then
    for i := 0 to High(ctx.UnitPaths) do
      if ctx.UnitPaths[i].Source = U^.Name then W.PutStr(ctx.UnitPaths[i].Folder);
  if U^.Linked then W.Put(U^.IfaceImports) else W.Put(-1);
  W.Put(Length(U^.Imports));
  for i := 0 to High(U^.Imports) do
  begin
    PutImport(W, U^.Imports[i]);
    Known := 0;
    if ctx.UnitIDs.Get(ctx.UnitKey(U^.Imports[i].Key, U^.Imports[i].ResolvedPath), Known) and (ctx.Units[Known].Linked or (ctx.Units[Known].FileHash <> 0)) then
      W.PutHash(ctx.Units[Known].FileHash)
    else
      Refuse('it imports ' + U^.Imports[i].ResolvedPath + ', which has no file');
  end;
  W.Append(Units1);
  W.Append(Iface);
  W.Append(GenericSettings);
  W.Append(Units2);
  W.Append(Code);
  Result := W.Text();
end;

// A type belongs to the first unit of a group that refers to it, so types only
// refer to those of units before theirs. The code comes after all of that.
function WriteUnits(ctx: TCompilerContext; const Group: TUnitImportArray; const Requests: TStringArray): TStringArray;
var
  Writers: array of TUnitWriter;
  Bodies: TStringArray;
  Head: TByteWriter;
  i, k, Pass: Int32;
  ID: SizeInt;
  Stamp: UInt64;
begin
  if Exporting <> nil then Exporting.NoteSources(ctx);
  ListPrelude(ctx);
  SetLength(Writers, Length(Group));
  SetLength(Bodies, Length(Group));
  SetLength(Result, Length(Group));
  try
    for i := 0 to High(Group) do
    begin
      if not ctx.UnitIDs.Get(ctx.UnitKey(Group[i].Key, Group[i].ResolvedPath), ID) then
        Refuse('it has another name on its own');
      if (Length(Group) > 1) and (ctx.Units[ID].Name <> Group[i].ResolvedPath) then
        Refuse('there are two units named ' + Group[i].Path + ': ' + ctx.Units[ID].Name + ' and ' + Group[i].ResolvedPath);
      Writers[i].Start(ctx, ID);
    end;
    if Length(ctx.UnitTypes) < Length(ctx.Units) then
      SetLength(ctx.UnitTypes, Length(ctx.Units));

    for Pass := 0 to 1 do
      for i := 0 to High(Writers) do
      begin
        if Pass = 0 then Writers[i].WriteIface() else Writers[i].WriteCode();
        ctx.UnitTypes[Writers[i].UnitID] := Copy(Writers[i].Types, 0, Writers[i].TypeCount);
      end;

    Stamp := 0;
    for i := 0 to High(Writers) do
    begin
      Bodies[i] := Writers[i].Body();
      Stamp := HashText(Bodies[i], Stamp);
    end;

    for i := 0 to High(Writers) do
    begin
      Head.Clear();
      Head.PutStr(Requests[i]);
      Head.PutStr('');
      if Length(Group) > 1 then
      begin
        Head.Put(Length(Group));
        for k := 0 to High(Group) do
        begin
          Head.PutStr(Group[k].Path);
          Head.PutStr(Group[k].Key);
          Head.PutStr(Group[k].ResolvedPath);
        end;
        Head.PutHash(Stamp);
      end else
        Head.Put(0);
      Head.PutStr(Bodies[i]);
      Result[i] := WholeFile(Head);
    end;
  finally
    for i := 0 to High(Writers) do
      Writers[i].Finish();
  end;
end;

// ----------------------------------------------------------------------------
// Reading

procedure TUnitReader.GetUnits(var R: TByteReader);
var
  Key: string;
  i, n, k: Int32;
  Known: SizeInt;
begin
  n := R.GetCount();
  k := Length(UnitRefs);
  SetLength(UnitRefs, k + n);
  for i := k to k + n - 1 do
    case R.GetByte() of
      0: UnitRefs[i] := UnitID;
      1: UnitRefs[i] := Int32(R.Get());
      2:
        begin
          Key := R.GetStr();
          if not ctx.UnitIDs.Get(ctx.UnitKey(Key, R.GetStr()), Known) then Damaged();
          UnitRefs[i] := Known;
        end;
    else
      Damaged();
    end;
end;

function TUnitReader.GetType(var R: TByteReader): XType;
var n, k: Int64;
begin
  n := R.Get();
  if n = 0 then Exit(nil);
  if n > 0 then
  begin
    if n > Length(Types) then Damaged();
    Exit(Types[n - 1]);
  end;

  n := -1 - n;
  if n > High(UnitRefs) then Damaged();
  n := UnitRefs[n];
  if n = 1 then n := 0;
  k := R.Get();
  if (n > High(ctx.UnitTypes)) or (k < 0) or (k > High(ctx.UnitTypes[n])) then Damaged();
  Result := ctx.UnitTypes[n][k];
end;

function TUnitReader.GetAddr(var R: TByteReader): Int64;
var n: Int64;
begin
  n := R.Get();
  if (n < 0) or (n > Length(UnitRefs)) then Damaged();
  if n > 0 then n := UnitRefs[n - 1];
  Result := UnitAddr(n, R.Get());
end;

function TUnitReader.GetVar(var R: TByteReader): TXprVar;
var Flags: Byte;
begin
  Result := NullVar;
  Result.VarType := GetType(R);
  Result.MemPos  := EMemPos(R.GetByte());
  if Result.MemPos in [mpLocal, mpGlobal, mpConst] then
    Result.Addr := GetAddr(R)
  else
    Result.Addr := R.Get();
  Flags := R.GetByte();
  Result.Reference     := (Flags and 1) <> 0;
  Result.IsGlobal      := (Flags and 2) <> 0;
  Result.NonWriteable  := (Flags and 4) <> 0;
  Result.IsBorrowedRef := (Flags and 8) <> 0;
  Result.KnownValue    := (Flags and 32) <> 0;
  Result.ConstValue    := 0;
  if Result.KnownValue then Result.ConstValue := R.Get();
  Result.IsTemporary   := (Flags and 16) <> 0;
  Result.NestingLevel  := Int32(R.Get());
end;

// Same order as PutTypeBody
procedure TUnitReader.GetTypeBody(var R: TByteReader; T: XType);
var
  i, k, n, m: Int32;
  Rec: XType_Record;
  M_: XType_Method;
  C: XType_Class;
  Info: TFieldInfo;
  Entries: TVMList;
  Item: TVMItem;
  Name: string;
begin
  T.DeclAs   := R.GetStr();
  T.StrictOf := GetType(R);
  if T.DeclAs <> '' then ctx.DistinctTypes := True;
  T.SubOf    := GetType(R);
  if T.SubOf <> nil then
  begin
    T.RangeLo := R.Get();
    T.RangeHi := R.Get();
  end;
  case KindOf(T) of
    tyRecord, tyLambda, tySet:
      begin
        Rec := XType_Record(T);
        Rec.Aligned := R.GetBool();
        Rec.UnitDoc := R.GetStr();
        Rec.FieldNames.Init([]);
        Rec.FieldTypes.Init([]);
        n := R.GetCount();
        for i := 0 to n - 1 do
        begin
          Rec.FieldNames.Add(R.GetStr());
          Rec.FieldTypes.Add(GetType(R));
        end;
        SetLength(Rec.FieldVisibility, R.GetCount());
        for i := 0 to High(Rec.FieldVisibility) do
          Rec.FieldVisibility[i] := EFieldVisibility(R.GetByte());
        SetLength(Rec.FieldArm, R.GetCount());
        for i := 0 to High(Rec.FieldArm) do
          Rec.FieldArm[i] := Int32(R.Get());
        if T is XType_Set then
        begin
          XType_Set(T).ElemType := GetType(R);
          XType_Set(T).Lo := R.Get();
          XType_Set(T).Hi := R.Get();
        end;
      end;

    tyStaticArray, tyShortString:
      begin
        XType_StaticArray(T).ItemType := GetType(R);
        XType_StaticArray(T).Lo       := R.Get();
        XType_StaticArray(T).Count    := R.Get();
        XType_StaticArray(T).IndexTypeName := R.GetStr();
      end;

    tyPointer, tyString:
      XType_Pointer(T).ItemType := GetType(R);

    tyArray:
      begin
        XType_Array(T).ItemType := GetType(R);
      end;

    tyMethod:
      begin
        M_ := XType_Method(T);
        M_.ItemType := GetType(R);
        SetLength(M_.Params, R.GetCount());
        for i := 0 to High(M_.Params) do
          M_.Params[i] := GetType(R);
        SetLength(M_.Passing, R.GetCount());
        for i := 0 to High(M_.Passing) do
          M_.Passing[i] := EPassBy(R.GetByte());
        SetLength(M_.ParamNames, R.GetCount());
        for i := 0 to High(M_.ParamNames) do
          M_.ParamNames[i] := R.GetStr();
        SetLength(M_.ParamDefaults, R.GetCount());
        for i := 0 to High(M_.ParamDefaults) do
          if R.GetBool() then
            M_.ParamDefaults[i] := GetVar(R)
          else
            M_.ParamDefaults[i] := NullVar;
        M_.ReturnType := GetType(R);
        SetLength(M_.TypeArgs, R.GetCount());
        for i := 0 to High(M_.TypeArgs) do
          M_.TypeArgs[i] := GetType(R);
        k := R.GetByte();
        M_.TypeMethod  := (k and 1) <> 0;
        M_.ClassMethod := (k and 2) <> 0;
        M_.IsNested    := (k and 4) <> 0;
        M_.IsAutocast  := (k and 8) <> 0;
        M_.IsCtor      := (k and 16) <> 0;
        M_.IsForward   := (k and 32) <> 0;
        M_.ExactArgs   := (k and 64) <> 0;
        M_.NestingLevel      := Int32(R.Get());
        M_.RealParamcount    := Int32(R.Get());
        M_.CallingConvention := R.GetStr();
        M_.AccessStyle       := EMethodType(R.GetByte());
        M_.ReadsField        := R.GetStr();
        M_.Visibility        := EFieldVisibility(R.GetByte());
        M_.UnitDoc           := R.GetStr();
      end;

    tyEnum:
      begin
        XType_Enum(T).Scope   := R.GetStr();
        XType_Enum(T).Invalid := R.GetStr();
        n := R.GetCount();
        SetLength(XType_Enum(T).MemberNames, n);
        SetLength(XType_Enum(T).MemberValues, n);
        for i := 0 to n - 1 do
        begin
          XType_Enum(T).MemberNames[i]  := R.GetStr();
          XType_Enum(T).MemberValues[i] := R.Get();
        end;
      end;

    tyClass:
      begin
        C := XType_Class(T);
        C.Parent   := XType_Class(GetType(R));
        SetLength(C.NestedNames, R.GetCount());
        SetLength(C.NestedTypes, Length(C.NestedNames));
        for i := 0 to High(C.NestedNames) do
        begin
          C.NestedNames[i] := R.GetStr();
          C.NestedTypes[i] := GetType(R);
        end;
        C.ItemType := GetType(R);
        C.UID      := R.GetStr();
        C.IsPascal := R.GetBool();
        C.FinalFieldCount := Int32(R.Get());
        if R.GetBool() then C.FinalParent := C.Parent;
        C.FieldNames.Init([]);
        C.FieldTypes.Init([]);
        C.FieldInfo.Init([]);
        n := R.GetCount();
        for i := 0 to n - 1 do
        begin
          C.FieldNames.Add(R.GetStr());
          C.FieldTypes.Add(GetType(R));
          k := R.GetByte();
          Info.IsWritable := (k and 1) <> 0;
          Info.IsPrivate  := (k and 2) <> 0;
          Info.Visibility := EFieldVisibility(R.GetByte());
          Info.UnitDoc    := R.GetStr();
          C.FieldInfo.Add(Info);
        end;
        n := R.GetCount();
        for i := 0 to n - 1 do
        begin
          Name := R.GetStr();
          Entries.Init([]);
          m := R.GetCount();
          for k := 0 to m - 1 do
          begin
            Item.Index     := Int32(R.Get());
            Item.MethodDef := GetType(R);
            Entries.Add(Item);
          end;
          C.VMT[Name] := Entries;
        end;
      end;
  else
    // only its base type
  end;
end;

function NewType(Kind: ETypeKind; BaseType: EExpressBaseType; const Name: string; Any: XType): XType;
var
  NoNames: XStringList;
  NoTypes: XTypeList;
  NoInfo: XFieldInfoList;
begin
  NoNames.Init([]);
  NoTypes.Init([]);
  NoInfo.Init([]);
  case Kind of
    tyPlain:       Result := XType.Create(BaseType);
    tyNumeric:     Result := XType_Numeric.Create(BaseType);
    tyBool:        Result := XType_Bool.Create(BaseType);
    tyChar:        Result := XType_Char.Create(BaseType);
    tyInteger:     Result := XType_Integer.Create(BaseType);
    tyFloat:       Result := XType_Float.Create(BaseType);
    tyRecord:      Result := XType_Record.Create(NoNames, NoTypes);
    tyStaticArray: Result := XType_StaticArray.Create(nil, 0, 0);
    tyShortString: Result := XType_ShortString.Create(nil, 0);
    tyWideBool:    Result := XType_WideBool.Create(BaseType);
    tySet:         Result := XType_Set.Create(nil, nil, 0, 0, 0);
    tyPointer:     Result := XType_Pointer.Create(nil);
    tyArray:       Result := XType_Array.Create(nil);
    tyString:      Result := XType_String.Create(Any);
    tyMethod:      Result := XType_Method.Create('', nil, nil, nil, False);
    tyLambda:      Result := XType_Lambda.Create(NoNames, NoTypes);
    tyEnum:        Result := XType_Enum.Create([], []);
    tyClass:       Result := XType_Class.Create(nil, NoNames, NoTypes, NoInfo);
  end;
  Result.BaseType := BaseType;
  Result.Name     := Name;
end;

procedure TUnitReader.GetTypes(var R: TByteReader);
var
  i, First, n: Int32;
  Kind, Base: Byte;
  Name: string;
  Bodies: TByteReader;
  Unused: XType;
begin
  n := R.GetCount();
  First := TypesRead;
  Inc(TypesRead, n);
  if Length(Types) > TypesRead then Damaged();
  SetLength(IsMapped, TypesRead);
  SetLength(Types, TypesRead);
  for i := First to High(Types) do
  begin
    Kind := R.GetByte();
    Base := R.GetByte();
    Name := R.GetStr();
    if (Kind > Ord(High(ETypeKind))) or (Base > Ord(High(EExpressBaseType))) then Damaged();
    if IsMapped[i] then Continue;
    Types[i] := NewType(ETypeKind(Kind), EExpressBaseType(Base), Name, ctx.GetType(xtAnsiChar));
    ctx.AddManagedType(Types[i]);
  end;

  Bodies.Start(R.GetPart());
  for i := First to High(Types) do
    if IsMapped[i] then
    begin
      // read past it: into one that nothing uses
      Unused := NewType(KindOf(Types[i]), Types[i].BaseType, '', ctx.GetType(xtAnsiChar));
      try
        GetTypeBody(Bodies, Unused);
      finally
        Unused.Free();
      end;
    end else
      GetTypeBody(Bodies, Types[i]);
end;

function TUnitReader.GetConstant(var R: TByteReader): TConstant;
var n: Int64;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Typ := EExpressBaseType(R.GetByte());
  n := R.Get();
  if Result.Typ in XprPointerTypes then
  begin
    if n >= 0 then Result.val_p := StaticRangeHeader(n)
    else if n = -2 then Result.val_p := ConstObject(R.Get());
  end else
    Result.val_i64 := n;
end;

// Finds the places of the parts of Iface
procedure TUnitReader.Split();
begin
  GenericSettings.Start(Data.GenericSettings);
  Rest.Start(Data.Iface);
  GetUnits(Rest);
  Pascal  := Rest.GetPart();
  TypeNames := Rest;
  Rest.GetCount(); Rest.GetPart();
  Vars    := Rest;
  Rest.GetCount(); Rest.GetPart();
  Classes := Rest;
  Rest.GetCount(); Rest.GetPart();
  // Rest is at the types now, and later at the generics
end;

// Whose a generated type is, see PutDeclared
function TUnitReader.OwnerOf(N: Int64): Int32;
begin
  if N = 1 then Exit(0);
  Dec(N, 2);
  if (N < 0) or (N > High(UnitRefs)) then Damaged();
  Result := UnitRefs[N];
end;

// The names of the types, once those are there
procedure TUnitReader.NameTypes();
var
  i, n: Int32;
  List: TByteReader;
  Key, Spelling: string;
  Owner: Int64;
  T: XType;
begin
  n := TypeNames.GetCount();
  List.Start(TypeNames.GetPart());
  for i := 0 to n - 1 do
  begin
    Key       := List.GetStr();
    Spelling  := List.GetStr();
    Owner     := List.Get();
    T         := GetType(List);
    if Owner = 0 then
      ctx.SetGlobalType(Key, T, UnitID)
    else
      ctx.SetGlobalType(Key, T, OwnerOf(Owner));
    if ctx.SystemDecl and (Owner = 0) then
      ctx.SystemTypes[BareName(Key)] := T;
    ctx.NoteDeclared(ctx.DeclaredTypes, Key, 0);
    if Spelling <> Key then ctx.NoteSpelling(Spelling);
  end;
end;

procedure TUnitReader.GetClasses(var R: TByteReader);
var
  i, n: Int32;
  Number: Int64;
  List: TByteReader;
  Name: string;
begin
  n := R.GetCount();
  List.Start(R.GetPart());
  for i := 0 to n - 1 do
  begin
    Number := List.Get();
    Name   := List.GetStr();
    if (Number < 1) or (Number > Length(Types)) or not (Types[Number - 1] is XType_Class) then Damaged();
    if IsMapped[Number - 1] then Continue;
    ctx.AddClassTable(Types[Number - 1], Name);
    if ctx.ClassUIDs.GetDef(XType_Class(Types[Number - 1]).UID, 0) = 0 then
      ctx.ClassUIDs[XType_Class(Types[Number - 1]).UID] := 1;
  end;
end;

procedure TUnitReader.GetDeclaredVars(var R: TByteReader);
var
  i, k, n, Index, Owner: Int32;
  Names: TByteReader;
  Key, Spelling: string;
  Kind: Byte;
  Generated, Known: Boolean;
  V: TXprVar;
  List: XIntList;
  Other: XType;
begin
  n := R.GetCount();
  Names.Start(R.GetPart());
  for i := 0 to n - 1 do
  begin
    Key       := Names.GetStr();
    Spelling  := Names.GetStr();
    Kind      := Names.GetByte();
    Generated := (Kind and 1) <> 0;
    Owner     := OwnerOf(Names.Get());
    V         := GetVar(Names);
    if V.MemPos = mpConst then
      if V.VarType.BaseType in XprStringTypes then
        Names.GetStr()
      else
        GetConstant(Names);

    Known := ctx.VarDecl[0].Get(Key, List);
    if not Known then List.Init([]);

    // one of the same routine is enough for those who look for it
    if Generated and (V.VarType is XType_Method) then
    begin
      Known := False;
      for k := 0 to List.High do
      begin
        Index := DecodeVarIndex(List.Data[k]).Index;
        Other := ctx.Variables.Data[Index].VarType;
        if (Index <= High(ctx.GeneratedVars)) and ctx.GeneratedVars[Index] and
           (ctx.VarUnit(Index) = Owner) and (Other is XType_Method) and Other.Equals(V.VarType) and (Other.Hash() = V.VarType.Hash()) then
          Known := True;
      end;
      if Known then Continue;
    end;

    Index := ctx.Variables.Add(V);
    ctx.NoteVarUnit(Index, Owner);
    if (Kind and 2) <> 0 then ctx.NoteSystemVar(Index);
    if Generated then
    begin
      if Index > High(ctx.GeneratedVars) then SetLength(ctx.GeneratedVars, Index * 2 + 64);
      ctx.GeneratedVars[Index] := True;
    end;
    // as RegVar does: overloads after each other, a variable before others
    if V.VarType.BaseType in [xtMethod, xtExternalMethod] then
      List.Add(EncodeVarIndex(0, Index))
    else if List.Size > 0 then
      List.Insert(EncodeVarIndex(0, Index), 0)
    else
      List.Init([EncodeVarIndex(0, Index)]);
    ctx.VarDecl[0][Key] := List;
    ctx.NoteDeclared(ctx.DeclaredVars, Key, 0);
    if Spelling <> Key then ctx.NoteSpelling(Spelling);
  end;
end;

// Before the unit's own names are there, as when it was compiled: the parser
// asks which types there are, and declares a few. Where it makes a type that
// the file has too, it takes that one (ctx.FileTypes, by name).
procedure TUnitReader.ParsePascalSource();
var
  Source, At, List: TByteReader;
  Saved: TCompilerSettings;
  i, n: Int32;
  Key: string;
begin
  if Pascal = '' then Exit;
  Source.Start(Pascal);
  At := TypeNames;
  n  := At.GetCount();
  List.Start(At.GetPart());
  Saved := ctx.FSettings;
  ctx.FileTypes := TStringToObject.Create(@HashStr);
  try
    for i := 0 to n - 1 do
    begin
      Key := List.GetStr();
      List.GetStr();
      List.Get();
      ctx.FileTypes[Key] := GetType(List);
    end;
    Source.GetByte();
    ctx.FSettings := GetSettings(GenericSettings);
    ListGenerics(ParsePascal(GetTokens(Source), ctx), Generics, True);
  finally
    ctx.FileTypes.Free();
    ctx.FileTypes := nil;
    ctx.FSettings := Saved;
  end;
end;

procedure TUnitReader.GetTemplates(var R: TByteReader);
var
  i, k, n: Int32;
  Kind: ETemplateKind;
  Name: string;
  List: TByteReader;
  Saved: TCompilerSettings;

  function Find(Node: XTree_Node): XTree_Node;
  var j: Int32;
  begin
    Result := nil;
    if Node is XTree_ExprList then
    begin
      for j := 0 to High(XTree_ExprList(Node).List) do
      begin
        Result := Find(XTree_ExprList(Node).List[j]);
        if Result <> nil then Exit;
      end;
    end
    else if (Kind = tkFunction) and (Node is XTree_GenericFunction) then
    begin
      if XTree_GenericFunction(Node).GenericFunction.Name = Name then Result := Node;
    end
    else if (Kind = tkClassDecl) and (Node is XTree_ClassDecl) then
    begin
      if XTree_ClassDecl(Node).ClassDeclName = Name then Result := Node;
    end
    else if (Kind = tkTypeDecl) and (Node is XTree_TypeDecl) then
      if XTree_TypeDecl(Node).Name = Name then Result := Node;
  end;

var
  Node: XTree_Node;
begin
  n := R.GetCount();
  List.Start(R.GetPart());
  Saved := ctx.FSettings;
  try
    for i := 0 to n - 1 do
    begin
      k := List.GetByte();
      if k > Ord(High(ETemplateKind)) then Damaged();
      Kind     := ETemplateKind(k);
      Name     := List.GetStr();
      List.GetByte();
      ctx.FSettings := GetSettings(GenericSettings);
      Node := Find(Parse(GetTokens(List), ctx));
      if Node = nil then Damaged();
      Node.Compile(NullResVar, []);
    end;
    for i := 0 to High(Generics) do
    begin
      // of the other types, only those that the file has not (IsOpen)
      if (Generics[i] is XTree_TypeDecl) and (Length(XTree_TypeDecl(Generics[i]).TypeParams) = 0) then
      begin
        Name := XTree_TypeDecl(Generics[i]).Name;
        Name := XprCase(ctx.DeclNamespace(Name, False) + Name);
        if ctx.TypeOfUnit(Name, UnitID) <> nil then Continue;
      end;
      Generics[i].Compile(NullResVar, []);
    end;
  finally
    ctx.FSettings := Saved;
  end;
end;

procedure TUnitReader.GetArg(var R: TByteReader; out Arg: TInstructionData);
var
  Flags, Base: Byte;
  Key: string;
  k, Nth, Index: Int32;
  List: XIntList;
begin
  FillChar(Arg, SizeOf(Arg), 0);
  Flags := R.GetByte();
  Base  := R.GetByte();
  if ((Flags and 7) > Ord(High(EMemPos))) or (Base > Ord(High(EExpressBaseType))) then Damaged();
  Arg.Pos         := EMemPos(Flags and 7);
  Arg.BaseType    := EExpressBaseType(Base);
  Arg.Reference   := (Flags and ARG_REFERENCE) <> 0;
  Arg.IsTemporary := (Flags and ARG_TEMPORARY) <> 0;
  if (Flags and ARG_NESTED) <> 0 then Arg.NestingLevel := Int32(R.Get());

  case Arg.Pos of
    mpLocal, mpGlobal:
      if (Flags and ARG_OF_UNIT) <> 0 then
        Arg.Arg := GetAddr(R)
      else
        Arg.Arg := R.Get();
    mpConst:
      Arg.Arg := UnitAddr(UnitID, R.Get());
    mpHeap:
      begin
        Key := R.GetStr();
        Nth := Int32(R.Get());
        if ctx.VarDecl[0].Get(Key, List) then
          for k := 0 to List.High do
          begin
            Index := DecodeVarIndex(List.Data[k]).Index;
            if ctx.Variables.Data[Index].MemPos <> mpHeap then Continue;
            if Nth = 0 then
            begin
              Arg.Arg := ctx.Variables.Data[Index].Addr;
              Exit;
            end;
            Dec(Nth);
          end;
        raise EUnitFile.CreateFmt('the host has no `%s`', [Key]);
      end;
  else
    Arg.Arg := R.Get();
  end;
end;

procedure TUnitReader.GetSections(var R: TByteReader);
var
  s, i, k, n, First, Size, Line, Doc, Setting: Int32;
  Settings: array of TCompilerSettings;
  Docs: TStringArray;
  Kind, What: Byte;
  List: TByteReader;
  Sec: ^TCodeSection;
  P: ^TInstruction;
  C: XType;
  Target: Int64;

  function ClassOf(): XType_Class;
  var T: XType;
  begin
    T := GetType(List);
    if not (T is XType_Class) then Damaged();
    Result := XType_Class(T);
  end;

  function NativeImport(): Pointer;
  var
    Import: PXprNativeImport;
    Lib, Sym: string;
    Typ: XType;
    OK, Waits: Boolean;
    Structs: Pointer;
  begin
    Lib := List.GetStr();
    Sym := List.GetStr();
    Typ := GetType(List);
    Waits := List.GetByte() <> 0;
    if not (Typ is XType_Method) then Damaged();
    if not FFILoaded() then
      ctx.RaiseException('FFI module is not loaded!');
    Import := AllocMem(SizeOf(TXprNativeImport));
    if Sym = '' then
      OK := XprBuildImportCIF(Import^, XType_Method(Typ), StrToABI(XType_Method(Typ).CallingConvention), Structs)
    else
      OK := XprResolveImport(Import^, Lib, Sym, XType_Method(Typ), StrToABI(XType_Method(Typ).CallingConvention), Structs);
    if Structs <> nil then
      ctx.Intermediate.AddNativeImport(Structs); // freed with the others
    if not OK then
    begin
      FreeMem(Import);
      ctx.RaiseException(Format('Could not load "%s" from "%s"', [Sym, Lib]));
    end;
    Import^.Waits := Waits;
    ctx.Intermediate.AddNativeImport(Import);
    ctx.NoteNativeImport(Import, Lib, Sym, Typ);
    Result := Import;
  end;

  function CallbackInfo(): Pointer;
  var
    Info: PXprCallbackTypeInfo;
    j: Int32;
  begin
    Info := AllocMem(SizeOf(TXprCallbackTypeInfo));
    ctx.Intermediate.AddNativeImport(Info);
    Info^.ArgCount := List.GetCount();
    if Info^.ArgCount > Length(Info^.ArgTypes) then Damaged();
    for j := 0 to Info^.ArgCount - 1 do
    begin
      Info^.ArgTypes[j] := EExpressBaseType(List.GetByte());
      Info^.ArgIsRef[j] := List.GetBool();
      Info^.ArgSizes[j] := XprTypeSize[Info^.ArgTypes[j]];
    end;
    Info^.HasReturn := List.GetBool();
    Info^.RetType   := EExpressBaseType(List.GetByte());
    if Info^.HasReturn then Info^.RetSize := XprTypeSize[Info^.RetType];
    Info^.ABI       := TFFIABI(List.GetByte());
    Info^.Shared    := List.GetBool();
    Result := Info;
  end;

begin
  GetTypes(R);

  SetLength(Settings, R.GetCount());
  for i := 0 to High(Settings) do
    Settings[i] := GetSettings(R);
  SetLength(Docs, R.GetCount());
  for i := 0 to High(Docs) do
    Docs[i] := R.GetStr();

  n := R.GetCount();
  List.Start(R.GetPart());
  First := Length(ctx.Sections);
  SetLength(ctx.Sections, First + n);
  for s := First to First + n - 1 do
  begin
    Sec  := @ctx.Sections[s];
    Kind := List.GetByte();
    if Kind > Ord(High(ESectionKind)) then Damaged();
    Sec^.Kind     := ESectionKind(Kind);
    Sec^.UnitID   := UnitID;
    Sec^.ClassID  := -1;
    Sec^.VMTIndex := -1;
    Size := List.GetCount();
    if Sec^.Kind = skFunction then
    begin
      Sec^.DataLocation := GetAddr(List);
      if List.GetBool() then
      begin
        C := ClassOf();
        i := Int32(List.Get());
        // a class that was there has its methods
        Sec^.ClassID  := XType_Class(C).ClassID;
        Sec^.VMTIndex := i;
        if MappedTypes.Contains(PtrUInt(C)) then
        begin
          Sec^.ClassID  := -1;
          Sec^.VMTIndex := -1;
        end;
      end;
    end;

    SetLength(Sec^.Code.Data, Size);
    SetLength(Sec^.DocPos.Data, Size);
    SetLength(Sec^.Settings.Data, Size);
    Sec^.Code.FTop     := Size - 1;
    Sec^.DocPos.FTop   := Size - 1;
    Sec^.Settings.FTop := Size - 1;
    Inc(ctx.FClosedCode, Size);

    Line    := 0;
    Doc     := 0;
    Setting := 0;
    for i := 0 to Size - 1 do
    begin
      P := @Sec^.Code.Data[i];
      FillChar(P^, SizeOf(TInstruction), 0);
      Target := List.Get();
      if (Target < 0) or (Target > Ord(High(EIntermediate))) then Damaged();
      P^.Code  := EIntermediate(Target);
      P^.nArgs := List.GetByte();
      What := List.GetByte();
      if (What and 1) <> 0 then Doc     := Int32(List.Get());
      if (What and 2) <> 0 then Setting := Int32(List.Get());
      if (Doc < 0) or (Doc > High(Docs)) or (Setting < 0) or (Setting > High(Settings)) then Damaged();
      Inc(Line, List.Get());
      Sec^.DocPos.Data[i].Document := Docs[Doc];
      Sec^.DocPos.Data[i].Line     := Line;
      Sec^.DocPos.Data[i].Column   := Int32(List.Get());
      Sec^.Settings.Data[i]        := Settings[Setting];

      if (What shr 2) > Length(P^.Args) then Damaged();
      for k := 0 to (What shr 2) - 1 do
        if k = ClassArg(P^.Code) then
        begin
          P^.Args[k].Pos := mpImm;
          P^.Args[k].Arg := ClassOf().ClassID;
        end
        else if (P^.Code = icSECTION) and (k = 0) then
        begin
          P^.Args[0].Pos := mpImm;
          Target := List.Get();
          if Target >= 0 then Inc(Target, First);
          P^.Args[0].Arg := Target; // below 0: see PatchSections
        end
        else if (P^.Code in [icFFICALL, icFFICALL_DYN]) and (k = 0) then
        begin
          P^.Args[0].Pos      := mpImm;
          P^.Args[0].BaseType := xtPointer;
          P^.Args[0].Arg      := PtrInt(NativeImport());
        end
        else if (P^.Code = icCREATE_CALLBACK) and (k = 1) then
        begin
          P^.Args[1].Pos := mpImm;
          P^.Args[1].Arg := PtrInt(CallbackInfo());
        end
        else
          GetArg(List, P^.Args[k]);
    end;

    case Sec^.Kind of
      skFinish:  Finalizer.Section := s;
      skRelease: ctx.Units[UnitID].ReleaseSection := s;
    end;
  end;
  FirstSection := First;
  LastSection  := High(ctx.Sections);
  Data.Rest    := Int32(R.Get());
end;

// Where a section runs an import, or a part of the unit that waited: it is
// known now which of them this is the place for.
procedure TUnitReader.PatchSections();
var
  s, i, k, First: Int32;
  Target: Int64;
  P: ^TInstruction;
  DocPos: TDocPos;
  Settings: TCompilerSettings;
begin
  First := Length(ctx.Sections);
  for s := FirstSection to LastSection do
    for i := 0 to ctx.Sections[s].Code.High do
    begin
      P := @ctx.Sections[s].Code.Data[i];
      if (P^.Code <> icSECTION) or (P^.Args[0].Arg >= 0) then Continue;
      Target := P^.Args[0].Arg;

      if Target = SECTION_WAITING then
      begin
        Target := -1;
        if Length(Waiting) > 0 then Target := First;
      end
      else if Target = SECTION_REST then
      begin
        Target := -1;
        if RunsRest and (Data.Rest >= 0) then Target := FirstSection + Data.Rest;
      end else
      begin
        Target := -1 - Target;
        if Target > High(Inits) then Damaged();
        Target := Inits[Target];
      end;

      if Target >= 0 then
        P^.Args[0].Arg := Target
      else
      begin
        // it has run by now, or waits: go on with the next
        P^.Code := icRELJMP;
        P^.Args[0].Arg := 0;
      end;
      if Target <> First then Continue;

      // what waited: a section that runs each
      DocPos   := ctx.Sections[s].DocPos.Data[i];
      Settings := ctx.Sections[s].Settings.Data[i];
      SetLength(ctx.Sections, First + 1);
      ctx.Sections[First].Kind     := skInit;
      ctx.Sections[First].UnitID   := UnitID;
      ctx.Sections[First].ClassID  := -1;
      ctx.Sections[First].VMTIndex := -1;
      ctx.Sections[First].Code.Init([]);
      ctx.Sections[First].DocPos.Init([]);
      ctx.Sections[First].Settings.Init([]);
      for k := 0 to High(Waiting) do
      begin
        ctx.Sections[First].Code.Add(GetInstr(icSECTION, [Immediate(Waiting[k])]));
        ctx.Sections[First].DocPos.Add(DocPos);
        ctx.Sections[First].Settings.Add(Settings);
      end;
      Inc(ctx.FClosedCode, Length(Waiting));
    end;
end;

procedure TUnitReader.GetCode(var R: TByteReader);
var
  i, k, n: Int32;
  U: ^TCodeUnit;
  Kind: EDiagnosticKind;
  Msg: string;
  At: TDocPos;
begin
  U := @ctx.Units[UnitID];
  U^.Ident := R.GetStr();
  ctx.NoteSpelling(U^.Ident);
  U^.FrameTop := UnitAddr(UnitID, R.Get());
  n := R.GetCount();
  for i := 0 to n - 1 do
    U^.Constants.Add(GetConstant(R));
  SetLength(U^.StringTable, R.GetCount());
  for i := 0 to High(U^.StringTable) do
    U^.StringTable[i] := InternLiteral(R.GetStr());
  SetLength(U^.FrameVars, R.GetCount());
  for i := 0 to High(U^.FrameVars) do
  begin
    SetLength(U^.FrameVars[i], R.GetCount());
    for k := 0 to High(U^.FrameVars[i]) do
    begin
      U^.FrameVars[i][k].Addr := R.Get();
      U^.FrameVars[i][k].Size := R.Get();
      U^.FrameVars[i][k].Kind := EFrameVarKind(R.GetByte());
    end;
  end;
  U^.EndSettings := GetSettings(R);

  n := R.GetCount();
  for i := 0 to n - 1 do
  begin
    Kind := EDiagnosticKind(R.GetByte());
    Msg  := R.GetStr();
    At.Document := R.GetStr();
    At.Line     := Int32(R.Get());
    At.Column   := Int32(R.Get());
    // (who imports an exported unit cannot do anything about them)
    if (ReadFor.ctx = nil) or (Exporting <> nil) then ctx.AddDiagnostic(Kind, Msg, At);
  end;

  GetSections(R);
end;

// Of a used unit, from the key of its import
function AliasOf(const Key: string): string;
begin
  Result := Copy(Key, Length('#uses:') + 1, Length(Key));
end;

function TUnitData.IsMember(const Import: TUnitImport): Boolean;
var i: Int32;
begin
  for i := 0 to High(Group) do
    if Import.UsesUnit and (Group[i].Key = Import.Key) then Exit(True);
  Result := False;
end;

// Reads and checks the head. nil: not a unit file, another version or damaged
function ReadHead(const Bytes: string): TUnitData;
var
  R: TByteReader;
  i: Int32;
  Sum: UInt64;
  Head: string;
begin
  Result := nil;
  try
    R.Start(Bytes);
    if R.GetStr() <> UNIT_FILE_MAGIC then Exit;
    if R.Get() <> UNIT_FILE_VERSION then Exit;
    Sum  := R.GetHash();
    Head := R.GetPart();
    if HashText(Head) <> Sum then Exit;

    Result := TUnitData.Create();
    Result.Importer := ReadFor;
    R.Start(Head);
    Result.Request    := R.GetStr();
    Result.Refusal    := R.GetStr();
    SetLength(Result.Group, R.GetCount());
    for i := 0 to High(Result.Group) do
    begin
      Result.Group[i].Path         := R.GetStr();
      Result.Group[i].Key          := R.GetStr();
      Result.Group[i].ResolvedPath := R.GetStr();
      Result.Group[i].UsesUnit     := True;
    end;
    if Result.Group <> nil then Result.Stamp := R.GetHash();
    R.Start(R.GetPart());
    Result.SourceHash := R.GetHash();
    SetLength(Result.Included, R.GetCount());
    SetLength(Result.IncludedHash, Length(Result.Included));
    for i := 0 to High(Result.Included) do
    begin
      Result.Included[i]     := R.GetStr();
      Result.IncludedHash[i] := R.GetHash();
    end;
    if Result.Refusal <> '' then Exit;
    SetLength(Result.UnitPaths, R.GetCount());
    for i := 0 to High(Result.UnitPaths) do
      Result.UnitPaths[i] := R.GetStr();
    Result.IfaceImports := Int32(R.Get());
    SetLength(Result.Imports, R.GetCount());
    for i := 0 to High(Result.Imports) do
    begin
      Result.Imports[i].Import    := GetImport(R);
      Result.Imports[i].IfaceHash := R.GetHash();
    end;
    // each a list `units`, and what refers to it
    Result.Iface     := R.GetPart();
    Head             := R.GetPart();
    Result.IfaceHash := HashText(Head, HashText(Result.Iface));
    // what it imports shows through its types: that counts as well
    for i := 0 to High(Result.Imports) do
      Result.IfaceHash := HashText(IntToStr(Int64(Result.Imports[i].IfaceHash)), Result.IfaceHash);
    Result.Iface     := Result.Iface + Head;
    Result.GenericSettings := R.GetPart();
    Result.Code      := R.GetPart();
    Result.Code      := Result.Code + R.GetPart();
  except
    on E: EUnitFile do
    begin
      Result.Free();
      Result := nil;
    end;
  end;
end;

// ----------------------------------------------------------------------------
// Reading units: one, or a group

function TGroupReader.IndexOf(UnitID: Int32): Int32;
begin
  Result := High(Units);
  while (Result >= 0) and (Units[Result].UnitID <> UnitID) do Dec(Result);
end;

// The unit is the one that is compiled now, as in TCompilerContext.ImportUnit
procedure TGroupReader.Enter(k: Int32);
begin
  ctx.FCompilingStack.Add(ctx.Units[Units[k].UnitID].Name);
  ctx.FNamespaceStack.Add(ctx.Units[Units[k].UnitID].NS);
  ctx.SwapUnit(Units[k].UnitID);
end;

procedure TGroupReader.Leave(Previous: Int32);
begin
  ctx.FNamespaceStack.Pop();
  ctx.FCompilingStack.Pop();
  ctx.SwapUnit(Previous);
end;

// Imports First to Last of unit k, which is entered. The first that asks for a
// unit runs its code.
procedure TGroupReader.ImportsOf(k, First, Last: Int32);
var
  i, m: Int32;
  Import: TUnitImport;
  SavedDecl: Boolean;
  SavedImplicit: string;
begin
  for i := First to Last do
  begin
    Import := Units[k].Data.Imports[i].Import;
    ctx.FSettings := Import.Settings;
    Units[k].Inits[i]     := -1;
    Units[k].InitUnits[i] := -1;
    if not Units[k].Data.IsMember(Import) then
    begin
      // (as in ImportPascalCompatModules, which such an import is from)
      SavedDecl := ctx.SystemDecl;
      ctx.SystemDecl := Import.IsSystem;
      SavedImplicit    := ctx.ImplicitUnit;
      ctx.ImplicitUnit := Import.Implicit;
      if Import.IsSystem then ctx.FNamespaceStack.Add(Import.NS);
      try
        ctx.ImportUnit(Import.Path, Import.Alias, NoDocPos, Import.UsesUnit or Import.ByUses, Import.ResolvedPath, Import.ForItself);
      finally
        if Import.IsSystem then ctx.FNamespaceStack.Pop();
        ctx.SystemDecl := SavedDecl;
        ctx.ImplicitUnit := SavedImplicit;
      end;
      Units[k].Inits[i] := ctx.ImportedInit;
      Continue;
    end;

    m := 0;
    while Units[k].Data.Group[m].Key <> Import.Key do Inc(m);
    ctx.NoteUsedNS(Units[m].Alias);
    if Units[m].UnitID = 0 then
    begin
      Visit(m);
      Units[k].InitUnits[i] := m;
    end;
    ctx.NoteUses(Units[m].UnitID, Units[m].Alias, True);
  end;
end;

// The implementation of unit k and what comes after it
procedure TGroupReader.Rest(k: Int32);
begin
  ImportsOf(k, Units[k].Data.IfaceImports, High(Units[k].Data.Imports));
  Units[k].Finalizer := XTree_RunSection.Create(-1, ctx, NoDocPos);
  ctx.UnitFinalizers += Units[k].Finalizer;
end;

// See TCompilerContext.MarkInterfaceDone
procedure TGroupReader.RunWaiting(k: Int32);
var
  i, m, Previous: Int32;
  Now: array of Int32;
begin
  if InInterface > 0 then Exit;
  Now   := Queue;
  Queue := nil;
  for i := 0 to High(Now) do
  begin
    m := Now[i];
    Insert(m, Units[k].Waiting, Length(Units[k].Waiting));
    Previous := ctx.CurrentUnit;
    Enter(m);
    Rest(m);
    Leave(Previous);
  end;
end;

// The units in the order the compiler gets to them from unit k, also those
// that a group imports: what is initialized when, and which globals are
// released first, is as it is from source.
procedure TGroupReader.Visit(k: Int32);
var
  Data: TUnitData;
  Import: TUnitImport;
  ID, Previous: Int32;
begin
  Data   := Units[k].Data;
  Import := Data.Group[k];
  ID     := ctx.NewUnit(Import.ResolvedPath);
  Units[k].UnitID := ID;
  ctx.Units[ID].NS := ctx.UnitNamespace(Import.UsesUnit, Units[k].Alias, Import.ResolvedPath);
  ctx.NoteUnitKey(ID, Import.Key);
  ctx.Units[ID].FileHash    := Data.IfaceHash;
  ctx.Units[ID].SourceHash  := Data.SourceHash;
  ctx.Units[ID].Included    := Data.Included;
  // what the import node looks for when it compiles its bodies
  ctx.FUnitASTCache[ctx.UnitKey(Import.Key, Import.ResolvedPath)] := XTree_ExprList.Create(XNodeArray(nil), ctx, NoDocPos);
  SetLength(Units[k].Inits, Length(Data.Imports));
  SetLength(Units[k].InitUnits, Length(Data.Imports));

  Previous := ctx.CurrentUnit;
  Enter(k);
  if Data.IfaceImports >= 0 then
  begin
    Inc(InInterface);
    ImportsOf(k, 0, Data.IfaceImports - 1);
    Dec(InInterface);
    RunWaiting(k);
    Units[k].RunsRest := InInterface = 0;
    if InInterface > 0 then
      Insert(k, Queue, Length(Queue))
    else
      Rest(k);
  end else
  begin
    Data.IfaceImports := 0; // all is the rest, in the same section
    Rest(k);
    Data.IfaceImports := -1;
  end;
  Leave(Previous);
end;

// A type made from a generic that another unit has made as well is the same
// type: IsMapped. The names of types come before the types.
procedure TGroupReader.FindMapped(var R: TUnitReader);
var
  i, k, n: Int32;
  Number: Int64;
  At, List: TByteReader;
  Key: string;
  Owner: Int64;
  Known: XType;
begin
  At := R.TypeNames;
  n  := At.GetCount();
  List.Start(At.GetPart());
  for i := 0 to n - 1 do
  begin
    Key := List.GetStr();
    List.GetStr();
    Owner     := List.Get();
    Number    := List.Get();
    k := IndexOf(R.UnitID);
    if Number < 0 then
    begin
      // of another unit: of this group?
      if -1 - Number > High(R.UnitRefs) then Damaged();
      k := IndexOf(R.UnitRefs[-1 - Number]);
      Number := List.Get() + 1;
    end;
    if (Owner = 0) or (Number <= 0) or (k < 0) then Continue;
    Known := ctx.TypeDecl[0].GetDef(Key, nil);
    if (Known = nil) or (ctx.TypeUnits.GetDef(Key, 0) <> R.OwnerOf(Owner)) then Continue;
    if Number > Length(Units[k].Types) then
    begin
      SetLength(Units[k].Types, Number);
      SetLength(Units[k].IsMapped, Number);
    end;
    Units[k].Types[Number - 1]    := Known;
    Units[k].IsMapped[Number - 1] := True;
    R.MappedTypes[PtrUInt(Known)] := 1;
  end;
end;

// Puts a checked unit into the context: its imports, then the unit, and those
// of its group
function ReadUnit(ctx: TCompilerContext; Data: TUnitData; const Import: TUnitImport): Int32;
var
  R: TGroupReader;
  Mapped: TPointerToInt;
  Bytes: TByteReader;
  i, k, Importer, First: Int32;
  SavedPrivate: string;
  SavedRecord, SavedDeclare: Boolean;
  Settings: TCompilerSettings;
begin
  ListPrelude(ctx);
  R := Default(TGroupReader);
  R.ctx := ctx;
  // (it may have been read for an import that spells the path differently)
  if Length(Data.Members) = 1 then Data.Group[0] := Import;
  SetLength(R.Units, Length(Data.Members));
  First  := 0;
  Mapped := TPointerToInt.Create(@HashAddress);
  for i := 0 to High(R.Units) do
  begin
    R.Units[i].ctx  := ctx;
    R.Units[i].Data := Data.Members[i];
    R.Units[i].MappedTypes := Mapped;
    R.Units[i].Alias := Import.Alias;
    if Length(R.Units) > 1 then R.Units[i].Alias := AliasOf(Data.Group[i].Key);
    if Data.Members[i] = Data then First := i;
  end;

  // as in TCompilerContext.ImportUnit
  Settings     := ctx.FSettings;
  Importer     := ctx.CurrentUnit;
  SavedPrivate := ctx.PrivateNamespace;
  SavedRecord  := ctx.RecordInterface;
  SavedDeclare := ctx.DeclarePrivate;
  ctx.PrivateNamespace := '';
  ctx.RecordInterface  := False;
  ctx.DeclarePrivate   := False;
  try
    Inc(ctx.LoadingImports);
    R.Visit(First);
    Dec(ctx.LoadingImports);
    Result := R.Units[First].UnitID;

    if Length(ctx.UnitTypes) < Length(ctx.Units) then
      SetLength(ctx.UnitTypes, Length(ctx.Units));
    for i := 0 to High(R.Units) do
    begin
      if R.Units[i].UnitID = 0 then Damaged();
      R.Units[i].Split();
    end;
    for i := 0 to High(R.Units) do
      R.FindMapped(R.Units[i]);
    for i := 0 to High(R.Units) do
    begin
      R.Units[i].GetTypes(R.Units[i].Rest);
      R.Units[i].IfaceTypes := R.Units[i].TypesRead;
      ctx.UnitTypes[R.Units[i].UnitID] := R.Units[i].Types;
    end;
    for i := 0 to High(R.Units) do
    begin
      R.Enter(i);
      R.Units[i].ParsePascalSource();
      R.Leave(Importer);
    end;

    for i := 0 to High(R.Units) do R.Units[i].NameTypes();
    for i := 0 to High(R.Units) do R.Units[i].GetClasses(R.Units[i].Classes);
    for i := 0 to High(R.Units) do R.Units[i].GetDeclaredVars(R.Units[i].Vars);

    for i := 0 to High(R.Units) do
    begin
      Bytes.Start(R.Units[i].Data.Code);
      R.Units[i].GetUnits(Bytes);
      R.Units[i].GetCode(Bytes);
      ctx.UnitTypes[R.Units[i].UnitID] := R.Units[i].Types;
    end;
    // others refer only to the types of the interface
    for i := 0 to High(R.Units) do
      ctx.UnitTypes[R.Units[i].UnitID] := Copy(R.Units[i].Types, 0, R.Units[i].IfaceTypes);

    for i := 0 to High(R.Units) do
    begin
      for k := 0 to High(R.Units[i].InitUnits) do
        if R.Units[i].InitUnits[k] >= 0 then
          R.Units[i].Inits[k] := R.Units[R.Units[i].InitUnits[k]].FirstSection;
      for k := 0 to High(R.Units[i].Waiting) do
        R.Units[i].Waiting[k] := R.Units[R.Units[i].Waiting[k]].FirstSection + R.Units[R.Units[i].Waiting[k]].Data.Rest;
      R.Units[i].PatchSections();
    end;
    ctx.ImportedInit := R.Units[First].FirstSection;

    for i := 0 to High(R.Units) do
    begin
      R.Enter(i);
      R.Units[i].GetTemplates(R.Units[i].Rest);
      R.Leave(Importer);
    end;
  finally
    Mapped.Free();
    ctx.PrivateNamespace := SavedPrivate;
    ctx.RecordInterface  := SavedRecord;
    ctx.DeclarePrivate   := SavedDeclare;
    ctx.FSettings        := Settings;
  end;
end;

// ----------------------------------------------------------------------------
// The files

constructor TUnitCache.Create(const ADirectory: string);
begin
  FDirectory := ADirectory;
  if FDirectory <> '' then FDirectory := IncludeTrailingPathDelimiter(FDirectory);
  if FDirectory <> '' then ForceDirectories(FDirectory);
  FKnown   := TStringToIntDict.Create(@HashStr);
  FRefused := TStringToIntDict.Create(@HashStr);
  FUsesOf  := TStringToIntDict.Create(@HashStr);
  FSourceOf := TStringToIntDict.Create(@HashStr);
end;

destructor TUnitCache.Destroy;
begin
  Reset();
  FKnown.Free();
  FRefused.Free();
  FUsesOf.Free();
  FSourceOf.Free();
  inherited;
end;

// Forgets which files are up to date: before each compile
procedure TUnitCache.Reset();
var i: Int32;
begin
  for i := 0 to High(FUnits) do
    FUnits[i].Free();
  FUnits := nil;
  FKnown.Clear();
  FRefused.Clear();
  FUsesOf.Clear();
  FSourceOf.Clear();
  FUses     := nil;
  FSources  := nil;
  FExported := nil;
  FBuilding := nil;
  FTouched  := nil;
  Built  := 0;
  Loaded := 0;
  Problems := nil;
end;

procedure TUnitCache.Note(const Problem: string);
begin
  SetLength(Problems, Length(Problems) + 1);
  Problems[High(Problems)] := Problem;
end;

// The compiler, for the files that others make: what its files are made of
function CompilerKey(): string;
var i: Int32;
begin
  Result := {$IFDEF WINDOWS}'windows'{$ELSE}{$IFDEF DARWIN}'darwin'{$ELSE}'unix'{$ENDIF}{$ENDIF} +
            {$IFDEF CPUAARCH64}'-arm'{$ELSE}''{$ENDIF};
  for i := 0 to Ord(High(EIntermediate)) do
    Result += '|' + GetEnumName(TypeInfo(EIntermediate), i);
  for i := 0 to Ord(High(EExpressBaseType)) do
    Result += '|' + GetEnumName(TypeInfo(EExpressBaseType), i);
end;

// What a unit file refers to by number: the system library, the host's names,
// and the compiler that makes the code. In the folder that is only ever this
// very compiler (Exported: any that is the same).
function TUnitCache.PreludeHash(ctx: TCompilerContext; Exported: Boolean): UInt64;
var
  i: Int32;
  S: string;
begin
  if Exported then S := CompilerKey() else S := IntToStr(FileAge(ParamStr(0)));
  S := HostKey + '|' + IntToStr(SizeOf(Pointer)) + '|' + S + '|' +
       IntToStr(ctx.FirstOwnVar) + '|' + IntToStr(ctx.PreludeDeclared);
  for i := 2 to ctx.PreludeUnits do
    S += '|' + IntToStr(Int64(ctx.Units[i].SourceHash));
  Result := HashText(S);
end;

// The settings, names and namespace a unit is compiled with are its importer's
function TUnitCache.RequestKey(ctx: TCompilerContext; const Import: TUnitImport): string;
var
  W: TByteWriter;
  Path: string;
begin
  // a program gets one unit for a key, so an exported file has one
  if IsExporting() then Exit(Import.Key);

  W.Clear();
  W.PutHash(PreludeHash(ctx));
  W.PutStr(Import.ResolvedPath);
  W.PutStr(KeyWithoutPath(Import.Key));
  W.PutBool(Import.IsSystem);
  W.PutStr(Import.Implicit);
  // (a used unit is the same for all who use it)
  if not Import.UsesUnit then W.PutStr(Import.NS);
  PutSettings(W, Import.Settings);
  // where its {$I} files are looked for
  if LowerCase(ExtractFileExt(Import.ResolvedPath)) <> '.xpr' then
    for Path in ctx.IncludeSearchPaths() do
      W.PutStr(Path);
  // what its {$ifdef} are answered with
  for Path in PascalDefines do
    W.PutStr(Path);
  Result := W.Text();
end;

function TUnitCache.FileNameOf(const Import: TUnitImport; const Request: string): string;
begin
  Result := FDirectory + ChangeFileExt(ExtractFileName(Import.ResolvedPath), '') + '-' +
            LowerCase(IntToHex(Int64(HashText(Request)), 16)) + UNIT_FILE_EXT;
end;

function ReadBytes(const FileName: string): string;
var F: TMemoryStream;
begin
  Result := '';
  if not FileExists(FileName) then Exit;
  F := TMemoryStream.Create();
  try
    F.LoadFromFile(FileName);
    SetLength(Result, F.Size);
    if Length(Result) > 0 then F.ReadBuffer(Result[1], Length(Result));
  except
    on E: Exception do Result := '';
  end;
  F.Free();
end;

// Under another name first: a program that reads it meanwhile sees all or
// nothing. A folder that cannot be written to only costs time.
procedure WriteBytes(const FileName, Bytes: string);
var
  F: TMemoryStream;
  Temp: string;
begin
  Temp := FileName + '.' + IntToStr(GetProcessID()) + '.tmp';
  F := TMemoryStream.Create();
  try
    F.WriteBuffer(Bytes[1], Length(Bytes));
    F.SaveToFile(Temp);
    {$IFDEF WINDOWS}
    if FileExists(FileName) then DeleteFile(FileName);
    {$ENDIF}
    if not RenameFile(Temp, FileName) then DeleteFile(Temp);
  except
    on E: Exception do DeleteFile(Temp);
  end;
  F.Free();
end;

function TUnitCache.IsExporting(): Boolean;
begin
  Result := Exporting = Self;
end;

function TUnitCache.Fetch(const Import: TUnitImport; const Request: string): string;
var i: Int32;
begin
  if not IsExporting() then Exit(ReadBytes(FileNameOf(Import, Request)));
  for i := 0 to High(FExported) do
    if FExported[i].Request = Request then Exit(FExported[i].Bytes);
  Result := '';
end;

procedure TUnitCache.Store(const Import: TUnitImport; const Request, Bytes: string);
var n: Int32;
begin
  if not IsExporting() then
  begin
    WriteBytes(FileNameOf(Import, Request), Bytes);
    Exit;
  end;
  n := Length(FExported);
  SetLength(FExported, n + 1);
  FExported[n].Request := Request;
  FExported[n].Bytes   := Bytes;
end;

// Mark '': its name, with a number if another file has that
procedure TUnitCache.NoteSource(const Path, Mark: string);
var
  i, n: Int32;
  Name: string;
begin
  if (Path = '') or FSourceOf.Contains(Path) then Exit;
  Name := Mark;
  n := 1;
  while Name = '' do
  begin
    Name := ExportMark() + '/' + ExtractFileName(Path);
    if n > 1 then Name := ExportMark() + '/' + IntToStr(n) + '/' + ExtractFileName(Path);
    for i := 0 to High(FSources) do
      if FSources[i].Mark = Name then Name := '';
    Inc(n);
  end;
  n := Length(FSources);
  SetLength(FSources, n + 1);
  FSources[n].Path := Path;
  FSources[n].Mark := Name;
  FSourceOf[Path]  := n;
end;

procedure TUnitCache.NoteSources(ctx: TCompilerContext);
var
  i, k: Int32;
  Mark: string;
begin
  for i := 2 to High(ctx.Units) do
  begin
    Mark := '';
    if i <= ctx.PreludeUnits then Mark := ExportMark() + '%' + IntToStr(i);
    NoteSource(ctx.Units[i].Name, Mark);
    for k := 0 to High(ctx.Units[i].Included) do
      NoteSource(ctx.Units[i].Included[k], Mark);
  end;
end;

// Is it made from what is there now?
function TUnitCache.IsCurrent(ctx: TCompilerContext; const Import: TUnitImport; Data: TUnitData; const Request: string): Boolean;
var
  i: Int32;
  Folder: string;
  Other: TUnitData;
  Dep: ^TUnitDependency;
begin
  Result := False;
  if Data.Request <> Request then Exit;
  if Data.SourceHash <> HashText(LoadFileContents(Import.ResolvedPath)) then Exit;
  for i := 0 to High(Data.Included) do
  begin
    if not FileExists(Data.Included[i]) then Exit;
    if HashText(LoadFileContents(Data.Included[i])) <> Data.IncludedHash[i] then Exit;
  end;

  for i := 0 to High(Data.UnitPaths) do
    ctx.AddUnitPath(Import.ResolvedPath, Data.UnitPaths[i]);
  Folder := ExtractFileDir(Import.ResolvedPath);
  for i := 0 to High(Data.Imports) do
  begin
    Dep := @Data.Imports[i];
    if ctx.FindUnitFile(Dep^.Import.Path, Folder, Dep^.Import.UsesUnit or Dep^.Import.ByUses, Import.ResolvedPath) <> Dep^.Import.ResolvedPath then Exit;
    if Data.IsMember(Dep^.Import) then Continue;
    ctx.FCompilingStack.Add(Import.ResolvedPath);
    try
      Other := Ensure(ctx, Dep^.Import);
    finally
      ctx.FCompilingStack.Pop();
    end;
    if (Other = nil) or (Other.IfaceHash <> Dep^.IfaceHash) then Exit;
  end;
  Result := True;
end;

// The sources the refusal of the unit being made depends on: those of the units on their way
// to a file now, as it can be one that imports them, and what was refused
// before that they import
function TUnitCache.RefusalSources(): TStringArray;
var
  i, k: Int32;
  Known: SizeInt;
  Seen: TStringToIntDict;

  procedure Add(const Source: string);
  var n: Int32;
  begin
    if Seen.Contains(Source) or not FileExists(Source) then Exit;
    Seen[Source] := 1;
    n := Length(Result);
    SetLength(Result, n + 1);
    Result[n] := Source;
  end;

begin
  Result := nil;
  Seen := TStringToIntDict.Create(@HashStr);
  try
    for i := 0 to High(FBuilding) do
      Add(FBuilding[i]);
    for i := 0 to High(FTouched) do
    begin
      Add(FTouched[i]);
      if FRefused.Get(FTouched[i], Known) then
        for k := 0 to High(FUnits[Known].Included) do
          Add(FUnits[Known].Included[k]);
    end;
  finally
    Seen.Free();
  end;
end;

// What a Pascal file uses. (An Express file imports, and so gets a unit of its
// own.)
function TUnitCache.UsesOf(ctx: TCompilerContext; const Path: string): Int32;
var
  Known: SizeInt;
  Ext, Found: string;
  Names: TStringArray;
  i, n: Int32;
begin
  if FUsesOf.Get(Path, Known) then Exit(Known);
  Result := Length(FUses);
  SetLength(FUses, Result + 1);
  FUses[Result].Path := Path;
  FUsesOf[Path] := Result;

  Ext := LowerCase(ExtractFileExt(Path));
  if (Ext = '.xpr') or (Ext = UNIT_FILE_EXT) then Exit;
  try
    Names := UsedUnits(TokenizePascal(Path, LoadFileContents(Path), ctx.IncludeSearchPaths(), nil), ctx);
  except
    on E: Exception do Exit; // the compiler says what is wrong with it
  end;
  for i := 0 to High(Names) do
  begin
    Found := ctx.FindUnitFile(Names[i], ExtractFileDir(Path), True);
    if Found = '' then Continue;
    n := Length(FUses[Result].Units);
    SetLength(FUses[Result].Units, n + 1);
    FUses[Result].Units[n].Path         := Names[i];
    FUses[Result].Units[n].Alias        := XprCase(Names[i]);
    FUses[Result].Units[n].UsesUnit     := True;
    FUses[Result].Units[n].Key          := '#uses:' + XprCase(Names[i]);
    FUses[Result].Units[n].ResolvedPath := Found;
    FUses[Result].Units[n].InitSection  := -1;
  end;
end;

// The units that this one uses, directly or not, and that use it. In the order
// of their paths, so it is the same group for each of them. Just the unit when
// there are none.
function TUnitCache.FindGroup(ctx: TCompilerContext; const Import: TUnitImport): TUnitImportArray;
var
  Seen: TUnitImportArray;
  Index: TStringToIntDict;
  Back: array of Boolean;
  i, k, n: Int32;
  Changed: Boolean;
  Swap: TUnitImport;
begin
  SetLength(Result, 1);
  Result[0] := Import;
  if not Import.UsesUnit then Exit;

  Index := TStringToIntDict.Create(@HashStr);
  try
    SetLength(Seen, 1);
    Seen[0] := Import;
    Index[Import.ResolvedPath] := 0;
    i := 0;
    while i < Length(Seen) do
    begin
      n := UsesOf(ctx, Seen[i].ResolvedPath);
      for k := 0 to High(FUses[n].Units) do
        if not Index.Contains(FUses[n].Units[k].ResolvedPath) then
        begin
          Index[FUses[n].Units[k].ResolvedPath] := Length(Seen);
          Insert(FUses[n].Units[k], Seen, Length(Seen));
        end;
      Inc(i);
    end;

    SetLength(Back, Length(Seen));
    Back[0] := True;
    repeat
      Changed := False;
      for i := High(Seen) downto 1 do
      begin
        if Back[i] then Continue;
        n := UsesOf(ctx, Seen[i].ResolvedPath);
        for k := 0 to High(FUses[n].Units) do
          if Back[Index.GetDef(FUses[n].Units[k].ResolvedPath, 0)] then
          begin
            Back[i] := True;
            Changed := True;
            Break;
          end;
      end;
    until not Changed;
  finally
    Index.Free();
  end;

  for i := 1 to High(Seen) do
    if Back[i] then
    begin
      Seen[i].Settings := Import.Settings;
      Seen[i].Implicit := Import.Implicit;
      Insert(Seen[i], Result, Length(Result));
    end;
  for i := 1 to High(Result) do
    for k := i downto 1 do
      if Result[k].ResolvedPath < Result[k - 1].ResolvedPath then
      begin
        Swap          := Result[k];
        Result[k]     := Result[k - 1];
        Result[k - 1] := Swap;
      end;
end;

// The members of a group are there. What one of them declares shows through
// the others.
procedure Join(const Members: array of TUnitData);
var
  i, k: Int32;
  Hash: UInt64;
begin
  Hash := 0;
  for i := 0 to High(Members) do
    Hash := HashText(IntToStr(Int64(Members[i].IfaceHash)), Hash);
  for i := 0 to High(Members) do
  begin
    Members[i].IfaceHash := Hash;
    SetLength(Members[i].Members, Length(Members));
    for k := 0 to High(Members) do
      Members[i].Members[k] := Members[k];
  end;
end;

// The unit of an exported file, that it is named after. What it imports is
// known after this, by path and key.
function TUnitCache.OpenExported(ctx: TCompilerContext; const Import: TUnitImport): TUnitData;
var
  Bytes, Part: TByteReader;
  Saved: TImporter;
  i, k: Int32;
  Known: SizeInt;
  Hash: UInt64;
  Found: Boolean;
  Main: string;
  All: TUnitDataArray;
  Index: TStringToIntDict;

  procedure Fail(const Why: string);
  begin
    raise EExportedUnit.Create('cannot import `' + Import.ResolvedPath + '`: ' + Why);
  end;

begin
  Result := nil;
  Saved  := ReadFor;
  Index  := TStringToIntDict.Create(@HashStr);
  ReadFor.ctx       := ctx;
  ReadFor.Path      := Import.ResolvedPath;
  ReadFor.Alias     := Import.Alias;
  ReadFor.Namespace := Import.NS;
  if Import.Alias <> '' then ReadFor.Namespace := Import.Alias + '::';
  try
    try
      Bytes.Start(ReadBytes(Import.ResolvedPath));
      if Copy(Bytes.Data, 2, Length(EXPORT_FILE_MAGIC)) <> EXPORT_FILE_MAGIC then
        Fail('it is not an exported unit');
      Bytes.GetPart();
      if Bytes.Get() <> UNIT_FILE_VERSION then
        Fail('it was exported by another version of Express');
      ReadFor.Source := Bytes.GetPart();

      Hash := PreludeHash(ctx, True);
      Found := False;
      for i := 1 to Bytes.GetCount() do
        if not Found then
        begin
          Part.Start(Bytes.GetPart());
          Found := Part.GetHash() = Hash;
        end;
      if not Found then
        Fail('it was exported by another version of Express, on another platform, by a host that has other names, or only for the other language');

      Main := Part.GetStr();
      if Import.UsesUnit <> Main.StartsWith('#uses:') then
        Fail('a Pascal program can only name it with `uses`, and an Express program with `import`');
      if Import.UsesUnit and (Main <> Import.Key) then
        Fail('its name is `' + AliasOf(Main) + '`');

      SetLength(All, Part.GetCount());
      for i := 0 to High(All) do
      begin
        All[i] := ReadHead(Part.GetPart());
        if All[i] = nil then Fail('the file is damaged');
        SetLength(FUnits, Length(FUnits) + 1);
        FUnits[High(FUnits)] := All[i];
        Index[All[i].Request] := i;
        if All[i].Request = Main then
        begin
          Result := All[i];
          FKnown[Import.ResolvedPath + '|' + Import.Key] := High(FUnits);
        end
        // (one that is the same for each who imports the file can be there)
        else if not FKnown.Contains(Import.ResolvedPath + '|' + All[i].Request) then
          FKnown[Import.ResolvedPath + '|' + All[i].Request] := High(FUnits);
      end;
      if Result = nil then Damaged();

      for i := 0 to High(All) do
      begin
        if All[i].Members <> nil then Continue;
        if Length(All[i].Group) <= 1 then
        begin
          SetLength(All[i].Group, 1); // the import: see Ensure
          SetLength(All[i].Members, 1);
          All[i].Members[0] := All[i];
          Continue;
        end;
        SetLength(All[i].Members, Length(All[i].Group));
        for k := 0 to High(All[i].Group) do
        begin
          if not Index.Get(All[i].Group[k].Key, Known) then Damaged();
          All[i].Members[k] := All[Known];
        end;
        Join(All[i].Members);
      end;
    except
      on E: EExportedUnit do raise;
      on E: EUnitFile do Fail('the file is damaged');
    end;
  finally
    ReadFor := Saved;
    Index.Free();
  end;
end;

// The unit's file and those of its group, if they are there and up to date
function TUnitCache.Open(ctx: TCompilerContext; const Import: TUnitImport; const Request: string): TUnitData;
var
  Import2: TUnitImport;
  Imports: TUnitImportArray;
  Requests: TStringArray;
  i, k: Int32;
  OK: Boolean;
begin
  Result := ReadHead(Fetch(Import, Request));
  if Result = nil then Exit;
  SetLength(Result.Members, 1);
  Result.Members[0] := Result;
  if Length(Result.Group) <= 1 then
  begin
    SetLength(Result.Group, 1);
    Result.Group[0] := Import;
    if IsCurrent(ctx, Import, Result, Request) then Exit;
    Result.Free();
    Exit(nil);
  end;

  SetLength(Result.Members, Length(Result.Group));
  SetLength(Imports, Length(Result.Group));
  SetLength(Requests, Length(Result.Group));
  OK := True;
  for i := 0 to High(Result.Group) do
  begin
    Import2 := Result.Group[i];
    Import2.Alias    := AliasOf(Import2.Key);
    Import2.Settings := Import.Settings;
    Import2.Implicit := Import.Implicit;
    Imports[i]  := Import2;
    Requests[i] := RequestKey(ctx, Import2);
    if Import2.Key = Import.Key then
      Result.Members[i] := Result
    else
      Result.Members[i] := ReadHead(Fetch(Import2, Requests[i]));
    OK := OK and (Result.Members[i] <> nil) and (Result.Members[i].Stamp = Result.Stamp);
  end;
  for i := 0 to High(Result.Members) do
  begin
    if not OK then Break;
    // (not to ask for them again)
    FKnown[Requests[i]] := -1;
    OK := IsCurrent(ctx, Imports[i], Result.Members[i], Requests[i]);
  end;

  if not OK then
  begin
    for i := 0 to High(Result.Members) do
    begin
      // (it may be of another group now, or of none)
      if Requests[i] <> Request then FKnown.Remove(Requests[i]);
      if Result.Members[i] <> Result then Result.Members[i].Free();
    end;
    Result.Free();
    Exit(nil);
  end;

  Join(Result.Members);
  for i := 0 to High(Result.Members) do
  begin
    if Result.Members[i] = Result then Continue;
    k := Length(FUnits);
    SetLength(FUnits, k + 1);
    FUnits[k] := Result.Members[i];
    FKnown[Requests[i]] := k;
  end;
end;

// The unit's file, made or made again if need be. nil: it has to be compiled
// from source.
function TUnitCache.Ensure(ctx: TCompilerContext; const Import: TUnitImport): TUnitData;
var
  Request: string;
  Known: SizeInt;
  Outer, Files, Requests: TStringArray;
  Group: TUnitImportArray;
  i, OuterBuilding: Int32;
begin
  // (for the unit that is being built, and imports this one)
  SetLength(FTouched, Length(FTouched) + 1);
  FTouched[High(FTouched)] := Import.ResolvedPath;

  if ExportedFile(Import.ResolvedPath) <> '' then
  begin
    if IsExporting() then Refuse('it imports ' + Import.ResolvedPath + ', which has no source');
    if FKnown.Get(ExportedFile(Import.ResolvedPath) + '|' + Import.Key, Known) then
      Result := FUnits[Known]
    else
      Result := OpenExported(ctx, Import);
    if Length(Result.Group) = 1 then Result.Group[0] := Import;
    Exit;
  end;

  // whatever it is asked for with, what stood in the way still does
  if FRefused.Contains(Import.ResolvedPath) then Exit(nil);

  Request := RequestKey(ctx, Import);
  if FKnown.Get(Request, Known) then
  begin
    if Known < 0 then Exit(nil);
    if IsExporting() and not Import.UsesUnit and (FUnits[Known].Group[0].ResolvedPath <> Import.ResolvedPath) then
      Refuse('it imports two units named ' + Import.Path);
    Exit(FUnits[Known]);
  end;
  FKnown[Request] := -1; // also while it is made: units that import each other

  Result := Open(ctx, Import, Request);
  if Result = nil then
  begin
    Group := FindGroup(ctx, Import);
    SetLength(Requests, Length(Group));
    Outer         := FTouched;
    OuterBuilding := Length(FBuilding);
    FTouched      := nil;
    for i := 0 to High(Group) do
    begin
      Requests[i] := RequestKey(ctx, Group[i]);
      FKnown[Requests[i]] := -1;
      Insert(Group[i].ResolvedPath, FBuilding, Length(FBuilding));
    end;
    try
      try
        Files := OnBuild(ctx, Group[0], Group, Requests);
        Inc(Built, Length(Group));
      except
        on E: EUnitFile do
        begin
          SetLength(Files, Length(Group));
          for i := 0 to High(Group) do
            Files[i] := WriteRefusal(Requests[i], E.Message, Group[i].ResolvedPath, RefusalSources());
        end;
        // an error in the source: compiling it in its place says so
        on E: Exception do
        begin
          if IsExporting() then
            Note(E.Message)
          else
            Note(Import.ResolvedPath + ': ' + E.Message);
          Exit(nil);
        end;
      end;
    finally
      SetLength(FBuilding, OuterBuilding);
      for i := 0 to High(FTouched) do
        Insert(FTouched[i], Outer, Length(Outer));
      FTouched := Outer;
    end;
    for i := 0 to High(Group) do
      Store(Group[i], Requests[i], Files[i]);
    Result := Open(ctx, Import, Request);
    if Result = nil then Exit;
  end;

  SetLength(FUnits, Length(FUnits) + 1);
  FUnits[High(FUnits)] := Result;
  if Result.Refusal <> '' then
  begin
    Note(Import.ResolvedPath + ': ' + Result.Refusal);
    FRefused[Import.ResolvedPath] := High(FUnits);
    Exit(nil);
  end;
  FKnown[Request] := High(FUnits);
end;

// Are the units it was compiled with the ones the context has? The first
// import of a unit decides with what settings it is compiled. Other: the one
// that is not
function TUnitCache.Fits(ctx: TCompilerContext; Data: TUnitData; out Other: string): Boolean;
var
  i, m: Int32;
  Known: SizeInt;
  Unit_: TUnitData;
begin
  Other := '';
  if Data = nil then Exit(False);
  for m := 0 to High(Data.Members) do
  begin
    Unit_ := Data.Members[m];
    // (one of the group is compiled from source)
    Other := Data.Group[m].Path;
    if (Length(Data.Members) > 1) and ctx.UnitIDs.Contains(Data.Group[m].Key) then Exit(False);
    for i := 0 to High(Unit_.Imports) do
    begin
      if Data.IsMember(Unit_.Imports[i].Import) then Continue;
      if ctx.UnitIDs.Get(ctx.UnitKey(Unit_.Imports[i].Import.Key, Unit_.Imports[i].Import.ResolvedPath), Known) then
      begin
        Other := Unit_.Imports[i].Import.Path;
        if ctx.Units[Known].FileHash <> Unit_.Imports[i].IfaceHash then Exit(False);
      end
      else if not Fits(ctx, Ensure(ctx, Unit_.Imports[i].Import), Other) then
        Exit(False);
    end;
  end;
  Result := True;
end;

function TUnitCache.Load(ctx: TCompilerContext; const Import: TUnitImport; const DocPos: TDocPos): Int32;
var
  Data: TUnitData;
  i: Int32;
  Exported: Boolean;
  Other: string;
  Saved: TImporter;
begin
  Exported := ExportedFile(Import.ResolvedPath) <> '';
  if (FDirectory = '') and not Exported and not IsExporting() then Exit(0);

  // the program of OnBuild imports just the unit that is to be compiled, or
  // the first of a group
  if ctx.RecordUnits and (ctx.CurrentUnit = 1) then Exit(0);
  for i := 0 to High(ctx.LinkedUnits) do
    if ctx.LinkedUnits[i].Key = Import.Key then Exit(0);

  try
    Data := Ensure(ctx, Import);
    if Exported and not Fits(ctx, Data, Other) then
      raise EExportedUnit.Create('cannot import `' + Import.ResolvedPath + '`: it was exported with a `' + Other +
        '` of its own, and there is another one here. Import it before that.');
  except
    on E: EExportedUnit do ctx.RaiseException(E.Message, DocPos);
  end;
  if (Data <> nil) and not Fits(ctx, Data, Other) then
  begin
    Note(Import.ResolvedPath + ': it imports a unit that is there already, with other settings');
    Data := nil;
  end;
  if Data = nil then
  begin
    // a file needs one of everything it imports
    if ctx.RecordUnits then
      Refuse('it imports ' + Import.ResolvedPath + ', which has no file');
    Exit(0);
  end;
  Saved   := ReadFor;
  ReadFor := Data.Importer;
  try
    Result := ReadUnit(ctx, Data, Import);
  finally
    ReadFor := Saved;
  end;
  // the directives of who imports it were not known to it
  if Exported then ctx.Units[Result].EndSettings := Import.Settings;
  if not ctx.RecordUnits then Inc(Loaded, Length(Data.Members));
end;

// It is made as any unit file is, but the files stay in memory
function TUnitCache.ExportUnit(ctx: TCompilerContext; const Path: string; UsesUnit: Boolean): string;
var
  W: TByteWriter;
  Import: TUnitImport;
  Saved: TImporter;
  i: Int32;
begin
  Reset();
  Import := Default(TUnitImport);
  Import.Path         := ExtractFileName(Path);
  Import.UsesUnit     := UsesUnit;
  Import.Settings     := ctx.FSettings;
  Import.ResolvedPath := Path;
  Import.Implicit     := ctx.ImplicitFor(Path);
  Import.InitSection  := -1;
  if UsesUnit then
  begin
    Import.Path  := ChangeFileExt(Import.Path, '');
    Import.Alias := XprCase(Import.Path);
    Import.Key   := '#uses:' + Import.Alias;
  end else
  begin
    Import.Alias := ExportMark();
    Import.Key   := Import.Path + ':' + Import.Alias;
  end;

  Saved := ReadFor;
  ReadFor     := Default(TImporter);
  ReadFor.ctx := ctx;
  Exporting   := Self;
  try
    NoteSource(Path, ''); // first, so that it has its plain name (TImporter.Source)
    if Ensure(ctx, Import) = nil then Refuse(Problems[0]);
    W.Clear();
    W.PutHash(PreludeHash(ctx, True));
    W.PutStr(Import.Key);
    W.Put(Length(FExported));
    for i := 0 to High(FExported) do
      W.PutPart(FExported[i].Bytes);
    Result := W.Text();
  finally
    Exporting := nil;
    ReadFor   := Saved;
  end;
end;

procedure SaveExported(const FileName, Source: string; const Parts: TStringArray);
var
  W: TByteWriter;
  i: Int32;
begin
  W.Clear();
  W.PutStr(EXPORT_FILE_MAGIC);
  W.Put(UNIT_FILE_VERSION);
  W.PutStr(ExtractFileName(Source));
  W.Put(Length(Parts));
  for i := 0 to High(Parts) do
    W.PutPart(Parts[i]);
  ForceDirectories(ExtractFileDir(FileName));
  WriteBytes(FileName, W.Text());
  if ReadBytes(FileName) <> W.Text() then
    raise EUnitFile.Create('cannot write `' + FileName + '`');
end;

end.
