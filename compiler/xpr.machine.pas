unit xpr.Machine;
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
  From LLVM IR to machine code in the memory of this process, which can run it then.

  This is all that uses LLVM itself: its C API, in LLVM-C.dll. That is looked for when
  it is needed first, in $XPR_LLVM, in `llvm` next to this program, on the PATH and in
  LLVM_HOME, in that order.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types, xpr.Runtime;

const
  LLVM_HOME = 'C:\LLVM-23.1.7\bin';

type
  EMachineError = class(Exception);

  TPlace = record
    Start: PByte;
    Size: PtrUInt;
  end;
  TPlaces = array of TPlace;

  // A program with its code. It is there until it is freed.
  TNativeProgram = class(TProgram)
  private
    FEngine: Pointer;
    // where its code and data are
    FSpace, FNext, FBase: PByte;   // all, what is not used, where the current object file starts
    FSections: TPlaces;            // that are run, of the current one
    FTable: TPlace;                // of its functions, for Windows
    FTables: TPlaces;              // those it has
    function TakeMemory(Size: PtrUInt; const Name: string; IsCode: Boolean): Pointer;
    function FinishMemory(): Boolean;
    procedure FreeMemory();
    procedure Compile(const Code: TProgramCode; Level: Int32);
    procedure Link(const Links: TLinks);
  public
    // Code: of ProgramToLLVM. Level: 0..3, as clang's -O
    constructor Create(const Code: TProgramCode; Level: Int32 = 2);
    destructor Destroy; override;
  end;

implementation

uses
  Windows, dynlibs, Math;

const
  WINDOWS_X64 = 'x86_64-pc-windows-msvc';
  RELOC_PIC   = 2; // LLVMRelocPIC
  MODEL_SMALL = 3; // LLVMCodeModelSmall
  IS_FUNCTION = 5; // LLVMJITSymbolGenericFlagsExported or Callable

  // Of the code generator. A value that is only used after a fault can be in a stack
  // slot: another may not have it, where LLVM sees no way from there to the handler
  OWN_SLOTS = '-no-stack-slot-sharing';

type
  // LLVMOrcCSymbolMapPair
  PFixedSymbol = ^TFixedSymbol;
  TFixedSymbol = record
    Name: Pointer;
    Address: UInt64;
    Flags: UInt64;
  end;

  // The parts of LLVM's C API that are used, as they are declared in llvm-c/*.h
  TLLVM = record
    Lib: TLibHandle;
    InitTargetInfo, InitTarget, InitTargetMC, InitAsmPrinter, InitAsmParser: procedure(); cdecl;
    ContextCreate: function(): Pointer; cdecl;
    ContextDispose: procedure(Context: Pointer); cdecl;
    BufferOfText: function(Data: PChar; Length: PtrUInt; Name: PChar): Pointer; cdecl;
    DisposeBuffer: procedure(Buffer: Pointer); cdecl;
    ParseIR: function(Context, Buffer: Pointer; var Module: Pointer; var Message: PChar): Int32; cdecl;
    DisposeModule: procedure(Module: Pointer); cdecl;
    SetTarget: procedure(Module: Pointer; Triple: PChar); cdecl;
    TargetOf: function(Triple: PChar; var Target: Pointer; var Message: PChar): Int32; cdecl;
    HostCPU, HostFeatures: function(): PChar; cdecl;
    CreateMachine: function(Target: Pointer; Triple, CPU, Features: PChar; Level, Reloc, CodeModel: Int32): Pointer; cdecl;
    DisposeMachine: procedure(Machine: Pointer); cdecl;
    DataLayoutOf: function(Machine: Pointer): Pointer; cdecl;
    SetDataLayout: procedure(Module, Layout: Pointer); cdecl;
    DisposeLayout: procedure(Layout: Pointer); cdecl;
    CreatePassOptions: function(): Pointer; cdecl;
    ParseOptions: procedure(Count: Int32; List: PPChar; Overview: PChar); cdecl;
    DisposePassOptions: procedure(Options: Pointer); cdecl;
    RunPasses: function(Module: Pointer; Passes: PChar; Machine, Options: Pointer): Pointer; cdecl;
    ErrorMessage: function(Error: Pointer): PChar; cdecl;
    DisposeMessage, DisposeErrorMessage: procedure(Message: PChar); cdecl;
    // the JIT
    SharedContext: function(Context: Pointer): Pointer; cdecl;
    DisposeSharedContext: procedure(Shared: Pointer); cdecl;
    SharedModule: function(Module, Shared: Pointer): Pointer; cdecl;
    CreateEngineBuilder: function(): Pointer; cdecl;
    MachineBuilder: function(Machine: Pointer): Pointer; cdecl;
    SetMachineBuilder: procedure(Builder, Machine: Pointer); cdecl;
    SetLayerCreator: procedure(Builder, Creator, Context: Pointer); cdecl;
    CreateLayer: function(Session, Context, Create, Ending, TakeCode, TakeData, Finish, Release: Pointer): Pointer; cdecl;
    ObjectChanger: function(Engine: Pointer): Pointer; cdecl;
    SetChange: procedure(Changer, Change, Context: Pointer); cdecl;
    BufferStart: function(Buffer: Pointer): PByte; cdecl;
    CreateEngine: function(var Engine: Pointer; Builder: Pointer): Pointer; cdecl;
    DisposeEngine: function(Engine: Pointer): Pointer; cdecl;
    MainLibrary: function(Engine: Pointer): Pointer; cdecl;
    Intern: function(Engine: Pointer; Name: PChar): Pointer; cdecl;
    FixedSymbols: function(List: PFixedSymbol; Count: PtrUInt): Pointer; cdecl;
    Define: function(Lib, Symbols: Pointer): Pointer; cdecl;
    LibrarySymbols: function(var Generator: Pointer; FileName: PChar; Prefix: Int8; Filter, Context: Pointer): Pointer; cdecl;
    AddSymbols: procedure(Lib, Generator: Pointer); cdecl;
    AddModule: function(Engine, Lib, Module: Pointer): Pointer; cdecl;
    Lookup: function(Engine: Pointer; var Address: UInt64; Name: PChar): Pointer; cdecl;
  end;

var
  LLVM: TLLVM;

function LLVMPlaces(): TStringArray;
begin
  SetLength(Result, 5);
  Result[0] := SysUtils.GetEnvironmentVariable('XPR_LLVM');
  if Result[0] <> '' then Result[0] := IncludeTrailingPathDelimiter(Result[0]);
  Result[1] := ExtractFilePath(ParamStr(0)) + 'llvm\';
  Result[2] := ExtractFilePath(ParamStr(0)) + 'llvm\bin\';
  Result[3] := '';
  Result[4] := LLVM_HOME + '\';
end;

procedure LoadLLVM();
var
  Places: TStringArray;
  Options: array[0..1] of PChar;
  i: Int32;

  function Find(const Name: string): Pointer;
  begin
    Result := GetProcAddress(LLVM.Lib, Name);
    if Result = nil then
      raise EMachineError.Create('LLVM-C.dll has no `' + Name + '`: this needs LLVM 23');
  end;

begin
  if LLVM.Lib <> NilHandle then Exit;
  Places := LLVMPlaces();
  for i := 0 to High(Places) do
  begin
    if (i <> 3) and not FileExists(Places[i] + 'LLVM-C.dll') then Continue;
    LLVM.Lib := LoadLibrary(Places[i] + 'LLVM-C.dll');
    if LLVM.Lib <> NilHandle then Break;
  end;
  if LLVM.Lib = NilHandle then
    raise EMachineError.Create('Cannot find LLVM-C.dll. Set XPR_LLVM to the folder of LLVM 23 that has it');

  Pointer(LLVM.InitTargetInfo)       := Find('LLVMInitializeX86TargetInfo');
  Pointer(LLVM.InitTarget)           := Find('LLVMInitializeX86Target');
  Pointer(LLVM.InitTargetMC)         := Find('LLVMInitializeX86TargetMC');
  Pointer(LLVM.InitAsmPrinter)       := Find('LLVMInitializeX86AsmPrinter');
  Pointer(LLVM.InitAsmParser)        := Find('LLVMInitializeX86AsmParser');
  Pointer(LLVM.ContextCreate)        := Find('LLVMContextCreate');
  Pointer(LLVM.ContextDispose)       := Find('LLVMContextDispose');
  Pointer(LLVM.BufferOfText)         := Find('LLVMCreateMemoryBufferWithMemoryRangeCopy');
  Pointer(LLVM.DisposeBuffer)        := Find('LLVMDisposeMemoryBuffer');
  Pointer(LLVM.ParseIR)              := Find('LLVMParseIRInContext2');
  Pointer(LLVM.DisposeModule)        := Find('LLVMDisposeModule');
  Pointer(LLVM.SetTarget)            := Find('LLVMSetTarget');
  Pointer(LLVM.TargetOf)             := Find('LLVMGetTargetFromTriple');
  Pointer(LLVM.HostCPU)              := Find('LLVMGetHostCPUName');
  Pointer(LLVM.HostFeatures)         := Find('LLVMGetHostCPUFeatures');
  Pointer(LLVM.CreateMachine)        := Find('LLVMCreateTargetMachine');
  Pointer(LLVM.DisposeMachine)       := Find('LLVMDisposeTargetMachine');
  Pointer(LLVM.DataLayoutOf)         := Find('LLVMCreateTargetDataLayout');
  Pointer(LLVM.SetDataLayout)        := Find('LLVMSetModuleDataLayout');
  Pointer(LLVM.DisposeLayout)        := Find('LLVMDisposeTargetData');
  Pointer(LLVM.CreatePassOptions)    := Find('LLVMCreatePassBuilderOptions');
  Pointer(LLVM.ParseOptions)         := Find('LLVMParseCommandLineOptions');
  Pointer(LLVM.DisposePassOptions)   := Find('LLVMDisposePassBuilderOptions');
  Pointer(LLVM.RunPasses)            := Find('LLVMRunPasses');
  Pointer(LLVM.ErrorMessage)         := Find('LLVMGetErrorMessage');
  Pointer(LLVM.DisposeMessage)       := Find('LLVMDisposeMessage');
  Pointer(LLVM.DisposeErrorMessage)  := Find('LLVMDisposeErrorMessage');
  Pointer(LLVM.SharedContext)        := Find('LLVMOrcCreateNewThreadSafeContextFromLLVMContext');
  Pointer(LLVM.DisposeSharedContext) := Find('LLVMOrcDisposeThreadSafeContext');
  Pointer(LLVM.SharedModule)         := Find('LLVMOrcCreateNewThreadSafeModule');
  Pointer(LLVM.CreateEngineBuilder)  := Find('LLVMOrcCreateLLJITBuilder');
  Pointer(LLVM.MachineBuilder)       := Find('LLVMOrcJITTargetMachineBuilderCreateFromTargetMachine');
  Pointer(LLVM.SetMachineBuilder)    := Find('LLVMOrcLLJITBuilderSetJITTargetMachineBuilder');
  Pointer(LLVM.SetLayerCreator)      := Find('LLVMOrcLLJITBuilderSetObjectLinkingLayerCreator');
  Pointer(LLVM.CreateLayer)          := Find('LLVMOrcCreateRTDyldObjectLinkingLayerWithMCJITMemoryManagerLikeCallbacks');
  Pointer(LLVM.ObjectChanger)        := Find('LLVMOrcLLJITGetObjTransformLayer');
  Pointer(LLVM.SetChange)            := Find('LLVMOrcObjectTransformLayerSetTransform');
  Pointer(LLVM.BufferStart)          := Find('LLVMGetBufferStart');
  Pointer(LLVM.CreateEngine)         := Find('LLVMOrcCreateLLJIT');
  Pointer(LLVM.DisposeEngine)        := Find('LLVMOrcDisposeLLJIT');
  Pointer(LLVM.MainLibrary)          := Find('LLVMOrcLLJITGetMainJITDylib');
  Pointer(LLVM.Intern)               := Find('LLVMOrcLLJITMangleAndIntern');
  Pointer(LLVM.FixedSymbols)         := Find('LLVMOrcAbsoluteSymbols');
  Pointer(LLVM.Define)               := Find('LLVMOrcJITDylibDefine');
  Pointer(LLVM.LibrarySymbols)       := Find('LLVMOrcCreateDynamicLibrarySearchGeneratorForPath');
  Pointer(LLVM.AddSymbols)           := Find('LLVMOrcJITDylibAddGenerator');
  Pointer(LLVM.AddModule)            := Find('LLVMOrcLLJITAddLLVMIRModule');
  Pointer(LLVM.Lookup)               := Find('LLVMOrcLLJITLookup');

  LLVM.InitTargetInfo();
  LLVM.InitTarget();
  LLVM.InitTargetMC();
  LLVM.InitAsmPrinter();
  LLVM.InitAsmParser();
  Options[0] := PChar('xprc');
  Options[1] := PChar(OWN_SLOTS);
  LLVM.ParseOptions(2, @Options[0], nil);
end;

// ---- modules ----------------------------------------------------------------

procedure Refuse(const What: string; Message: PChar);
var Text: string;
begin
  Text := What;
  if Message <> nil then
  begin
    Text := Text + ': ' + string(Message);
    LLVM.DisposeMessage(Message);
  end;
  raise EMachineError.Create(Text);
end;

procedure CheckError(Error: Pointer);
var
  Message: PChar;
  Text: string;
begin
  if Error = nil then Exit;
  Message := LLVM.ErrorMessage(Error); // it frees the error
  Text    := string(Message);
  LLVM.DisposeErrorMessage(Message);
  raise EMachineError.Create('LLVM: ' + Text);
end;

function ReadModule(Context: Pointer; const Text: string): Pointer;
var
  Buffer: Pointer;
  Message: PChar;
  Name: string;
  Bad: Boolean;
begin
  Name    := 'program';
  Result  := nil;
  Message := nil;
  Buffer  := LLVM.BufferOfText(PChar(Text), Length(Text), PChar(Name));
  Bad     := LLVM.ParseIR(Context, Buffer, Result, Message) <> 0;
  LLVM.DisposeBuffer(Buffer);
  if Bad then Refuse('LLVM does not take the IR of this program', Message);
end;

function JoinedText(const Pieces: TStringArray): string;
var
  i: Int32;
  Total, n: SizeInt;
begin
  Total := 0;
  for i := 0 to High(Pieces) do Inc(Total, Length(Pieces[i]));
  SetLength(Result, Total);
  n := 1;
  for i := 0 to High(Pieces) do
    if Pieces[i] <> '' then
    begin
      Move(Pieces[i][1], Result[n], Length(Pieces[i]));
      Inc(n, Length(Pieces[i]));
    end;
end;

// ---- the memory of a program ----

// LLVM asks here for the memory of each section of an object file. All of them have to
// be near each other, and Windows is told where the functions are: without that it
// finds no handler for a fault.

const
  SPACE = Int64($7FFF0000); // reserved, code reaches no further than 2 GB. It takes no memory

function RtlAddFunctionTable(Table: Pointer; Count: UInt32; Base: PtrUInt): ByteBool; stdcall; external 'kernel32.dll';
function RtlDeleteFunctionTable(Table: Pointer): ByteBool; stdcall; external 'kernel32.dll';

function TNativeProgram.TakeMemory(Size: PtrUInt; const Name: string; IsCode: Boolean): Pointer;
var Place: TPlace;
begin
  if FSpace = nil then
  begin
    FSpace := VirtualAlloc(nil, SPACE, MEM_RESERVE, PAGE_READWRITE);
    FNext  := FSpace;
  end;
  if (FSpace = nil) or (Int64(Size) > SPACE - (FNext - FSpace) - 4096) then Exit(nil);
  if FBase = nil then FBase := FNext;
  Place.Start := FNext;
  Place.Size  := Size;
  FNext  := FNext + ((Int64(Size) + 4096) and not Int64(4095));
  Result := VirtualAlloc(Place.Start, Size + 1, MEM_COMMIT, PAGE_READWRITE);
  if Name = '.pdata' then FTable := Place;
  // .xdata has a jump to the routine that reads it
  if IsCode or (Name = '.xdata') then
  begin
    SetLength(FSections, Length(FSections) + 1);
    FSections[High(FSections)] := Place;
  end;
end;

// The object file is in its place
function TNativeProgram.FinishMemory(): Boolean;
var
  i: Int32;
  Old: DWORD;
  Count: Int64;
  Entry: PUInt32;
begin
  Result := True;
  for i := 0 to High(FSections) do
    if not VirtualProtect(FSections[i].Start, FSections[i].Size + 1, PAGE_EXECUTE_READ, @Old) then Result := False;
  // [start, end, unwind information] of each function, as distances. What is behind
  // the last one is not theirs
  Count := 0;
  Entry := PUInt32(FTable.Start);
  if Entry <> nil then
    while (Int64(FTable.Size) >= (Count + 1) * 12) and ((Entry + 1)^ > Entry^) do
    begin
      Inc(Count);
      Entry := Entry + 3;
    end;
  if Count > 0 then
  begin
    if not RtlAddFunctionTable(FTable.Start, Count, PtrUInt(FBase)) then Result := False;
    SetLength(FTables, Length(FTables) + 1);
    FTables[High(FTables)] := FTable;
  end;
  FTable.Start := nil;
  FBase        := nil;
  SetLength(FSections, 0);
end;

procedure TNativeProgram.FreeMemory();
var i: Int32;
begin
  for i := 0 to High(FTables) do RtlDeleteFunctionTable(FTables[i].Start);
  SetLength(FTables, 0);
  if FSpace <> nil then VirtualFree(FSpace, 0, MEM_RELEASE);
  FSpace := nil;
end;

function TakeCode(Data: Pointer; Size: PtrUInt; Alignment, ID: UInt32; Name: PChar): Pointer; cdecl;
begin
  Result := TNativeProgram(Data).TakeMemory(Size, string(Name), True);
end;

function TakeData(Data: Pointer; Size: PtrUInt; Alignment, ID: UInt32; Name: PChar; ReadOnly: Int32): Pointer; cdecl;
begin
  Result := TNativeProgram(Data).TakeMemory(Size, string(Name), False);
end;

function FinishCode(Data: Pointer; Message: Pointer): Int32; cdecl;
begin
  Result := Ord(not TNativeProgram(Data).FinishMemory());
end;

function SameMemory(Data: Pointer): Pointer; cdecl;
begin
  Result := Data;
end;

procedure KeepMemory(Data: Pointer); cdecl;
begin
end;

function CreateLayer(Data, Session: Pointer; Triple: PChar): Pointer; cdecl;
begin
  Result := LLVM.CreateLayer(Session, Data, @SameMemory, @KeepMemory, @TakeCode, @TakeData, @FinishCode, @KeepMemory);
end;

// The constants that code reads from memory have names that all object files share,
// such as `__real@3ff0000000000000`. The layer above takes that for something that it
// has to find elsewhere. There is only one object file: they are made its own.
function OwnConstants(Data: Pointer; Buffer: PPointer): Pointer; cdecl;
const
  SYMBOL   = 18; // bytes of one: name 8, value 4, section 2, type 2, class 1, how many more belong to it 1
  EXTERN   = 2;
  PRIVATE_ = 3;
var
  Start, At, Name: PByte;
  Count, i: Int64;
begin
  Result := nil;
  Start  := LLVM.BufferStart(Buffer^);
  At     := Start + PUInt32(Start + 8)^;
  Count  := PUInt32(Start + 12)^;
  i      := 0;
  while i < Count do
  begin
    Name := At;
    if PUInt32(At)^ = 0 then Name := Start + PUInt32(Start + 8)^ + Count * SYMBOL + PUInt32(At + 4)^;
    // __xmm@, __ymm@, __zmm@, __real@
    if ((At + 16)^ = EXTERN) and (Name^ = Ord('_')) and ((Name + 1)^ = Ord('_')) and
       (((Name + 5)^ = Ord('@')) or ((Name + 6)^ = Ord('@'))) then (At + 16)^ := PRIVATE_;
    i  := i + 1 + (At + 17)^;
    At := At + SYMBOL * (1 + (At + 17)^);
  end;
end;

constructor TNativeProgram.Create(const Code: TProgramCode; Level: Int32);
var
  Table: UInt64;
  Mask: TFPUExceptionMask;
begin
  Mask := SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  try
    // LLVM computes with constants, also such as Sqrt(-1)
    Compile(Code, Level);
    Table := 0;
    CheckError(LLVM.Lookup(FEngine, Table, 'xm_program')); // makes the machine code
  finally
    SetExceptionMask(Mask);
  end;
  inherited Create(PProgramTable(PtrUInt(Table)), Code);
end;

destructor TNativeProgram.Destroy;
begin
  inherited; // it still runs code of the program
  if FEngine <> nil then CheckError(LLVM.DisposeEngine(FEngine));
  FreeMemory();
end;

// Tells LLVM where everything is that the program does not have itself
procedure TNativeProgram.Link(const Links: TLinks);
const
  // for what LLVM calls of its own accord. ucrtbase: to copy memory, for a
  // remainder, and the handler of faults. ntdll: what touches the pages of a large frame
  LIBRARIES: array[0..1] of string = ('ucrtbase.dll', 'ntdll.dll');
var
  Lib, Symbols: Pointer;
  Known: array of TFixedSymbol;
  i, n: Int32;
begin
  Lib := LLVM.MainLibrary(FEngine);
  SetLength(Known, Length(Links));
  n := 0;
  for i := 0 to High(Links) do
    if Links[i].Address <> nil then
    begin
      Known[n].Name    := LLVM.Intern(FEngine, PChar(Links[i].Name()));
      Known[n].Address := PtrUInt(Links[i].Address);
      Known[n].Flags   := IS_FUNCTION;
      Inc(n);
    end;
  CheckError(LLVM.Define(Lib, LLVM.FixedSymbols(@Known[0], n)));
  for i := 0 to High(LIBRARIES) do
  begin
    Symbols := nil;
    CheckError(LLVM.LibrarySymbols(Symbols, PChar(LIBRARIES[i]), 0, nil, nil));
    LLVM.AddSymbols(Lib, Symbols);
  end;
end;

procedure TNativeProgram.Compile(const Code: TProgramCode; Level: Int32);
var
  Context, Module, Target, Machine, Layout, Options, Builder, Shared: Pointer;
  Message, CPU, Features: PChar;
begin
  LoadLLVM();
  Context := LLVM.ContextCreate();
  Module  := ReadModule(Context, JoinedText(Code.Text));
  LLVM.SetTarget(Module, WINDOWS_X64);

  Target  := nil;
  Message := nil;
  if LLVM.TargetOf(WINDOWS_X64, Target, Message) <> 0 then Refuse('LLVM', Message);
  CPU      := LLVM.HostCPU();
  Features := LLVM.HostFeatures();
  Machine  := LLVM.CreateMachine(Target, WINDOWS_X64, CPU, Features, Level, RELOC_PIC, MODEL_SMALL);
  LLVM.DisposeMessage(CPU);
  LLVM.DisposeMessage(Features);

  Layout := LLVM.DataLayoutOf(Machine);
  LLVM.SetDataLayout(Module, Layout);
  LLVM.DisposeLayout(Layout);

  Options := LLVM.CreatePassOptions();
  CheckError(LLVM.RunPasses(Module, PChar('default<O' + IntToStr(Level) + '>'), Machine, Options));
  LLVM.DisposePassOptions(Options);

  Builder := LLVM.CreateEngineBuilder();
  LLVM.SetMachineBuilder(Builder, LLVM.MachineBuilder(Machine)); // the machine is its, now
  LLVM.SetLayerCreator(Builder, @CreateLayer, Pointer(Self));
  CheckError(LLVM.CreateEngine(FEngine, Builder));
  LLVM.SetChange(LLVM.ObjectChanger(FEngine), @OwnConstants, nil);
  Link(Code.Links);
  Shared := LLVM.SharedContext(Context);
  CheckError(LLVM.AddModule(FEngine, LLVM.MainLibrary(FEngine), LLVM.SharedModule(Module, Shared)));
  LLVM.DisposeSharedContext(Shared); // the module has it
end;

end.
