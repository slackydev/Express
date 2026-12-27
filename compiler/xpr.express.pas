unit xpr.Express;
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
{$I header.inc}

interface

uses
  SysUtils, Classes, Variants,
  xpr.Types,
  xpr.Errors,
  xpr.Dictionary,
  xpr.Tokenizer,
  xpr.CompilerContext,
  xpr.Vartypes,
  xpr.BytecodeEmitter,
  xpr.Objects,
  xpr.Interpreter,
  xpr.Intermediate,
  xpr.Bytecode,
  xpr.PascalTokenizer,
  xpr.UnitFile;

type
  EExpressLanguage = (xlExpress, xlPascal);

  EExpressError = class(Exception)
  public
    ErrorType: EExceptionType;
    DocPos: TDocPos;
    StackTrace: string;
  end;

  TExpress = class;

  // One host binding, kept so it can be applied again to a fresh context.
  EBindingKind = (bkVarValue, bkVarPointer, bkFunction);
  TExpressBinding = record
    Kind: EBindingKind;
    Name: string;
    Value: Variant;
    Ptr: Pointer;
    Typ: XType;
    Params: XTypeArray;
    PassBy: TPassArgsBy;
  end;

  TExpressBinder = class(TObject)
  private
    FExpress: TExpress;
    FBindings: array of TExpressBinding;
    constructor Create(AExpress: TExpress);
    procedure Apply(const B: TExpressBinding);
    procedure Replay(OldContext: TCompilerContext);
    procedure ApplyValueVars;
    function Signature(): string;
  public
    function AddVar(const AName: string; const AValue: Variant): TExpressBinder;
    function AddVar(const AName: string; APointer: Pointer; AType: XType): TExpressBinder; overload; // External var

    function AddFunction(const AName: string; AFunc: Pointer;
                         const AParams: XTypeArray; AReturnType: XType = nil;
                         const APassBy: TPassArgsBy = nil): TExpressBinder;
  end;

  TExpress = class(TObject)
  private
    FContext: TCompilerContext;
    FEmitter: TBytecodeEmitter;
    FInterpreter: TInterpreter;
    FIsCompiled: Boolean;
    FBinder: TExpressBinder;
    FSystemImported: Boolean;
    FContextUsed: Boolean;   // a compile has already gone into FContext
    FIntermediate: TIntermediateCode;
    FBytecode: TBytecode;
    FTree: XTree_Node;
    FUnitCache: TUnitCache;  // precompiled units, nil: compile from source
    FOwnsUnitCache: Boolean;
    FLanguage: EExpressLanguage;
    FOnOutput: TOutputEvent;
    FOnRuntimeError: TRuntimeErrorEvent;
    FHostSources: THostSources;
    FHostNatives: THostNatives;
    FPascalHost: TPascalHost;

    // --- Statistics ---
    FParseTimeMs: Double;
    FASTCompileTimeMs: Double;
    FBytecodeEmitTimeMs: Double;
    FCompileMemUsed: Double;
    FRunMemorySpilled: SizeInt;
    FJitMemoryUsed: SizeInt;
    
    procedure EnsureSystemImported;
    function GetVarInfo(const AName: string; out Ptr: Pointer; out Typ: EExpressBaseType): Boolean;
    function XprTypeFromVariant(const AValue: Variant): XType;
    procedure EndThreads;
    procedure ReleaseRunState;
    procedure ClearCompilation;
    procedure CacheTypes;
    procedure RenewContext;
    procedure SetUnitCacheDir(const Value: string);
    function GetUnitCacheDir: string;
    procedure StartContext(const ACode, ASourceName: string; ALanguage: EExpressLanguage);
    procedure HoldDiagnostic(const Diag: TDiagnostic);
    function BuildUnit(ctx: TCompilerContext; const Import: TUnitImport; const Group: TUnitImportArray; const Requests: TStringArray): TStringArray;

  public
    constructor Create;
    destructor Destroy; override;

    // Pascal source of the host's own: types, routines and variables that every
    // Pascal program has, compiled in front of it in the order they were added.
    // Name is what positions in it say. AddNative gives such source, by name, a
    // routine (called as those of Bind.AddFunction) or a variable: it declares
    // them with a header and `external '!host' name 'X'`.
    procedure AddSource(const Name, Text: string);
    procedure AddNative(const Name: string; Addr: Pointer);
    procedure ClearSources;

    // A new object of a class the compiled program has, its fields zero and
    // no constructor called: what a native returns as its result
    function NewObject(const AClass: string): Pointer;

    // What the host adds to the directives of Pascal programs (xpr.PascalTokenizer),
    // used once it gives sources. It stays the host's to free.
    property PascalHost: TPascalHost read FPascalHost write FPascalHost;

    property Context: TCompilerContext read FContext;
    property Bind: TExpressBinder read FBinder;

    // Where compiled units are kept, so that the next compile that imports
    // them need not compile them (xpr.unitfile). '', the default: nowhere.
    property UnitCacheDir: string read GetUnitCacheDir write SetUnitCacheDir;
    property UnitCache: TUnitCache read FUnitCache;

    procedure Compile(const ACode: string; const ASourceName: string = '__main__'; ALanguage: EExpressLanguage = xlExpress);
    procedure CompileFile(const AFileName: string);

    // Only as far as what the backends start from: IR has it then. For a backend
    // other than the VM (backends/native_x64); there is nothing to Run.
    procedure CompileToIR(const ACode: string; const ASourceName: string = '__main__'; ALanguage: EExpressLanguage = xlExpress);
    procedure CompileFileToIR(const AFileName: string);

    function ExportUnit(const FileName, Dir: string): string;
    function CompileTime: Double;
    procedure Run(FromPosition: PtrUInt = 0);

    // From another thread: the program stops as soon as it can, releasing what it
    // holds, and Run returns. Its finally blocks do not run, no error is reported.
    procedure Stop();

    // Also from another thread. The script waits from its next jump back on (a
    // loop's next round), so not inside a native, a Sleep say, or in a loop
    // that {$jit max} compiled and that calls nothing. Call works meanwhile.
    // Threads the script has started go on.
    procedure Pause();
    procedure Resume();
    function  IsPaused(): Boolean;

    // Where output and unhandled errors go, from the next Run or SetupVM on
    // (see xpr.errors). Without one: to stdout.
    property OnOutput: TOutputEvent read FOnOutput write FOnOutput;
    property OnRuntimeError: TRuntimeErrorEvent read FOnRuntimeError write FOnRuntimeError;

    function RunCode(const ACode: string; const ASourceName: string = '__main__'; ALanguage: EExpressLanguage = xlExpress): Variant;
    function RunFile(const AFileName: string): Variant;
    procedure SetupVM();

    function GetType(const ABaseType: EExpressBaseType): XType;
    function GetType(const AName: string): XType;
    function GetVar(const AName: string): Variant;
    function GetMethod(const AName: string): PtrInt;

    function Call(FunctionName: string; Args: array of Pointer): Boolean;

    // --- Diagnostic Properties ---
    property ParseTimeMs: Double read FParseTimeMs;
    property ASTCompileTimeMs: Double read FASTCompileTimeMs;
    property BytecodeEmitTimeMs: Double read FBytecodeEmitTimeMs;
    property TotalCompileTimeMs: Double read CompileTime;
    property CompileMemoryUsedMB: Double read FCompileMemUsed;
    property MemorySpilled: SizeInt read FRunMemorySpilled; // without the JIT's own:
    property JitMemoryUsed: SizeInt read FJitMemoryUsed;    // kept with the code until the script is freed
    property AST: XTree_Node read FTree;
    property IR: TIntermediateCode read FIntermediate;
    property BC: TBytecode read FEmitter.Bytecode;
    property VM: TInterpreter read FInterpreter;
  end;

var
  xBool: XType;
  xNativeInt: XType;
  xInt8, xInt16, xInt32, xInt64: XType;
  xUInt8, xUInt16, xUInt32, xUInt64: XType;
  xSingle, xDouble: XType;
  xString, xUString: XType;
  xChar, xUChar: XType;
  xPointer: XType;

type
  // A value of the script's type `procedure of object`, as it lies in memory
  PExpressMethod = ^TExpressMethod;
  TExpressMethod = record
    Entry: PtrInt;             // 0 for nil
    Count: SizeInt;            // of Bound
    Bound: array of Pointer;   // the variables that it was made with
    Owner: Pointer;            // the object that has them, if it is one
  end;

  // Runs routines of a program that is running (or has run) on a stack of its
  // own: for threads of the host, and for what the host calls while the
  // program waits for it. One runner is for one thread at a time.
  TExpressRunner = class
  private
    FOwner: TExpress;
    FInterpreter: TInterpreter;
  public
    constructor Create(AOwner: TExpress);
    destructor Destroy; override;
    // Args are the addresses of the arguments, with that of the result in front
    // if there is one. False when it raised or was stopped: OnRuntimeError was told.
    function Call(const Method: TExpressMethod; const Args: array of Pointer): Boolean;
    procedure Stop();          // from another thread
    procedure SetOnRuntimeError(Event: TRuntimeErrorEvent);
  end;

implementation

uses
  xpr.Parser,

  xpr.PascalParser,    
  xpr.Import.System,
  xpr.Utils,
  xpr.Cycles,
  xpr.FFI,
  xpr.Tree;

// --- TExpressBinder Implementation ---

constructor TExpressBinder.Create(AExpress: TExpress);
begin
  FExpress := AExpress;
end;

procedure TExpressBinder.Apply(const B: TExpressBinding);
var
  xprType: XType;
begin
  case B.Kind of
    bkVarValue:
      begin
        xprType := FExpress.XprTypeFromVariant(B.Value);
        if xprType = nil then
          raise EExpressError.CreateFmt('Unsupported variant type for variable "%s"', [B.Name]);
        FExpress.Context.AddVar(B.Value, B.Name, xprType);
      end;
    bkVarPointer:
      FExpress.Context.AddExternalVar(B.Ptr, B.Name, B.Typ);
    bkFunction:
      if B.Typ = nil then
        FExpress.Context.AddExternalFunc(TExternalProc(B.Ptr), B.Name, B.Params, B.PassBy, nil)
      else
        FExpress.Context.AddExternalFunc(TExternalFunc(B.Ptr), B.Name, B.Params, B.PassBy, B.Typ);
  end;
end;

// Apply every binding again to the (new) current context. A base type
// (Int, String, ...) belonged to the old context, which is about to be
// freed: use the new context's own instance of it.
procedure TExpressBinder.Replay(OldContext: TCompilerContext);

  function Remap(T: XType): XType;
  begin
    Result := T;
    if (T <> nil) and (OldContext <> nil) and
       (T = OldContext.GetType(T.BaseType)) then
      Result := FExpress.Context.GetType(T.BaseType);
  end;

var
  i, j: Int32;
begin
  for i := 0 to High(FBindings) do
  begin
    FBindings[i].Typ := Remap(FBindings[i].Typ);
    for j := 0 to High(FBindings[i].Params) do
      FBindings[i].Params[j] := Remap(FBindings[i].Params[j]);
    if FBindings[i].Kind <> bkVarValue then
      Apply(FBindings[i]);
  end;
end;

// Variables bound with a value: declared and set at the start of each compile.
procedure TExpressBinder.ApplyValueVars;
var i: Int32;
begin
  for i := 0 to High(FBindings) do
    if FBindings[i].Kind = bkVarValue then
      Apply(FBindings[i]);
end;

// The names and types that are bound: what compiled units depend on
function TExpressBinder.Signature(): string;
var
  i, j: Int32;
  T: XType;

  function TypeName(Typ: XType): string;
  begin
    if Typ = nil then Exit('nil');
    Result := Typ.Hash();
  end;

begin
  Result := '';
  for i := 0 to High(FBindings) do
  begin
    T := FBindings[i].Typ;
    if FBindings[i].Kind = bkVarValue then
      T := FExpress.XprTypeFromVariant(FBindings[i].Value);
    Result += FBindings[i].Name + ':' + IntToStr(Ord(FBindings[i].Kind)) + ':' + TypeName(T) + '(';
    for j := 0 to High(FBindings[i].Params) do
      Result += IntToStr(Ord(FBindings[i].PassBy[j])) + TypeName(FBindings[i].Params[j]) + ',';
    Result += ')';
  end;
end;

function TExpressBinder.AddVar(const AName: string; const AValue: Variant): TExpressBinder;
var
  B: TExpressBinding;
begin
  B := Default(TExpressBinding);
  B.Kind  := bkVarValue;
  B.Name  := AName;
  B.Value := AValue;
  // checked now, applied at Compile: it sets its value with code, and
  // Compile starts from empty code
  if FExpress.XprTypeFromVariant(AValue) = nil then
    raise EExpressError.CreateFmt('Unsupported variant type for variable "%s"', [AName]);
  SetLength(FBindings, Length(FBindings)+1);
  FBindings[High(FBindings)] := B;
  Result := Self;
end;

function TExpressBinder.AddVar(const AName: string; APointer: Pointer; AType: XType): TExpressBinder;
var
  B: TExpressBinding;
begin
  B := Default(TExpressBinding);
  B.Kind := bkVarPointer;
  B.Name := AName;
  B.Ptr  := APointer;
  B.Typ  := AType;
  Apply(B);
  SetLength(FBindings, Length(FBindings)+1);
  FBindings[High(FBindings)] := B;
  Result := Self;
end;

function TExpressBinder.AddFunction(const AName: string; AFunc: Pointer;
                                     const AParams: XTypeArray; AReturnType: XType;
                                     const APassBy: TPassArgsBy): TExpressBinder;
var
  i: Int32;
  B: TExpressBinding;
begin
  B := Default(TExpressBinding);
  B.Kind   := bkFunction;
  B.Name   := AName;
  B.Ptr    := AFunc;
  B.Typ    := AReturnType;
  B.Params := System.Copy(AParams);
  if Length(APassBy) = 0 then
  begin
    SetLength(B.PassBy, Length(AParams));
    for i := 0 to High(B.PassBy) do
      B.PassBy[i] := pbCopy;
  end else
    B.PassBy := System.Copy(APassBy);

  Apply(B);
  SetLength(FBindings, Length(FBindings)+1);
  FBindings[High(FBindings)] := B;
  Result := Self;
end;

// --- TExpress Implementation ---

constructor TExpress.Create;
begin
  inherited;
  FContext := TCompilerContext.Create();
  FBinder := TExpressBinder.Create(Self);
  FHostNatives := THostNatives.Create(@HashStr);
  FIsCompiled := False;
  FSystemImported := False;
  CacheTypes;
end;

procedure TExpress.CacheTypes;
begin
  // cache simple types
  xBool := FContext.GetType(xtBool);

  xNativeInt := FContext.GetType(xtInt);
  xInt8   := FContext.GetType(xtInt8);
  xInt16  := FContext.GetType(xtInt16);
  xInt32  := FContext.GetType(xtInt32);
  xInt64  := FContext.GetType(xtInt64);
  xUInt8  := FContext.GetType(xtUInt8);
  xUInt16 := FContext.GetType(xtUInt16);
  xUInt32 := FContext.GetType(xtUInt32);
  xUInt64 := FContext.GetType(xtUInt64);

  xSingle := FContext.GetType(xtSingle);
  xDouble := FContext.GetType(xtDouble);

  xString  := FContext.GetType(xtString);
  xUString := FContext.GetType(xtUnicodeString);
  xChar    := FContext.GetType(xtAnsiChar);
  xUChar   := FContext.GetType(xtUnicodeChar);
  xPointer := FContext.GetType(xtPointer);
end;

destructor TExpress.Destroy;
begin
  // while its class is still there
  ReleaseRunState();

  FBinder.Free;
  FContext.Free;
  if FOwnsUnitCache then FUnitCache.Free;

  // no data, no free - inidactes compile failure
  if Length(FInterpreter.Data) <> 0 then
    FInterpreter.Free(FEmitter.Bytecode);

  FEmitter := Default(TBytecodeEmitter);  // force-finalize internal arrays
  FTree := nil;  // owned by context, already freed
  inherited;
end;

// The threads of the script run on its bytecode and its globals: before those
// go, they are stopped as by Stop, and waited for. One that is in native code
// ends when that returns.
procedure TExpress.EndThreads;
begin
  while StopThreads(FInterpreter) do
  begin
    {$IFNDEF EXPRESS}
    // it may wait for the main thread, to write something say
    if GetCurrentThreadId() = MainThreadID then CheckSynchronize();
    {$ENDIF}
    Sleep(1);
  end;
end;

// Drop what the previous run left behind before a new interpreter replaces
// it. The JIT blocks stay: the bytecode's bcJIT ops still point at them, and
// a re-run of the same script uses them. The native pointers to functions with
// a calling convention go: they run on that interpreter's globals.
procedure TExpress.ReleaseRunState;
begin
  EndThreads();
  XprFreeSharedCallbacks(@FEmitter.Bytecode);
  if FInterpreter.CurrentException <> nil then
  begin
    FInterpreter.ReleaseException(FInterpreter.CurrentException);
    FInterpreter.CurrentException := nil;
  end;
end;

procedure TExpress.ClearCompilation;
var i: Int32;
begin
  EndThreads();
  XprFreeSharedCallbacks(@FEmitter.Bytecode);

  // the old bytecode goes away here, so its JIT blocks go with it
  if Length(FInterpreter.Data) <> 0 then
    FInterpreter.Free(FEmitter.Bytecode);

  // the VMTs belong to the old bytecode; Init below would drop the list
  for i := 0 to FContext.Intermediate.ClassVMTs.High do
    FContext.Intermediate.ClassVMTs.Data[i].Free;
  FContext.Intermediate.CycleHeap.Free;
  FContext.Intermediate.CycleHeap := nil;

  FContext.Intermediate.Init();
  FContext.DelayedNodes := [];
  FContext.SpareNodes := nil;
  FContext.SpareTo := -1;
  FEmitter := Default(TBytecodeEmitter);
  FInterpreter := Default(TInterpreter);

  FIsCompiled := False;
end;

// A compile leaves its declarations, its imports and the system library's
// code addresses in the context. The next compile needs a clean one, with
// the host's bindings and search paths carried over.
procedure TExpress.RenewContext;
var
  Old: TCompilerContext;
  Paths: XStringList;
  i: Int32;
begin
  Old   := FContext;
  Paths.Init(Old.LibrarySearchPaths.RawOfManaged());
  FContext := TCompilerContext.Create();
  // EnsureSystemImported adds 'system' again
  for i := 0 to Paths.High do
    if Paths.Data[i] <> 'system' then
      FContext.LibrarySearchPaths.Add(Paths.Data[i]);
  FContext.ImplicitUnit := Old.ImplicitUnit;
  FContext.OnDiagnostic := Old.OnDiagnostic;
  FSystemImported := False;
  FTree := nil;
  FBinder.Replay(Old);
  CacheTypes;
  Old.Free;
end;

procedure TExpress.EnsureSystemImported;
begin
  if FSystemImported then Exit;

  FContext.LibrarySearchPaths.Add('system');

  FContext.SystemDecl := True;
  ImportExternalMethods(FContext);
  ImportSystemModules(FContext);
  FContext.SystemDecl := False;
  FSystemImported := True;
end;

function TExpress.GetUnitCacheDir: string;
begin
  Result := '';
  if FUnitCache <> nil then Result := FUnitCache.Directory;
end;

procedure TExpress.SetUnitCacheDir(const Value: string);
begin
  if FOwnsUnitCache then FUnitCache.Free;
  FOwnsUnitCache := True;
  if Value = '' then
    FUnitCache := TUnitCache.Create('') // only reads exported units
  else
    FUnitCache := TUnitCache.Create(ExpandFileName(Value));
  FUnitCache.OnBuild := @Self.BuildUnit;
end;

// A context with all that is there before the program
procedure TExpress.StartContext(const ACode, ASourceName: string; ALanguage: EExpressLanguage);
begin
  ClearCompilation;
  if FContextUsed then RenewContext;
  FContextUsed := True;
  FContext.MainFileContents := ACode;
  FContext.MainFileName := ASourceName;
  FContext.HostNatives  := FHostNatives;
  FBinder.ApplyValueVars;
  EnsureSystemImported;
  if ALanguage = xlPascal then
  begin
    FContext.HasPascal := True;
    ImportPascalCompatModules(FContext);
  end;
  if FUnitCache = nil then SetUnitCacheDir('');
  FContext.OnLoadUnit := @FUnitCache.Load;
end;

// Not yet: a unit's hints are in its file, and said when it is loaded
procedure TExpress.HoldDiagnostic(const Diag: TDiagnostic);
begin
end;

// Compiles one unit alone, in a compiler of its own, to write its file. It has
// the same host and settings, and its own imports come from their files. Or
// Group: units that use each other, together; Import is one of them.
function TExpress.BuildUnit(ctx: TCompilerContext; const Import: TUnitImport; const Group: TUnitImportArray; const Requests: TStringArray): TStringArray;
var
  Builder: TExpress;
  Node: XTree_ImportUnit;
  Importer: TDocPos;
  i: Int32;
begin
  Builder := TExpress.Create;
  try
    Builder.FUnitCache := FUnitCache;
    Builder.FBinder.FBindings := System.Copy(FBinder.FBindings);
    Builder.FBinder.Replay(FContext);
    for i := 0 to ctx.LibrarySearchPaths.High do
      if ctx.LibrarySearchPaths.Data[i] <> 'system' then
        Builder.FContext.LibrarySearchPaths.Add(ctx.LibrarySearchPaths.Data[i]);
    Builder.StartContext(ctx.MainFileContents, ctx.MainFileName, FLanguage);
    CompilePrelude(Builder.FContext);
    // names the host put in the context itself (not with Bind) are not there
    if FUnitCache.PreludeHash(Builder.FContext) <> FUnitCache.PreludeHash(ctx) then
      raise EUnitFile.Create('the host has names of its own in the context');

    // a Pascal program declares some types as it is parsed, which even a base
    // type is found by (UnicodeString): an empty one does too
    if FLanguage = xlPascal then
      ParsePascal(TokenizePascal(ctx.MainFileName, '', nil), Builder.FContext);

    Builder.FContext.ImplicitUnit := Import.Implicit;
    Builder.FContext.RecordUnits  := True;
    Builder.FContext.KeepUnits    := True;
    Builder.FContext.ExportsUnit  := FUnitCache.IsExporting();
    if Length(Group) > 1 then Builder.FContext.LinkedUnits := Group;
    Builder.FContext.OnDiagnostic := @Self.HoldDiagnostic;
    if Import.NS <> '' then
      Builder.FContext.FNamespaceStack.Init([Import.NS]);
    Builder.FContext.FSettings := Import.Settings;
    // imported by the same file, as its folder is where the unit is looked for
    Importer := NoDocPos;
    Importer.Document := ctx.MainFileName;
    if ctx.FCompilingStack.High >= 0 then
      Importer.Document := ctx.FCompilingStack.Data[ctx.FCompilingStack.High];
    if Length(Group) > 1 then
      Importer.Document := Import.ResolvedPath; // that file may not reach it
    Node := XTree_ImportUnit.Create(Import.Path, Import.Alias, Builder.FContext, Importer);
    Node.UsesUnit := Import.UsesUnit;
    Node.IsSystem := Import.IsSystem;
    Node.ResolvedPath := Import.ResolvedPath;
    CompileAST(XTree_ExprList.Create(Node, Builder.FContext, NoDocPos), False);

    Result := WriteUnits(Builder.FContext, Group, Requests);
  finally
    Builder.Free;
    CacheTypes;   // the builder has set them to its own
  end;
end;

procedure TExpress.AddSource(const Name, Text: string);
begin
  SetLength(FHostSources, Length(FHostSources) + 1);
  FHostSources[High(FHostSources)].Name := Name;
  FHostSources[High(FHostSources)].Text := Text;
end;

procedure TExpress.AddNative(const Name: string; Addr: Pointer);
begin
  FHostNatives[Name] := Addr;
end;

procedure TExpress.ClearSources;
begin
  FHostSources := nil;
  FHostNatives.Clear();
end;

function TExpress.NewObject(const AClass: string): Pointer;
var T: XType;
begin
  T := FContext.GetType(AClass);
  if not FIsCompiled or not (T is XType_Class) then
    raise EExpressError.CreateFmt('The program has no class `%s`', [AClass]);
  Result := XprNewObject(FEmitter.Bytecode.ClassVMTs.Data[XType_Class(T).ClassID]);
end;

// By the extension
function LanguageOf(const FileName: string): EExpressLanguage;
var Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(FileName));
  if (Ext = '.pas') or (Ext = '.simba') or (Ext = '.pp') or (Ext = '.inc') then
    Result := xlPascal
  else
    Result := xlExpress;
end;

// Writes Dir/name.xpu, to import or use the unit without its source (see
// xpr.unitfile), and returns that path. Like Compile, it takes the place of the
// program that was compiled. Raises EUnitFile when it cannot be exported.
function TExpress.ExportUnit(const FileName, Dir: string): string;
var
  Exporter, Kept: TUnitCache;
  Source: string;
  Parts: TStringArray;
  First, Language: EExpressLanguage;
begin
  Source := FContext.RealPath(ExpandFileName(FileName));
  if not FileExists(Source) then
    raise EUnitFile.CreateFmt('Cannot find unit file: `%s`', [FileName]);
  First := LanguageOf(Source);
  Parts := nil;
  Kept  := FUnitCache;
  Exporter := TUnitCache.Create('');
  Exporter.OnBuild := @Self.BuildUnit;
  FUnitCache := Exporter;
  try
    // for programs in its own language, and in the other if it compiles there
    for Language in [xlExpress, xlPascal] do
    try
      FLanguage := Language;
      StartContext(LoadFileContents(Source), Source, Language);
      CompilePrelude(FContext);
      Exporter.HostKey := IntToStr(Ord(Language)) + '|' + FBinder.Signature();
      SetLength(Parts, Length(Parts) + 1);
      Parts[High(Parts)] := Exporter.ExportUnit(FContext, Source, Language = xlPascal);
    except
      on E: EUnitFile do
      begin
        if Language = First then raise;
        SetLength(Parts, High(Parts));
      end;
    end;
  finally
    FUnitCache := Kept;
    Exporter.Free();
  end;
  Result := IncludeTrailingPathDelimiter(ExpandFileName(Dir)) + ChangeFileExt(ExtractFileName(Source), UNIT_FILE_EXT);
  SaveExported(Result, Source, Parts);
end;

procedure TExpress.CompileToIR(const ACode: string; const ASourceName: string; ALanguage: EExpressLanguage);
var
  tokens: TTokenizer;
  t, ast_t: Double;
begin
  FLanguage := ALanguage;
  StartContext(ACode, ASourceName, ALanguage);
  FUnitCache.Reset();
  FUnitCache.HostKey := IntToStr(Ord(ALanguage)) + '|' + FBinder.Signature();

  t := MarkTime();

  // Route to the correct pipeline based on requested language
  if ALanguage = xlPascal then
  begin
    CompilePrelude(FContext, FHostSources = nil);
    if FHostSources = nil then
      tokens := TokenizePascal(ASourceName, ACode, FContext.IncludeSearchPaths())
    else
    begin
      FContext.HostSources := FHostSources;
      tokens := TokenizePascalHost(FHostSources, ASourceName, ACode, FContext.IncludeSearchPaths(), FPascalHost);
    end;
    FTree := ParsePascal(tokens, FContext);
  end
  else
  begin
    CompilePrelude(FContext);
    tokens := Tokenize(ASourceName, ACode);
    FTree := Parse(tokens, FContext);
  end;

  FParseTimeMs := MarkTime() - t;

  ast_t := MarkTime();
  FIntermediate := CompileAST(FTree, False);
  FASTCompileTimeMs := MarkTime() - ast_t;
end;

procedure TExpress.CompileFileToIR(const AFileName: string);
begin
  CompileToIR(LoadFileContents(AFileName), AFileName, LanguageOf(AFileName));
end;

procedure TExpress.Compile(const ACode: string; const ASourceName: string; ALanguage: EExpressLanguage);
var
  emit_t: Double;
  StartHeapUsed: SizeInt;
begin
  StartHeapUsed := GetFPCHeapStatus().CurrHeapUsed;
  CompileToIR(ACode, ASourceName, ALanguage);

  emit_t := MarkTime();
  FEmitter := TBytecodeEmitter.New(FIntermediate);
  FEmitter.Compile();
  FBytecodeEmitTimeMs := MarkTime() - emit_t;

  FIsCompiled := True;

  FCompileMemUsed := (GetFPCHeapStatus().CurrHeapUsed - StartHeapUsed) / (1024*1024);
end;

procedure TExpress.CompileFile(const AFileName: string);
begin
  Compile(LoadFileContents(AFileName), AFileName, LanguageOf(AFileName));
end;

function TExpress.CompileTime(): Double;
begin
  Result := Self.FASTCompileTimeMs + Self.FParseTimeMs + Self.FBytecodeEmitTimeMs;
end;

procedure TExpress.Run(FromPosition: PtrUInt = 0);
var
  StartHeapUsed: SizeInt;
begin
  if not FIsCompiled then
    raise EExpressError.Create('No script has been compiled for execution.');

  ReleaseRunState;
  FInterpreter := TInterpreter.New(FEmitter, FromPosition, []);
  FInterpreter.OnOutput       := FOnOutput;
  FInterpreter.OnRuntimeError := FOnRuntimeError;
  FInterpreter.HasCreatedJIT := False;

  StartHeapUsed := GetFPCHeapStatus().CurrHeapUsed;

  try
    FInterpreter.RunSafe(FEmitter.Bytecode);
  finally
    if FContext.Intermediate.CycleHeap <> nil then
      // again after a find: it may have held more through objects not listed
      while TCycleHeap(FContext.Intermediate.CycleHeap).Collect() > 0 do;
    //FInterpreter.Free(FEmitter.Bytecode);
    // The JIT is built on the first run, and its code lives as long as the
    // program: that is no memory of the script's
    FJitMemoryUsed    := FInterpreter.JitHeapUsed;
    FRunMemorySpilled := GetFPCHeapStatus().CurrHeapUsed - StartHeapUsed - FJitMemoryUsed;
  end;
end;

procedure TExpress.Stop();
begin
  StopAndWake(FInterpreter);
  FInterpreter.PauseRequested := False;
end;

procedure TExpress.Pause();
begin
  FInterpreter.Pause();
end;

procedure TExpress.Resume();
begin
  FInterpreter.Resume();
end;

function TExpress.IsPaused(): Boolean;
begin
  Result := FInterpreter.PauseRequested;
end;

procedure TExpress.SetupVM();
begin
  if not FIsCompiled then
    raise EExpressError.Create('No script has been compiled for execution.');

  ReleaseRunState;
  FInterpreter := TInterpreter.New(FEmitter, 0, []);
  FInterpreter.Root := @FInterpreter; // (Call has no other way to know)
  FInterpreter.OnOutput       := FOnOutput;
  FInterpreter.OnRuntimeError := FOnRuntimeError;
  FInterpreter.HasCreatedJIT := False;
end;

function TExpress.RunCode(const ACode: string; const ASourceName: string; ALanguage: EExpressLanguage): Variant;
begin
  Compile(ACode, ASourceName, ALanguage);
  Run;
  Result := GetVar('Result');
end;

function TExpress.RunFile(const AFileName: string): Variant;
begin
  CompileFile(AFileName);
  Run;
  Result := GetVar('Result');
end;


function TExpress.GetType(const ABaseType: EExpressBaseType): XType;
begin
  Result := FContext.GetType(ABaseType);
end;

function TExpress.GetType(const AName: string): XType;
begin
  Result := FContext.GetType(AName);
end;

function TExpress.GetVarInfo(const AName: string; out Ptr: Pointer; out Typ: EExpressBaseType): Boolean;
var
  xprVar: TXprVar;
begin
  Result := False;
  if not FIsCompiled then Exit;
  xprVar := FContext.TryGetGlobalVar(AName);
  if (xprVar <> NullVar) and (xprVar.MemPos in [mpLocal, mpGlobal]) then
  begin
    Ptr := FInterpreter.Global(FContext.LinkedAddr(xprVar.Addr));
    Typ := xprVar.VarType.BaseType;
    Result := True;
  end;
end;

function TExpress.GetVar(const AName: string): Variant;
var
  ptr: Pointer;
  typ: EExpressBaseType;
begin
  Result := Null;
  if GetVarInfo(AName, ptr, typ) then
  begin
    case typ of
      xtInt8:    Result := PInt8(ptr)^;
      xtUInt8:   Result := PUInt8(ptr)^;
      xtInt16:   Result := PInt16(ptr)^;
      xtUInt16:  Result := PUInt16(ptr)^;
      xtInt32:   Result := PInt32(ptr)^;
      xtUInt32:  Result := PUInt32(ptr)^;
      xtInt64:   Result := PInt64(ptr)^;
      xtUInt64:  Result := PUInt64(ptr)^;
      xtSingle:  Result := PSingle(ptr)^;
      xtDouble:  Result := PDouble(ptr)^;
      xtBool:    Result := PBoolean(ptr)^;
      xtAnsiChar: Result := PAnsiChar(ptr)^;
      xtAnsiString: Result := PAnsiString(ptr)^;
      xtUnicodeChar: Result := PUnicodeChar(ptr)^;
      xtUnicodeString: Result := PUnicodeString(ptr)^;
    else
      Result := PtrUInt(ptr);
    end;
  end;
end;

function TExpress.GetMethod(const AName: string): PtrInt;
var
  ptr: Pointer;
  typ: EExpressBaseType;
begin
  Result := -1;
  if GetVarInfo(AName, ptr, typ) and (typ = xtMethod) then
    Result := PPtrInt(ptr)^;
end;

function TExpress.Call(FunctionName: string; Args: array of Pointer): Boolean;
var
  Method: PtrInt;
  Aside: TInterpreter;
begin
  Result := False;
  if Length(FInterpreter.Data) = 0 then
    raise EExpressError.Create('Call needs a VM: use Run or SetupVM first.');
  Method := Self.GetMethod(FunctionName);
  if Method = -1 then Exit;

  // the script is in the middle of something: a stack of its own for the call
  if FInterpreter.PauseRequested then
  begin
    Aside := TInterpreter.NewForThread(FInterpreter, Method, FEmitter.Bytecode.Code.Size);
    try
      Result := Aside.CallFunction(Self.FEmitter.Bytecode, Method, Args) = VM_HALTED;
      if Aside.CurrentException <> nil then Aside.ReleaseException(Aside.CurrentException);
    finally
      Aside.FreeJitStack();
    end;
  end else
    // False when the function raised (or was stopped): the result
    // arguments are then not meaningful
    Result := Self.FInterpreter.CallFunction(Self.FEmitter.Bytecode, Method, Args) = VM_HALTED;
end;

function TExpress.XprTypeFromVariant(const AValue: Variant): XType;
begin
  case VarType(AValue) of
    varShortInt: Result := Context.GetType(xtInt8);
    varByte:     Result := Context.GetType(xtUInt8);
    varWord:     Result := Context.GetType(xtUInt16);
    varLongWord: Result := Context.GetType(xtUInt32);
    varUInt64:   Result := Context.GetType(xtUInt64);
    varSmallint: Result := Context.GetType(xtInt16);
    varInteger:  Result := Context.GetType(xtInt32);
    varInt64:    Result := Context.GetType(xtInt64);
    varSingle:   Result := Context.GetType(xtSingle);
    varDouble:   Result := Context.GetType(xtDouble);
    varBoolean:  Result := Context.GetType(xtBool);
    varOleStr, varString, varUString:
      begin
        if Length(AValue) = 1 then
          Result := Context.GetType(xtAnsiChar)
        else
          Result := Context.GetType(xtAnsiString);
      end
  else
    Result := nil;
  end;
end;

constructor TExpressRunner.Create(AOwner: TExpress);
begin
  inherited Create();
  if Length(AOwner.FInterpreter.Data) = 0 then
    raise EExpressError.Create('A runner needs a VM: use Run or SetupVM first.');
  FOwner       := AOwner;
  FInterpreter := TInterpreter.NewForThread(AOwner.FInterpreter, 0, AOwner.FEmitter.Bytecode.Code.Size);
end;

destructor TExpressRunner.Destroy;
begin
  if FInterpreter.CurrentException <> nil then
    FInterpreter.ReleaseException(FInterpreter.CurrentException);
  FInterpreter.FreeJitStack();
  inherited Destroy();
end;

function TExpressRunner.Call(const Method: TExpressMethod; const Args: array of Pointer): Boolean;
var
  All: array of Pointer;
  i: Int32;
begin
  All := nil;
  SetLength(All, Length(Args) + Method.Count);
  for i := 0 to High(Args) do
    All[i] := Args[i];
  for i := 0 to Method.Count - 1 do
    All[Length(Args) + i] := Method.Bound[i];
  Result := FInterpreter.CallFunction(FOwner.FEmitter.Bytecode, Method.Entry, All) = VM_HALTED;
end;

procedure TExpressRunner.Stop();
begin
  StopAndWake(FInterpreter);
end;

procedure TExpressRunner.SetOnRuntimeError(Event: TRuntimeErrorEvent);
begin
  FInterpreter.OnRuntimeError := Event;
end;

end.
