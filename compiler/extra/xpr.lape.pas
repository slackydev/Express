unit xpr.Lape;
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

  ---

  Express for a host that is written for Lape (Simba): the calls it makes to a
  TLapeCompiler, under the names they have there, on top of a TExpress. What is
  Lape's TLapeX is TExpressX here, lpException is xpException, and ltInt32 is
  xtInt32, so a program can have both compilers and take either.

  Every declaration is kept as the Pascal source it is given as. Compile puts
  them in front of the script (TExpress.AddSource), so an error in one is raised
  by Compile, not by the call that added it. The natives are Lape's: they are
  called with the same Params and Result.

  Lape's `object` is an Express class here. Its fields come first in it, so a
  native finds them where it did, behind a pointer to the variable. The host's
  `T.Construct` functions are the class's constructors, so `new T(...)` and
  `T.Create(...)` both call them, and its `T.Destroy` is the destructor. Only
  what makes an object by itself differs: NewObject, not a byte array. (One that
  a native returns is there already, for it to fill in.)

  Scripts run in {$mode lape}: strings count from 1.
}
{$I header.inc}

interface

uses
  SysUtils, Classes,
  xpr.Types,
  xpr.Tokenizer,
  xpr.Errors,
  xpr.CompilerContext,
  xpr.PascalTokenizer,
  xpr.Express,
  xpr.libffi;

type
  TExpressDocPos = record
    Line, Col: Int32;    // from 1
    FileName: string;
  end;

  // From Compile and Run
  xpException = class(Exception)
  public
    DocPos: TExpressDocPos;
    Detail: string;      // the message without position and source line
    StackTrace: string;  // of an error of the script: the calls it came through
    Hint: string;
    constructor Create(const Msg: string; const ADocPos: TExpressDocPos); overload;
  end;

  // What addGlobalVar returns, to say more about the variable
  TExpressGlobalVar = class(TObject)
  private
    FName, FType, FValue: string;
    FConstant: Boolean;
  public
    property Name: string read FName;
    property TypeName: string read FType;
    property isConstant: Boolean read FConstant write FConstant;
  end;

  TExpressHintEvent = procedure(Sender: TObject; const Msg: string; const DocPos: TExpressDocPos) of object;

  TExpressCompiler = class;

  // {$MACRO Name(Argument)}, where Value is source, and Name(Argument) in an
  // {$IF}, where it is True or False. False: that is an error of the script
  TExpressPreprocessorFunc = function(Sender: TExpressCompiler; Name, Argument: string; out Value: string): Boolean of object;
  // True when the host took care of it. What it adds to the compiler meanwhile
  // is declared where the directive stands. InPeek and InIgnore are Lape's:
  // it is called once, and not for what a conditional leaves out
  TExpressHandleDirective = function(Sender: TExpressCompiler; Directive, Argument: string; InPeek, InIgnore: Boolean): Boolean of object;
  // Leaves the name alone when it knows no such file
  TExpressFindFile = procedure(Sender: TExpressCompiler; var FileName: string) of object;

  // While one of these is called: the file being read, and where in it
  TExpressTokenizer = record
    FileName: string;
    DocPos: TExpressDocPos;
  end;

  TExpressCompiler = class(TObject)
  protected type
    THeader = record
      Kind, TypeName, Name, Params, ResType: string;  // Params: without the parentheses
      Consts: string;           // a 1 for each parameter that is const, else 0
      ParamNames: TStringArray;
    end;
    // One declaration: its text, unless it is a variable or an object, whose
    // text depends on what is added later
    TDecl = record
      Text: string;
      Variable: TExpressGlobalVar;
      ObjectName, Parent, Members: string;
    end;
    THooks = class(TPascalHost)
      Compiler: TExpressCompiler;
      function FindFile(const Name, FromFile: string): string; override;
      function Macro(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean; override;
      function Func(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean; override;
      function Directive(const Name, Arg: string; const DocPos: TDocPos; out TextName, Text: string): Boolean; override;
    end;
    TEventType = record Name, Consts: string; ABI: TFFIABI; end;
    TNamedFuncs = array of record Name: string; Func: TExpressPreprocessorFunc; end;
  protected
    FExpress: TExpress;
    FScript, FFileName: string;
    FDecls: array of TDecl;
    FDelayed: array of record Name, Text: string; end;
    FNatives: array of Pointer;
    FCount: Int32;
    FHooks: THooks;
    FMacros, FFuncs: TNamedFuncs;
    FOnHandleDirective: TExpressHandleDirective;
    FExplicitSelf: Boolean;
    FOnFindFile: TExpressFindFile;
    FTokenizer: TExpressTokenizer;
    FFirstDecl: Int32; // while a directive is handled: how many declarations there were. Else -1
    FWrite, FWriteLn: Pointer;
    FOnWrite: TOutputEvent;
    FOnHint: TExpressHintEvent;
    FHasError: LongInt;
    FErrorMsg, FErrorTrace: string;
    FErrorPos: TDocPos;
    FEventTypes: array of TEventType;
    FEvents: TList;          // of TNativeEvent
    FKept: array of PExpressMethod;
    FLock: TRTLCriticalSection;

    function  ParseHeader(const Header: string): THeader;
    function  FindObject(const Name: string): Int32;
    procedure AddText(const Text: string);
    function  AddVariable(const AName, AType, AValue: string): TExpressGlobalVar;
    function  NativeName(Addr: Pointer): string;
    function  NextName(const Prefix: string): string;
    procedure AddConstructor(Obj: Int32; const H: THeader; Func: Pointer);
    procedure AddDestructor(Obj: Int32; Func: Pointer);
    function  FindEventType(const Name: string): Int32;
    function  AddEventFunc(const Header: string; const H: THeader; Value: Pointer): Boolean;
    function  EventToNative(Method: PExpressMethod; EventType: Int32): TMethod;
    function  EventFromNative(const Method: TMethod): TExpressMethod;
    function  Declarations(First: Int32): string;
    procedure DropDecls(Count: Int32);
    procedure SetPosition(const DocPos: TDocPos);
    procedure RaiseDetail(E: Exception);
    function  CallNamed(const List: TNamedFuncs; const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean;
    procedure HandleOutput(const Text: string; NewLine: Boolean);
    procedure HandleError(const Msg: string; const DocPos: TDocPos; const Trace: string);
    procedure HandleHint(const Diag: TDiagnostic);
    function  ScriptError(const Msg: string; const DocPos: TDocPos; const Trace: string): xpException;
    procedure RaiseScriptError();
  public
    constructor Create(const Script: string = ''; const FileName: string = '__main__'); virtual;
    destructor Destroy; override;

    procedure addBaseDefine(const AName: string); virtual;
    // code compiled where it stands between the other declarations
    procedure addGlobalCode(const ACode: string); virtual;
    procedure addDelayedCode(ACode: string; AFileName: string = ''; AfterCompilation: Boolean = True; IsGlobal: Boolean = True); overload; virtual;
    procedure addDelayedCode(ACode: TStringArray; AFileName: string = ''); overload; virtual;
    // While a directive is handled: source to read next, as a plugin has it
    procedure pushCode(const ACode: string); virtual;

    procedure addPreprocessorMacro(Name: string; Func: TExpressPreprocessorFunc); virtual;
    procedure addPreprocessorFunc(Name: string; Func: TExpressPreprocessorFunc); virtual;

    procedure addGlobalType(Str, AName: string); overload; virtual;
    procedure addGlobalType(Str: TStringArray; AName: string); overload; virtual;
    // `procedure(..) of object` that the host can call. Its functions, methods and
    // properties that take or return an AName get a TMethod of this convention.
    procedure addGlobalType(Str, AName: string; ABI: TFFIABI); overload; virtual;
    procedure addGlobalType(Typ: EExpressBaseType; AName: string); overload; virtual;
    // AName is a Parent, but not the other way around. A host's class instance
    // that the script holds as a pointer
    procedure addClass(AName: string; Parent: string = 'Pointer'); virtual;
    procedure addClassConstructor(Obj, Params: string; Func: Pointer; IsOverload: Boolean = False); virtual;

    procedure addGlobalFunc(Header: string; Value: Pointer); overload; virtual;
    // A plain function of the host's or a plugin's, called through libffi.
    // FFI_CDECL is C's convention on every platform; FFI_DEFAULT_ABI is
    // Pascal's `register` on 32-bit x86
    procedure addGlobalFunc(Header: string; Value: Pointer; ABI: TFFIABI); overload; virtual;
    procedure addGlobalFunc(Header: string; Body: TStringArray); overload; virtual;
    // ASelf is Params^[0], itself, as in Lape
    procedure addGlobalMethod(Header: string; AMethod, ASelf: Pointer); overload; virtual;
    procedure addGlobalMethod(Header: string; Value: TMethod); overload; virtual;
    procedure addProperty(Obj, AName, Typ: string; ReadFunc: Pointer; WriteFunc: Pointer = nil); virtual;
    procedure addPropertyIndexed(Obj, AName, Params, Typ: string; ReadFunc: Pointer; WriteFunc: Pointer = nil); virtual;

    // Typ, Value (nil: the script's own memory), Name
    function addGlobalVar(Typ: string; Value: Pointer; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Typ: EExpressBaseType; Value: Pointer; AName: string): TExpressGlobalVar; overload; virtual;
    // Value: source for it, or '[]' for an object there is none of yet
    function addGlobalVar(Typ, Value, AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: Int32; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: UInt32; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: Int64; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: UInt64; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: Single; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: Double; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: Boolean; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: string; AName: string): TExpressGlobalVar; overload; virtual;
    function addGlobalVar(Value: Pointer; AName: string): TExpressGlobalVar; overload; virtual;

    // Both raise a xpException
    function  Compile(): Boolean; virtual;
    procedure Run(); virtual;
    // Runs a procedure of the script without parameters, once it has run or while
    // it is paused
    procedure CallProc(ProcName: string); virtual;
    // From another thread. Run returns, no error
    procedure Stop(); virtual;
    // From another thread too, see TExpress.Pause. CallProc works meanwhile.
    procedure Pause(); virtual;
    procedure Resume(); virtual;
    function  isPaused(): Boolean; virtual;

    // A new object of a type that was added as `object`, with Instance in its
    // first field, for a native to put in an array or in a var parameter. The
    // Result of a native has its object already, as in Lape:
    // PPointer(PPointer(Result)^)^ := Instance.
    function NewObject(const AName: string; Instance: Pointer): Pointer; virtual;

    // The value of a `procedure of object`, to call it later (see
    // TExpressCodeRunner): a copy, there until this is freed. nil for nil.
    function KeepMethod(Method: Pointer): PExpressMethod;

    property Express: TExpress read FExpress;
    property Script: string read FScript write FScript;
    property FileName: string read FFileName write FFileName;

    // The script's output. The host's own `_Write` and `_WriteLn`, added with
    // `override` as in Lape, get it instead when there is no event.
    property OnWrite: TOutputEvent read FOnWrite write FOnWrite;
    property OnHint: TExpressHintEvent read FOnHint write FOnHint;

    // Lape's lcoExplicitSelf: in a method of a type only Self.X is Self's. A
    // script changes it with {$explicitself on} and off
    property ExplicitSelf: Boolean read FExplicitSelf write FExplicitSelf;

    property OnHandleDirective: TExpressHandleDirective read FOnHandleDirective write FOnHandleDirective;
    property OnFindFile: TExpressFindFile read FOnFindFile write FOnFindFile;
    property Tokenizer: TExpressTokenizer read FTokenizer;
    property DocPos: TExpressDocPos read FTokenizer.DocPos;
  end;

  // As Lape's TLapeCodeRunner: runs a method of the script in a thread of the
  // host's, while the script runs or once it has. Raises its errors.
  TExpressCodeRunner = class(TObject)
  private
    FRunner: TExpressRunner;
    FCompiler: TExpressCompiler;
    FError: xpException;
    procedure HandleError(const Msg: string; const DocPos: TDocPos; const Trace: string);
  public
    constructor Create(ACompiler: TExpressCompiler);
    destructor Destroy; override;
    // Args: the addresses of the arguments
    procedure Run(Method: PExpressMethod; const Args: array of Pointer);
    procedure Stop();
  end;

const
  ExpressDelayedFlags: string = '';

implementation

uses
  Math,
  xpr.Interpreter,
  xpr.Vartypes,
  xpr.FFI;

type
  TExpressNative = procedure(const Params: PParamArray; const Result: Pointer); cdecl;

const
  DECLARATIONS_NAME = '!lape';
  METHOD_NAME       = '_LapeTMethod';

  // '': none that a host names so
  BaseTypeNames: array[EExpressBaseType] of string = (
    '', 'Boolean', 'AnsiChar', 'UnicodeChar',
    'Int8', 'Int16', 'Int32', 'Int64', 'UInt8', 'UInt16', 'UInt32', 'UInt64',
    'Single', 'Double', 'AnsiString', 'UnicodeString', 'Pointer', '', '', '', '', ''
  );

  // Types that Lape itself has
  BaseDeclarations =
    'type' + LineEnding +
    '  TStringArray  = array of string;' + LineEnding +
    '  TBooleanArray = array of Boolean;' + LineEnding +
    '  TIntegerArray = array of Int32;' + LineEnding +
    '  TSingleArray  = array of Single;' + LineEnding +
    '  TDoubleArray  = array of Double;' + LineEnding;

// A native that gets a Self the script does not know: Params are the native,
// the Self, and what the script passed
procedure CallMethod(const Params: PParamArray; const Result: Pointer); cdecl;
var Func: TExpressNative;
begin
  Pointer(Func) := PPointer(Params^[0])^;
  Params^[1] := PPointer(Params^[1])^;
  Func(PParamArray(@Params^[1]), Result);
end;

// A Construct function: its result is the new object, which is there already.
// Params are the object, the native, and what the script passed
procedure CallConstruct(const Params: PParamArray; const Result: Pointer); cdecl;
var Func: TExpressNative;
begin
  Pointer(Func) := PPointer(Params^[1])^;
  Func(PParamArray(@Params^[2]), Params^[0]);
end;

constructor xpException.Create(const Msg: string; const ADocPos: TExpressDocPos);
begin
  inherited Create(Format('%s:%d:%d: error: %s', [ADocPos.FileName, ADocPos.Line, ADocPos.Col, Msg]));
  Detail := Msg;
  DocPos := ADocPos;
end;

function PointerText(P: Pointer): string;
begin
  Result := 'Pointer(' + IntToStr(PtrInt(P)) + ')';
end;

function WithSemicolon(const S: string): string;
begin
  Result := Trim(S);
  if (Result <> '') and (Result[Length(Result)] <> ';') then Result := Result + ';';
end;

// As a literal: '...' for the text, #n for what a line cannot hold
function StringText(const S: string): string;
var
  i: Int32;
  Quoted: Boolean;
begin
  if S = '' then Exit('''''');
  Result := '';
  Quoted := False;
  for i := 1 to Length(S) do
  begin
    if (S[i] < ' ') = Quoted then
    begin
      Result += '''';
      Quoted := not Quoted;
    end;
    if S[i] < ' ' then
      Result += '#' + IntToStr(Ord(S[i]))
    else if S[i] = '''' then
      Result += ''''''
    else
      Result += S[i];
  end;
  if Quoted then Result += '''';
end;

function FloatText(const Value: Double): string;
var F: TFormatSettings;
begin
  F := DefaultFormatSettings;
  F.DecimalSeparator := '.';
  Result := FloatToStrF(Value, ffGeneral, 17, 0, F);
  if Pos('.', Result) + Pos('E', Result) = 0 then Result := Result + '.0';
end;

function ToLapePos(const P: TDocPos): TExpressDocPos;
begin
  Result.Line     := P.Line;
  Result.Col      := P.Column + 1;
  Result.FileName := P.Document;
end;

// -----------------------------------------------------------------------------
//  Headers
// -----------------------------------------------------------------------------

// The end of what starts at From: the first of Stops that is outside of
// parentheses, brackets and strings
function ScanTo(const S: string; From: Int32; const Stops: TSysCharSet): Int32;
var
  Depth: Int32;
  Quote: Char;
begin
  Depth  := 0;
  Result := From;
  while Result <= Length(S) do
  begin
    if (Depth = 0) and (S[Result] in Stops) then Exit;
    case S[Result] of
      '(', '[': Inc(Depth);
      ')', ']': Dec(Depth);
      '''', '"':
        begin
          Quote := S[Result];
          repeat
            Inc(Result);
          until (Result > Length(S)) or (S[Result] = Quote);
        end;
    end;
    Inc(Result);
  end;
end;

function TExpressCompiler.ParseHeader(const Header: string): THeader;
var
  P, Q, i: Int32;
  Part, Const_: string;

  procedure SkipSpace();
  begin
    while (P <= Length(Header)) and (Header[P] <= ' ') do Inc(P);
  end;

  function Word(const Chars: TSysCharSet): string;
  var From: Int32;
  begin
    SkipSpace();
    From := P;
    while (P <= Length(Header)) and (Header[P] in Chars) do Inc(P);
    Result := Copy(Header, From, P - From);
  end;

begin
  Result.Kind       := '';
  Result.TypeName   := '';
  Result.Params     := '';
  Result.ResType    := '';
  Result.Consts     := '';
  Result.ParamNames := nil;

  P := 1;
  Result.Kind := LowerCase(Word(['a'..'z', 'A'..'Z']));
  Result.Name := Word(['a'..'z', 'A'..'Z', '0'..'9', '_', '.']);
  i := LastDelimiter('.', Result.Name);
  if i > 0 then
  begin
    Result.TypeName := Copy(Result.Name, 1, i - 1);
    Result.Name     := Copy(Result.Name, i + 1, Length(Result.Name));
  end;

  SkipSpace();
  if (P <= Length(Header)) and (Header[P] = '(') then
  begin
    Q := ScanTo(Header, P + 1, [')']);
    Result.Params := Copy(Header, P + 1, Q - P - 1);
    P := Q + 1;
    SkipSpace();
  end;
  if (P <= Length(Header)) and (Header[P] = ':') then
  begin
    Q := ScanTo(Header, P + 1, [';']);
    Result.ResType := Trim(Copy(Header, P + 1, Q - P - 1));
  end;

  // the names of `var A, B: T; C: U = 1`
  P := 1;
  while P <= Length(Result.Params) do
  begin
    Q    := ScanTo(Result.Params, P, [';']);
    Part := Copy(Result.Params, P, Q - P);
    P    := Q + 1;
    Part := Trim(StringReplace(Copy(Part, 1, ScanTo(Part, 1, [':', '=']) - 1), LineEnding, ' ', [rfReplaceAll]));
    i    := Pos(' ', Part);
    Const_ := '0';
    if LowerCase(Copy(Part, 1, i - 1)) = 'const' then Const_ := '1';
    if (i > 0) then
      case LowerCase(Copy(Part, 1, i - 1)) of
        'var', 'const', 'constref', 'out', 'ref': Part := Copy(Part, i + 1, Length(Part));
      end;
    while Part <> '' do
    begin
      i := Pos(',', Part);
      if i = 0 then i := Length(Part) + 1;
      SetLength(Result.ParamNames, Length(Result.ParamNames) + 1);
      Result.ParamNames[High(Result.ParamNames)] := Trim(Copy(Part, 1, i - 1));
      Result.Consts := Result.Consts + Const_;
      Part := Copy(Part, i + 1, Length(Part));
    end;
  end;
end;

// `A; B` -> `(A; B)`, '' for nothing
function InParens(const A, B: string): string;
begin
  Result := A;
  if (A <> '') and (B <> '') then Result := Result + '; ';
  Result := Result + B;
  if Result <> '' then Result := '(' + Result + ')';
end;

function CallArgs(const First: string; const Names: TStringArray): string;
var i: Int32;
begin
  Result := First;
  for i := 0 to High(Names) do
    Result += ', ' + Names[i];
  Result := '(' + Result + ')';
end;

// -----------------------------------------------------------------------------
//  Declarations
// -----------------------------------------------------------------------------

constructor TExpressCompiler.Create(const Script: string; const FileName: string);
begin
  inherited Create();
  FScript   := Script;
  FFileName := FileName;
  FExpress  := TExpress.Create();
  FHooks    := THooks.Create();
  FHooks.Compiler := Self;
  FExpress.PascalHost := FHooks;
  FFirstDecl := -1;
  FEvents    := TList.Create();
  InitCriticalSection(FLock);
end;

destructor TExpressCompiler.Destroy;
var i: Int32;
begin
  for i := 0 to FEvents.Count - 1 do
    TObject(FEvents[i]).Free();
  FEvents.Free();
  for i := 0 to High(FKept) do
    Dispose(FKept[i]);
  DoneCriticalSection(FLock);
  FExpress.Free();
  FHooks.Free();
  DropDecls(0);
  inherited Destroy();
end;

// All from the one at Count on
procedure TExpressCompiler.DropDecls(Count: Int32);
var i: Int32;
begin
  for i := Count to High(FDecls) do
    FDecls[i].Variable.Free();
  SetLength(FDecls, Count);
end;

procedure TExpressCompiler.AddText(const Text: string);
begin
  SetLength(FDecls, Length(FDecls) + 1);
  FDecls[High(FDecls)].Text := Text;
end;

function TExpressCompiler.FindObject(const Name: string): Int32;
begin
  // those of before a directive are declared already
  for Result := High(FDecls) downto Max(FFirstDecl, 0) do
    if (FDecls[Result].ObjectName <> '') and SameText(FDecls[Result].ObjectName, Name) then Exit;
  Result := -1;
end;

function TExpressCompiler.NextName(const Prefix: string): string;
begin
  Inc(FCount);
  Result := '_Lape' + Prefix + IntToStr(FCount);
end;

function TExpressCompiler.NativeName(Addr: Pointer): string;
begin
  SetLength(FNatives, Length(FNatives) + 1);
  FNatives[High(FNatives)] := Addr;
  if FFirstDecl >= 0 then
    FExpress.AddNative(IntToStr(High(FNatives)), Addr);
  Result := ' external ''!host'' name ''' + IntToStr(High(FNatives)) + ''';';
end;

procedure TExpressCompiler.addBaseDefine(const AName: string);
begin
  AddText('{$DEFINE ' + AName + '}');
end;

procedure TExpressCompiler.addGlobalCode(const ACode: string);
begin
  AddText(ACode);
end;

// Behind every other declaration, and before the script. (AfterCompilation and
// IsGlobal say when Lape runs its statements; here they run in order.)
procedure TExpressCompiler.addDelayedCode(ACode: string; AFileName: string; AfterCompilation: Boolean; IsGlobal: Boolean);
var
  i, n: Int32;
  Name: string;
begin
  if FFirstDecl >= 0 then
  begin
    AddText(ACode);
    Exit;
  end;
  if AFileName = '' then AFileName := '!addDelayedCode';
  // positions name it: one of its own
  Name := AFileName;
  n    := 1;
  i    := 0;
  while i <= High(FDelayed) do
  begin
    if FDelayed[i].Name = Name then
    begin
      Inc(n);
      Name := AFileName + '#' + IntToStr(n);
      i := -1;
    end;
    Inc(i);
  end;
  SetLength(FDelayed, Length(FDelayed) + 1);
  FDelayed[High(FDelayed)].Name := Name;
  FDelayed[High(FDelayed)].Text := ACode;
end;

function Lines(const A: TStringArray): string;
var i: Int32;
begin
  Result := '';
  for i := 0 to High(A) do
    Result += A[i] + LineEnding;
end;

procedure TExpressCompiler.addDelayedCode(ACode: TStringArray; AFileName: string);
begin
  addDelayedCode(Lines(ACode), AFileName);
end;

procedure TExpressCompiler.pushCode(const ACode: string);
begin
  if FFirstDecl < 0 then
    raise xpException.Create('pushCode is for the time a directive is handled: use addGlobalCode or addDelayedCode');
  AddText(ACode);
end;

procedure TExpressCompiler.addGlobalType(Str, AName: string);
var
  S, Inner: string;
  i: Int32;
begin
  S := WithSemicolon(Str);
  // `type TObj` of an object is one more: with its fields and methods, and
  // with constructors of its own
  if (LowerCase(Copy(S, 1, 5)) = 'type ') and (FindObject(Trim(Copy(S, 6, Length(S) - 6))) >= 0) then
  begin
    SetLength(FDecls, Length(FDecls) + 1);
    FDecls[High(FDecls)].ObjectName := AName;
    FDecls[High(FDecls)].Parent     := '(' + Trim(Copy(S, 6, Length(S) - 6)) + ')';
    Exit;
  end;
  if (LowerCase(Copy(S, 1, 6)) <> 'object') or ((Length(S) > 6) and (S[7] in ['a'..'z', 'A'..'Z', '0'..'9', '_'])) then
  begin
    AddText('type ' + AName + ' = ' + S);
    Exit;
  end;

  // object [(Parent)] fields end;
  Inner := Trim(Copy(S, 7, Length(S)));
  i := Length(Inner);
  while (i > 0) and (LowerCase(Copy(Inner, i, 3)) <> 'end') do Dec(i);
  if i = 0 then
    raise xpException.CreateFmt('Object `%s` has no end: `%s`', [AName, Str]);
  Inner := Trim(Copy(Inner, 1, i - 1));

  SetLength(FDecls, Length(FDecls) + 1);
  with FDecls[High(FDecls)] do
  begin
    ObjectName := AName;
    if (Inner <> '') and (Inner[1] = '(') then
    begin
      i      := Pos(')', Inner);
      Parent := Copy(Inner, 1, i);
      Inner  := Copy(Inner, i + 1, Length(Inner));
    end;
    Members := WithSemicolon(Inner);
  end;
end;

procedure TExpressCompiler.addGlobalType(Str: TStringArray; AName: string);
begin
  addGlobalType(Lines(Str), AName);
end;

procedure TExpressCompiler.addGlobalType(Typ: EExpressBaseType; AName: string);
begin
  addGlobalType(BaseTypeNames[Typ], AName);
end;

procedure TExpressCompiler.addClass(AName: string; Parent: string);
begin
  addGlobalType('type ' + Parent, AName);
end;

procedure TExpressCompiler.addClassConstructor(Obj, Params: string; Func: Pointer; IsOverload: Boolean);
begin
  addGlobalFunc('function ' + Obj + '.Create' + Params + ': ' + Obj + '; static; overload;', Func);
end;

// function T.Construct(..): T: a constructor of the class T
procedure TExpressCompiler.AddConstructor(Obj: Int32; const H: THeader; Func: Pointer);
var Native, T: string;
begin
  T := FDecls[Obj].ObjectName;
  FDecls[Obj].Members := FDecls[Obj].Members + ' constructor Create' + InParens(H.Params, '') + '; overload;';

  Native := NextName('Construct');
  AddText('procedure ' + Native + InParens('var _Obj: ' + T + '; _Func: Pointer', H.Params) + ';' + NativeName(@CallConstruct));
  AddText('constructor ' + T + '.Create' + InParens(H.Params, '') + '; begin ' +
          Native + CallArgs('Self, ' + PointerText(Func), H.ParamNames) + '; end;');
end;

// procedure T.Destroy
procedure TExpressCompiler.AddDestructor(Obj: Int32; Func: Pointer);
var Native, T: string;
begin
  T := FDecls[Obj].ObjectName;
  FDecls[Obj].Members := FDecls[Obj].Members + ' destructor Destroy;';

  Native := NextName('Destroy');
  AddText('procedure ' + Native + '(var _Obj: ' + T + ');' + NativeName(Func));
  AddText('destructor ' + T + '.Destroy; begin ' + Native + '(Self); end;');
end;

procedure TExpressCompiler.addGlobalFunc(Header: string; Value: Pointer);
var
  H: THeader;
  Obj: Int32;
begin
  H := ParseHeader(Header);
  if H.TypeName = '' then
    case LowerCase(H.Name) of
      '_write':   begin FWrite   := Value; Exit; end;
      '_writeln': begin FWriteLn := Value; Exit; end;
    end
  else if SameText(H.Name, 'Construct') or SameText(H.Name, 'Destroy') then
  begin
    Obj := FindObject(H.TypeName);
    if Obj >= 0 then
    begin
      if SameText(H.Name, 'Construct') then
        AddConstructor(Obj, H, Value)
      else
        AddDestructor(Obj, Value);
      Exit;
    end;
  end;
  if (FEventTypes <> nil) and AddEventFunc(WithSemicolon(Header), H, Value) then Exit;
  AddText(WithSemicolon(Header) + NativeName(Value));
end;

procedure TExpressCompiler.addGlobalFunc(Header: string; Value: Pointer; ABI: TFFIABI);
var Native: string;
begin
  Native := NativeName(Value); // ` external '!host' name 'N';`
  Native := StringReplace(Native, HOST_LIBRARY, HOST_FFI_LIBRARY, []);
  Insert(':' + IntToStr(Ord(ABI)) + ':' + ParseHeader(Header).Consts, Native, Length(Native) - 1);
  AddText(WithSemicolon(Header) + Native);
end;

procedure TExpressCompiler.addGlobalFunc(Header: string; Body: TStringArray);
begin
  AddText(WithSemicolon(Header) + LineEnding + WithSemicolon(Lines(Body)));
end;

procedure TExpressCompiler.addGlobalMethod(Header: string; AMethod, ASelf: Pointer);
var
  H: THeader;
  Native, Call: string;
begin
  H      := ParseHeader(Header);
  Native := NextName('Method');
  Call   := Native + CallArgs(PointerText(AMethod) + ', ' + PointerText(ASelf), H.ParamNames);
  if H.ResType <> '' then
  begin
    AddText('function ' + Native + InParens('_Func, _Self: Pointer', H.Params) + ': ' + H.ResType + ';' + NativeName(@CallMethod));
    Call := 'Result := ' + Call;
  end else
    AddText('procedure ' + Native + InParens('_Func, _Self: Pointer', H.Params) + ';' + NativeName(@CallMethod));
  AddText(WithSemicolon(Header) + ' begin ' + Call + '; end;');
end;

procedure TExpressCompiler.addGlobalMethod(Header: string; Value: TMethod);
begin
  addGlobalMethod(Header, Value.Code, Value.Data);
end;

procedure TExpressCompiler.addProperty(Obj, AName, Typ: string; ReadFunc, WriteFunc: Pointer);
begin
  if ReadFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + ': ' + Typ + ';', ReadFunc);
  if WriteFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + '(Value: ' + Typ + ');', WriteFunc);
end;

procedure TExpressCompiler.addPropertyIndexed(Obj, AName, Params, Typ: string; ReadFunc, WriteFunc: Pointer);
begin
  if ReadFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + '(' + Params + '): ' + Typ + ';', ReadFunc);
  if WriteFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + '(' + Params + '; Value: ' + Typ + ');', WriteFunc);
end;

// -----------------------------------------------------------------------------
//  Methods of the script that the host calls
// -----------------------------------------------------------------------------

type
  // The host's TMethod for a method of the script
  TNativeEvent = class(TObject)
    Compiler: TExpressCompiler;
    Method:   TExpressMethod;
    Runner:   TExpressRunner;
    Import:   TXprNativeImport;  // the parameters, Self first
    Structs:  Pointer;
    ResSize:  SizeInt;
    ResultLast: Boolean;
    Closure:  PFFIClosure;
    Code:     Pointer;
    Lock:     TRTLCriticalSection;
    constructor Create(ACompiler: TExpressCompiler; const AMethod: TExpressMethod; const Event: TExpressCompiler.TEventType);
    destructor Destroy; override;
    procedure Invoke(Ret: Pointer; Args: PPointerArray);
  end;

{$IFDEF EXPRESS}{$callbacks on}{$ENDIF} // C calls it
procedure InvokeEvent(var Cif: TFFICif; Ret: Pointer; Args: PPointerArray; Event: Pointer); cdecl;
begin
  TNativeEvent(Event).Invoke(Ret, Args);
end;
{$IFDEF EXPRESS}{$callbacks off}{$ENDIF}

constructor TNativeEvent.Create(ACompiler: TExpressCompiler; const AMethod: TExpressMethod; const Event: TExpressCompiler.TEventType);
var
  T: XType;
  Sig, WithSelf: XType_Method;
  Types: XTypeArray;
  Passing: TPassArgsBy;
  i: Int32;
begin
  inherited Create();
  InitCriticalSection(Lock);
  {$IF DEFINED(CPUI386) AND DEFINED(LINUX)}
  // (as of 3.4.6: it loses the closure's address in position independent code)
  if Event.ABI = FFI_REGISTER then
    raise xpException.CreateFmt('`%s`: libffi has no working callbacks of the register convention on 32-bit Linux, use cdecl', [Event.Name]);
  {$ENDIF}
  Compiler := ACompiler;
  Method   := AMethod;
  Runner   := TExpressRunner.Create(Compiler.Express);

  T := Compiler.Express.GetType(Event.Name);
  if not (T is XType_Lambda) then
    raise xpException.CreateFmt('`%s` is not a method type', [Event.Name]);
  Sig := XType_Lambda(T).FieldType('method') as XType_Method;

  Types   := nil;
  Passing := nil;
  SetLength(Types, Sig.RealParamcount + 1);
  SetLength(Passing, Length(Types));
  Types[0]   := Compiler.Express.GetType(xtPointer);
  Passing[0] := pbCopy;
  for i := 0 to Sig.RealParamcount - 1 do
  begin
    Types[i + 1]   := Sig.Params[i];
    Passing[i + 1] := Sig.Passing[i];
  end;
  WithSelf := XType_Method.Create('', Types, Passing, Sig.ReturnType, False);
  try
    WithSelf.RealParamcount := Length(Types);
    if not XprBuildHostImport(Import, nil, WithSelf, Event.ABI, Event.Consts, Structs) then
      raise xpException.CreateFmt('The host cannot call a `%s`', [Event.Name]);
    if Import.HasReturn then ResSize := Sig.ReturnType.Size();
    {$IFDEF CPUI386}
    // from left to right on the stack: the address of the result comes last
    ResultLast := Import.FPCResult and (Event.ABI in [FFI_REGISTER, FFI_PASCAL]);
    if ResultLast then
    begin
      for i := 1 to Import.ArgCount - 1 do
        Import.ArgTypes[i - 1] := Import.ArgTypes[i];
      Import.ArgTypes[Import.ArgCount - 1] := @ffi_type_pointer;
      if ffi_prep_cif(Import.Cif, Event.ABI, Import.ArgCount, Import.RetType, @Import.ArgTypes[0]) <> FFI_OK then
        raise xpException.CreateFmt('The host cannot call a `%s`', [Event.Name]);
    end;
    {$ENDIF}
  finally
    WithSelf.Free();
  end;

  Closure := ffi_closure_alloc(SizeOf(TFFIClosure), Code);
  if (Closure = nil) or (ffi_prep_closure_loc(Closure^, Import.Cif, @InvokeEvent, Self, Code) <> FFI_OK) then
    raise xpException.CreateFmt('Cannot make a callback for `%s`', [Event.Name]);
end;

destructor TNativeEvent.Destroy;
begin
  if Closure <> nil then ffi_closure_free(Closure);
  if Structs <> nil then FreeMem(Structs);
  Runner.Free();
  DoneCriticalSection(Lock);
  inherited Destroy();
end;

procedure TNativeEvent.Invoke(Ret: Pointer; Args: PPointerArray);
var
  All: array of Pointer;
  Value: array[0..1] of Int64;
  i, n, First: Int32;
begin
  Value[0] := 0;
  Value[1] := 0;
  All := nil;
  SetLength(All, Import.ExpressArgCount - 1 + Ord(Import.HasReturn));
  n := 0;
  First := Ord(Import.FPCResult and not ResultLast);
  if Import.FPCResult then
  begin
    // a method has Self before the address of the result
    if ResultLast then All[0] := PPointer(Args^[Import.ArgCount - 1])^
    else               All[0] := PPointer(Args^[1])^;
    n := 1;
  end
  else if Import.HasReturn then
  begin
    All[0] := @Value;
    n := 1;
  end;
  for i := 1 to Import.ExpressArgCount - 1 do
  begin
    if Import.IsRef[i] then All[n] := PPointer(Args^[First + i])^
    else                    All[n] := Args^[First + i];
    Inc(n);
  end;

  EnterCriticalSection(Lock);
  try
    // no exception goes through the host: the script ends with it
    if not Runner.Call(Method, All) then
      Compiler.Stop();
  finally
    LeaveCriticalSection(Lock);
  end;

  // (a whole register for a small integer)
  if Import.HasReturn and not Import.FPCResult then
    Move(Value, Ret^, Max(ResSize, SizeOf(Pointer)));
end;

procedure EventToMethod(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PMethod(Result)^ := TExpressCompiler(PPointer(Params^[1])^).EventToNative(PExpressMethod(Params^[0]), PInt32(Params^[2])^);
end;

procedure EventFromMethod(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PExpressMethod(Result)^ := TExpressCompiler(PPointer(Params^[1])^).EventFromNative(PMethod(Params^[0])^);
end;

function TExpressCompiler.EventToNative(Method: PExpressMethod; EventType: Int32): TMethod;
var
  i, k: Int32;
  Event: TNativeEvent;
  Same: Boolean;
begin
  Result.Code := nil;
  Result.Data := nil;
  if Method^.Entry = 0 then Exit;

  EnterCriticalSection(FLock);
  try
    Event := nil;
    for i := 0 to FEvents.Count - 1 do
    begin
      Event := TNativeEvent(FEvents[i]);
      Same  := (Event.Method.Entry = Method^.Entry) and (Event.Method.Count = Method^.Count);
      for k := 0 to Method^.Count - 1 do
        Same := Same and (Event.Method.Bound[k] = Method^.Bound[k]);
      if Same then Break;
      Event := nil;
    end;
    if Event = nil then
    begin
      Event := TNativeEvent.Create(Self, KeepMethod(Method)^, FEventTypes[EventType]);
      FEvents.Add(Event);
    end;
    Result.Code := Event.Code;
    Result.Data := Event;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function TExpressCompiler.EventFromNative(const Method: TMethod): TExpressMethod;
begin
  Result := Default(TExpressMethod);
  if FEvents.IndexOf(Method.Data) >= 0 then
  begin
    Result := TNativeEvent(Method.Data).Method;
    if Result.Owner <> nil then
      InterlockedIncrement(PLongInt(Result.Owner - 2 * SizeOf(SizeInt))^);
  end;
end;

function TExpressCompiler.KeepMethod(Method: Pointer): PExpressMethod;
begin
  if (Method = nil) or (PExpressMethod(Method)^.Entry = 0) then Exit(nil);
  New(Result);
  Result^ := PExpressMethod(Method)^;
  if Result^.Owner <> nil then
    InterlockedIncrement(PLongInt(Result^.Owner - 2 * SizeOf(SizeInt))^);
  EnterCriticalSection(FLock);
  SetLength(FKept, Length(FKept) + 1);
  FKept[High(FKept)] := Result;
  LeaveCriticalSection(FLock);
end;

function TExpressCompiler.FindEventType(const Name: string): Int32;
begin
  for Result := High(FEventTypes) downto 0 do
    if SameText(FEventTypes[Result].Name, Trim(Name)) then Exit;
  Result := -1;
end;

procedure TExpressCompiler.addGlobalType(Str, AName: string; ABI: TFFIABI);
var
  n: Int32;
begin
  addGlobalType(Str, AName);
  if Pos('of object', LowerCase(Str)) = 0 then Exit;
  if FEventTypes = nil then
    AddText('type ' + METHOD_NAME + ' = record Code, Data: Pointer; end;');
  n := Length(FEventTypes);
  SetLength(FEventTypes, n + 1);
  FEventTypes[n].Name   := AName;
  FEventTypes[n].ABI    := ABI;
  FEventTypes[n].Consts := ParseHeader(StringReplace(Trim(Str), '(', ' _(', [])).Consts;
  AddText('function _LapeTo' + AName + '(constref M: ' + AName + '; C: Pointer; T: Int32): ' + METHOD_NAME + ';' + NativeName(@EventToMethod));
  AddText('function _LapeFrom' + AName + '(constref M: ' + METHOD_NAME + '; C: Pointer): ' + AName + ';' + NativeName(@EventFromMethod));
end;

// A native that takes or returns a method that the host calls: it gets a
// TMethod, from a routine in between
function TExpressCompiler.AddEventFunc(const Header: string; const H: THeader; Value: Pointer): Boolean;
var
  P, Q, i, n, Colon, TypeEnd, Event, ResEvent: Int32;
  Part, NativeParams, Native, Call, Self_: string;
  Args: TStringArray;
begin
  Result := False;
  Args   := Copy(H.ParamNames);
  NativeParams := '';
  P := 1;
  n := 0;
  while P <= Length(H.Params) do
  begin
    Q       := ScanTo(H.Params, P, [';']);
    Part    := Copy(H.Params, P, Q - P);
    P       := Q + 1;
    Colon   := ScanTo(Part, 1, [':']);
    TypeEnd := ScanTo(Part, Colon + 1, ['=']);
    Event   := FindEventType(Copy(Part, Colon + 1, TypeEnd - Colon - 1));
    for i := 0 to Part.CountChar(',') do // (none in a default that matters here)
      if (Event >= 0) and (n + i <= High(Args)) then
        Args[n + i] := '_LapeTo' + FEventTypes[Event].Name + '(' + Args[n + i] + ', ' + PointerText(Self) + ', ' + IntToStr(Event) + ')';
    if Event >= 0 then
    begin
      Part   := Copy(Part, 1, Colon) + ' ' + METHOD_NAME;
      Result := True;
    end;
    Inc(n, Part.CountChar(',') + 1);
    if NativeParams <> '' then NativeParams += '; ';
    NativeParams += Trim(Part);
  end;
  ResEvent := FindEventType(H.ResType);
  if ResEvent >= 0 then Result := True;
  if not Result then Exit;

  Self_ := '';
  Call  := '';
  if (H.TypeName <> '') and (Pos('static;', LowerCase(StringReplace(Header, ' ', '', [rfReplaceAll]))) = 0) then
  begin
    Self_ := 'var _Self: ' + H.TypeName;
    Call  := 'Self';
  end;
  for i := 0 to High(Args) do
  begin
    if Call <> '' then Call += ', ';
    Call += Args[i];
  end;
  Native := NextName('Event');
  Call   := Native + '(' + Call + ')';
  if H.ResType = '' then
    AddText('procedure ' + Native + InParens(Self_, NativeParams) + ';' + NativeName(Value))
  else if ResEvent >= 0 then
  begin
    AddText('function ' + Native + InParens(Self_, NativeParams) + ': ' + METHOD_NAME + ';' + NativeName(Value));
    Call := 'Result := _LapeFrom' + FEventTypes[ResEvent].Name + '(' + Call + ', ' + PointerText(Self) + ')';
  end else
  begin
    AddText('function ' + Native + InParens(Self_, NativeParams) + ': ' + H.ResType + ';' + NativeName(Value));
    Call := 'Result := ' + Call;
  end;
  AddText(Header + ' begin ' + Call + '; end;');
end;

constructor TExpressCodeRunner.Create(ACompiler: TExpressCompiler);
begin
  inherited Create();
  FCompiler := ACompiler;
  FRunner   := TExpressRunner.Create(ACompiler.Express);
  FRunner.SetOnRuntimeError(@Self.HandleError);
end;

destructor TExpressCodeRunner.Destroy;
begin
  FRunner.Free();
  FError.Free();
  inherited Destroy();
end;

procedure TExpressCodeRunner.HandleError(const Msg: string; const DocPos: TDocPos; const Trace: string);
begin
  if FError <> nil then Exit;
  FError := FCompiler.ScriptError(Msg, DocPos, Trace);
end;

procedure TExpressCodeRunner.Run(Method: PExpressMethod; const Args: array of Pointer);
var E: xpException;
begin
  if (Method = nil) or FRunner.Call(Method^, Args) then Exit;
  E := FError;
  FError := nil;
  if E <> nil then raise E;
end;

procedure TExpressCodeRunner.Stop();
begin
  FRunner.Stop();
end;

// -----------------------------------------------------------------------------
//  Variables
// -----------------------------------------------------------------------------

function TExpressCompiler.AddVariable(const AName, AType, AValue: string): TExpressGlobalVar;
begin
  Result := TExpressGlobalVar.Create();
  Result.FName  := AName;
  Result.FType  := Trim(AType);
  while (Result.FType <> '') and (Result.FType[Length(Result.FType)] = ';') do // Lape lets it have one
    SetLength(Result.FType, Length(Result.FType) - 1);
  Result.FValue := AValue;
  AddText('');
  FDecls[High(FDecls)].Variable := Result;
end;

function TExpressCompiler.addGlobalVar(Typ: string; Value: Pointer; AName: string): TExpressGlobalVar;
begin
  if Value = nil then
    Result := AddVariable(AName, Typ, '')
  else
    Result := AddVariable(AName, Typ, NativeName(Value));
end;

function TExpressCompiler.addGlobalVar(Typ: EExpressBaseType; Value: Pointer; AName: string): TExpressGlobalVar;
begin
  Result := addGlobalVar(BaseTypeNames[Typ], Value, AName);
end;

function TExpressCompiler.addGlobalVar(Typ, Value, AName: string): TExpressGlobalVar;
begin
  if (FindObject(Typ) >= 0) and (Trim(Value) = '[]') then Value := '';
  if Trim(Value) <> '' then Value := ' = ' + Value + ';';
  Result := AddVariable(AName, Typ, Value);
end;

function TExpressCompiler.addGlobalVar(Value: Int32; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'Int32', ' = ' + IntToStr(Value) + ';');
end;

function TExpressCompiler.addGlobalVar(Value: UInt32; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'UInt32', ' = ' + IntToStr(Value) + ';');
end;

function TExpressCompiler.addGlobalVar(Value: Int64; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'Int64', ' = ' + IntToStr(Value) + ';');
end;

function TExpressCompiler.addGlobalVar(Value: UInt64; AName: string): TExpressGlobalVar;
begin
  // through its bits: a literal goes to High(Int64)
  Result := AddVariable(AName, 'UInt64', ' = UInt64(' + IntToStr(Int64(Value)) + ');');
end;

function TExpressCompiler.addGlobalVar(Value: Single; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'Single', ' = ' + FloatText(Value) + ';');
end;

function TExpressCompiler.addGlobalVar(Value: Double; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'Double', ' = ' + FloatText(Value) + ';');
end;

function TExpressCompiler.addGlobalVar(Value: Boolean; AName: string): TExpressGlobalVar;
const Names: array[Boolean] of string = ('False', 'True');
begin
  Result := AddVariable(AName, 'Boolean', ' = ' + Names[Value] + ';');
end;

function TExpressCompiler.addGlobalVar(Value: string; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'string', ' = ' + StringText(Value) + ';');
end;

function TExpressCompiler.addGlobalVar(Value: Pointer; AName: string): TExpressGlobalVar;
begin
  Result := AddVariable(AName, 'Pointer', ' = ' + PointerText(Value) + ';');
end;

// -----------------------------------------------------------------------------
//  Compiling and running
// -----------------------------------------------------------------------------

function TExpressCompiler.Declarations(First: Int32): string;
var
  i: Int32;
  Source: TStringList;
begin
  Source := TStringList.Create();
  try
    if FFirstDecl < 0 then // all of them
    begin
      Source.Add('{$mode lape}');
      if FExplicitSelf then Source.Add('{$explicitself on}');
      Source.Add(BaseDeclarations);
    end;
    for i := First to High(FDecls) do
      with FDecls[i] do
        if ObjectName <> '' then
          Source.Add('type ' + ObjectName + ' = class' + Parent + ' public ' + Members + ' end;')
        else if Variable <> nil then
        begin
          if Variable.FConstant and (Pos(' = ', Variable.FValue) = 1) then
            Source.Add('const ' + Variable.FName + ': ' + Variable.FType + Variable.FValue)
          else if Pos(' = ', Variable.FValue) = 1 then
            Source.Add('var ' + Variable.FName + ': ' + Variable.FType + Variable.FValue)
          else
            Source.Add('var ' + Variable.FName + ': ' + Variable.FType + ';' + Variable.FValue);
        end else
          Source.Add(Text);
    Result := Source.Text;
  finally
    Source.Free();
  end;
end;

procedure TExpressCompiler.SetPosition(const DocPos: TDocPos);
begin
  FTokenizer.FileName := DocPos.Document;
  FTokenizer.DocPos   := ToLapePos(DocPos);
end;

procedure AddNamed(var List: TExpressCompiler.TNamedFuncs; const Name: string; Func: TExpressPreprocessorFunc);
begin
  SetLength(List, Length(List) + 1);
  List[High(List)].Name := Name;
  List[High(List)].Func := Func;
end;

procedure TExpressCompiler.addPreprocessorMacro(Name: string; Func: TExpressPreprocessorFunc);
begin
  AddNamed(FMacros, Name, Func);
end;

procedure TExpressCompiler.addPreprocessorFunc(Name: string; Func: TExpressPreprocessorFunc);
begin
  AddNamed(FFuncs, Name, Func);
end;

// Again, without the position: it is given at the directive
procedure TExpressCompiler.RaiseDetail(E: Exception);
begin
  if (E is xpException) and (xpException(E).Detail <> '') then
    raise xpException.Create(xpException(E).Detail);
  raise xpException.Create(E.Message);
end;

function TExpressCompiler.CallNamed(const List: TNamedFuncs; const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean;
var i: Int32;
begin
  Value  := '';
  Result := False;
  for i := 0 to High(List) do
    if SameText(List[i].Name, Name) then
    begin
      SetPosition(DocPos);
      try
        Result := List[i].Func(Self, UpperCase(Name), Arg, Value);
      except
        on E: Exception do RaiseDetail(E);
      end;
      if not Result then
        raise xpException.Create('Cannot evaluate `' + Name + '(' + Arg + ')`');
      Exit(True);
    end;
end;

function TExpressCompiler.THooks.FindFile(const Name, FromFile: string): string;
begin
  Result := '';
  if not Assigned(Compiler.FOnFindFile) then Exit;
  Compiler.FTokenizer.FileName := FromFile;
  Result := Name;
  Compiler.FOnFindFile(Compiler, Result);
  if Result = Name then Result := '';
end;

function TExpressCompiler.THooks.Macro(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean;
begin
  Result := Compiler.CallNamed(Compiler.FMacros, Name, Arg, DocPos, Value);
end;

function TExpressCompiler.THooks.Func(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean;
begin
  Result := Compiler.CallNamed(Compiler.FFuncs, Name, Arg, DocPos, Value);
end;

function TExpressCompiler.THooks.Directive(const Name, Arg: string; const DocPos: TDocPos; out TextName, Text: string): Boolean;
var
  C: TExpressCompiler;
  Sources: ^THostSources;
  Before, i: Int32;
begin
  TextName := '';
  Text     := '';
  Result   := False;
  C        := Compiler;
  if not Assigned(C.FOnHandleDirective) or (DocPos.Document = DECLARATIONS_NAME) then Exit;
  C.SetPosition(DocPos);
  Before       := C.FFirstDecl;
  C.FFirstDecl := Length(C.FDecls);
  try
    try
      Result := C.FOnHandleDirective(C, Name, Arg, False, False);
    except
      on E: Exception do C.RaiseDetail(E);
    end;
    if Length(C.FDecls) = C.FFirstDecl then Exit;
    if Result then
      Text := C.Declarations(C.FFirstDecl)
    else
      C.DropDecls(C.FFirstDecl);
  finally
    C.FFirstDecl := Before;
  end;
  if not Result then Exit;

  // a source of its own, for errors in it
  Sources  := @C.FExpress.Context.HostSources;
  TextName := Trim(Name + ' ' + Arg);
  for i := 0 to High(Sources^) do
    if Sources^[i].Name = TextName then TextName := TextName + ' ';
  SetLength(Sources^, Length(Sources^) + 1);
  Sources^[High(Sources^)].Name := TextName;
  Sources^[High(Sources^)].Text := Text;
end;

procedure TExpressCompiler.HandleOutput(const Text: string; NewLine: Boolean);
var
  S: string;
  Args: array[0..0] of Pointer;
begin
  if Assigned(FOnWrite) then
    FOnWrite(Text, NewLine)
  else if FWrite <> nil then
  begin
    if Text <> '' then
    begin
      S := Text;
      Args[0] := @S;
      TExpressNative(FWrite)(PParamArray(@Args[0]), nil);
    end;
    if NewLine and (FWriteLn <> nil) then
      TExpressNative(FWriteLn)(PParamArray(@Args[0]), nil);
  end
  else if NewLine then
    System.WriteLn(Text)
  else
    System.Write(Text);
end;

// The first one is what Run raises. Threads of the script get here too.
procedure TExpressCompiler.HandleError(const Msg: string; const DocPos: TDocPos; const Trace: string);
begin
  if InterLockedExchange(FHasError, 1) <> 0 then Exit;
  FErrorMsg   := Msg;
  FErrorPos   := DocPos;
  FErrorTrace := Trace;
end;

procedure TExpressCompiler.HandleHint(const Diag: TDiagnostic);
begin
  FOnHint(Self, Diag.ToString(), ToLapePos(Diag.DocPos));
end;

procedure TExpressCompiler.RaiseScriptError();
begin
  if FHasError = 0 then Exit;
  FHasError := 0;
  raise ScriptError(FErrorMsg, FErrorPos, FErrorTrace);
end;

function TExpressCompiler.ScriptError(const Msg: string; const DocPos: TDocPos; const Trace: string): xpException;
begin
  Result := xpException.Create(DocPosStr(DocPos) + ': runtime error: ' + Msg);
  Result.Detail     := Msg;
  Result.DocPos     := ToLapePos(DocPos);
  Result.StackTrace := Trace;
end;

function TExpressCompiler.Compile(): Boolean;
var
  i, Decls, Natives: Int32;
  Error: xpException;
begin
  FExpress.ClearSources();
  for i := 0 to High(FNatives) do
    FExpress.AddNative(IntToStr(i), FNatives[i]);
  FExpress.AddSource(DECLARATIONS_NAME, Declarations(0));
  for i := 0 to High(FDelayed) do
    FExpress.AddSource(FDelayed[i].Name, FDelayed[i].Text);

  FExpress.OnOutput       := @Self.HandleOutput;
  FExpress.OnRuntimeError := @Self.HandleError;
  if Assigned(FOnHint) then
    FExpress.Context.OnDiagnostic := @Self.HandleHint;

  Decls   := Length(FDecls);
  Natives := Length(FNatives);
  FTokenizer.FileName := FFileName;
  try
    try
      FExpress.Compile(FScript, FFileName, xlPascal);
    except
      on E: ExpressError do
      begin
        Error := xpException.Create(E.Message);
        Error.Detail := E.Detail;
        Error.DocPos := ToLapePos(E.DocPos);
        raise Error;
      end;
    end;
  finally
    // what directives added was for this program
    DropDecls(Decls);
    SetLength(FNatives, Natives);
  end;
  Result := True;
end;

procedure TExpressCompiler.Run();
begin
  FHasError := 0;
  FExpress.Run();
  RaiseScriptError();
end;

procedure TExpressCompiler.CallProc(ProcName: string);
begin
  if FExpress.GetMethod(ProcName) = -1 then
    raise xpException.CreateFmt('CallProc: the script has no procedure `%s`', [ProcName]);
  FHasError := 0;
  FExpress.Call(ProcName, []);
  RaiseScriptError();
end;

procedure TExpressCompiler.Stop();
begin
  FExpress.Stop();
end;

procedure TExpressCompiler.Pause();
begin
  FExpress.Pause();
end;

procedure TExpressCompiler.Resume();
begin
  FExpress.Resume();
end;

function TExpressCompiler.isPaused(): Boolean;
begin
  Result := FExpress.IsPaused();
end;

function TExpressCompiler.NewObject(const AName: string; Instance: Pointer): Pointer;
begin
  Result := FExpress.NewObject(AName);
  PPointer(Result)^ := Instance;
end;

end.
