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
  TLapeCompiler, under the names they have there, on top of a TExpress.

  Every declaration is kept as the Pascal source it is given as. Compile puts
  them in front of the script (TExpress.AddSource), so an error in one is raised
  by Compile, not by the call that added it. The natives are Lape's: they are
  called with the same Params and Result.

  Lape's `object` is an Express class here. Its fields come first in it, so a
  native finds them where it did, behind a pointer to the variable. The host's
  `T.Construct` functions are the class's constructors, so `new T(...)` and
  `T.Create(...)` both call them, and its `T.Destroy` is the destructor. Only
  what makes an object by itself differs: NewObject, not a byte array.

  Scripts run in {$mode lape}: strings count from 1.
}
{$I header.inc}

interface

uses
  SysUtils, Classes,
  xpr.Types,
  xpr.Tokenizer,
  xpr.Errors,
  xpr.Express;

type
  lpString = string;

  ELapeBaseType = (
    ltUInt8, ltInt8, ltUInt16, ltInt16, ltUInt32, ltInt32, ltUInt64, ltInt64,
    ltSingle, ltDouble, ltBoolean, ltAnsiChar, ltAnsiString, ltPointer
  );

  TLapeDocPos = record
    Line, Col: Int32;    // from 1
    FileName: string;
  end;

  // From Compile and Run
  lpException = class(Exception)
  public
    DocPos: TLapeDocPos;
    Detail: string;      // the message without position and source line
    StackTrace: string;  // of an error of the script: the calls it came through
    Hint: string;
  end;

  // What addGlobalVar returns, to say more about the variable
  TLapeGlobalVar = class(TObject)
  private
    FName, FType, FValue: string;
    FConstant: Boolean;
  public
    property Name: string read FName;
    property isConstant: Boolean read FConstant write FConstant;
  end;

  TLapeHintEvent = procedure(Sender: TObject; const Msg: string; const DocPos: TLapeDocPos) of object;

  TLapeCompiler = class(TObject)
  protected type
    THeader = record
      Kind, TypeName, Name, Params, ResType: string;  // Params: without the parentheses
      ParamNames: TStringArray;
    end;
    // One declaration: its text, unless it is a variable or an object, whose
    // text depends on what is added later
    TDecl = record
      Text: string;
      Variable: TLapeGlobalVar;
      ObjectName, Parent, Members: string;
    end;
  protected
    FExpress: TExpress;
    FScript, FFileName: string;
    FDecls: array of TDecl;
    FDelayed: array of record Name, Text: string; end;
    FNatives: array of Pointer;
    FCount: Int32;
    FWrite, FWriteLn: Pointer;
    FOnWrite: TOutputEvent;
    FOnHint: TLapeHintEvent;
    FHasError: LongInt;
    FErrorMsg, FErrorTrace: string;
    FErrorPos: TDocPos;

    function  ParseHeader(const Header: string): THeader;
    function  FindObject(const Name: string): Int32;
    procedure AddText(const Text: string);
    function  AddVariable(const AName, AType, AValue: string): TLapeGlobalVar;
    function  NativeName(Addr: Pointer): string;
    function  NextName(const Prefix: string): string;
    procedure AddConstructor(Obj: Int32; const H: THeader; Func: Pointer);
    procedure AddDestructor(Obj: Int32; Func: Pointer);
    function  Declarations(): string;
    procedure HandleOutput(const Text: string; NewLine: Boolean);
    procedure HandleError(const Msg: string; const DocPos: TDocPos; const Trace: string);
    procedure HandleHint(const Diag: TDiagnostic);
    procedure RaiseScriptError();
  public
    constructor Create(const Script: lpString = ''; const FileName: lpString = '__main__'); virtual;
    destructor Destroy; override;

    procedure addBaseDefine(const AName: lpString); virtual;
    // code compiled where it stands between the other declarations
    procedure addGlobalCode(const ACode: lpString); virtual;
    procedure addDelayedCode(ACode: lpString; AFileName: lpString = ''; AfterCompilation: Boolean = True; IsGlobal: Boolean = True); overload; virtual;
    procedure addDelayedCode(ACode: TStringArray; AFileName: lpString = ''); overload; virtual;

    procedure addGlobalType(Str, AName: lpString); overload; virtual;
    procedure addGlobalType(Str: TStringArray; AName: lpString); overload; virtual;
    procedure addGlobalType(Typ: ELapeBaseType; AName: lpString); overload; virtual;
    // AName is a Parent, but not the other way around. A host's class instance
    // that the script holds as a pointer
    procedure addClass(AName: lpString; Parent: lpString = 'Pointer'); virtual;
    procedure addClassConstructor(Obj, Params: lpString; Func: Pointer; IsOverload: Boolean = False); virtual;

    procedure addGlobalFunc(Header: lpString; Value: Pointer); overload; virtual;
    procedure addGlobalFunc(Header: lpString; Body: TStringArray); overload; virtual;
    // ASelf is Params^[0], itself, as in Lape
    procedure addGlobalMethod(Header: lpString; AMethod, ASelf: Pointer); overload; virtual;
    procedure addGlobalMethod(Header: lpString; Value: TMethod); overload; virtual;
    procedure addProperty(Obj, AName, Typ: lpString; ReadFunc: Pointer; WriteFunc: Pointer = nil); virtual;
    procedure addPropertyIndexed(Obj, AName, Params, Typ: lpString; ReadFunc: Pointer; WriteFunc: Pointer = nil); virtual;

    // Typ, Value (nil: the script's own memory), Name
    function addGlobalVar(Typ: lpString; Value: Pointer; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Typ: ELapeBaseType; Value: Pointer; AName: lpString): TLapeGlobalVar; overload; virtual;
    // Value: source for it, or '[]' for an object there is none of yet
    function addGlobalVar(Typ, Value, AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: Int32; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: UInt32; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: Int64; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: UInt64; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: Single; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: Double; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: Boolean; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: lpString; AName: lpString): TLapeGlobalVar; overload; virtual;
    function addGlobalVar(Value: Pointer; AName: lpString): TLapeGlobalVar; overload; virtual;

    // Both raise a lpException
    function  Compile(): Boolean; virtual;
    procedure Run(); virtual;
    // Runs a procedure of the script without parameters, once it has run or while
    // it is paused
    procedure CallProc(ProcName: lpString); virtual;
    // From another thread. Run returns, no error
    procedure Stop(); virtual;
    // From another thread too, see TExpress.Pause. CallProc works meanwhile.
    procedure Pause(); virtual;
    procedure Resume(); virtual;
    function  isPaused(): Boolean; virtual;

    // A new object of a type that was added as `object`, for a native to
    // return: PPointer(Result)^ := Compiler.NewObject('TImage', Instance).
    // Instance goes into its first field.
    function NewObject(const AName: lpString; Instance: Pointer): Pointer; virtual;

    property Express: TExpress read FExpress;
    property Script: string read FScript write FScript;
    property FileName: string read FFileName write FFileName;

    // The script's output. The host's own `_Write` and `_WriteLn`, added with
    // `override` as in Lape, get it instead when there is no event.
    property OnWrite: TOutputEvent read FOnWrite write FOnWrite;
    property OnHint: TLapeHintEvent read FOnHint write FOnHint;
  end;

const
  LapeDelayedFlags: lpString = '';

implementation

uses
  xpr.Interpreter;

type
  TLapeNative = procedure(const Params: PParamArray; const Result: Pointer); cdecl;

const
  DECLARATIONS_NAME = '!lape';

  BaseTypeNames: array[ELapeBaseType] of string = (
    'UInt8', 'Int8', 'UInt16', 'Int16', 'UInt32', 'Int32', 'UInt64', 'Int64',
    'Single', 'Double', 'Boolean', 'AnsiChar', 'AnsiString', 'Pointer'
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
var Func: TLapeNative;
begin
  Pointer(Func) := PPointer(Params^[0])^;
  Params^[1] := PPointer(Params^[1])^;
  Func(PParamArray(@Params^[1]), Result);
end;

// A Construct function: its result is the new object, which is there already.
// Params are the object, the native, and what the script passed
procedure CallConstruct(const Params: PParamArray; const Result: Pointer); cdecl;
var Func: TLapeNative;
begin
  Pointer(Func) := PPointer(Params^[1])^;
  Func(PParamArray(@Params^[2]), Params^[0]);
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

function ToLapePos(const P: TDocPos): TLapeDocPos;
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

function TLapeCompiler.ParseHeader(const Header: string): THeader;
var
  P, Q, i: Int32;
  Part: string;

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

constructor TLapeCompiler.Create(const Script: lpString; const FileName: lpString);
begin
  inherited Create();
  FScript   := Script;
  FFileName := FileName;
  FExpress  := TExpress.Create();
end;

destructor TLapeCompiler.Destroy;
var i: Int32;
begin
  FExpress.Free();
  for i := 0 to High(FDecls) do
    FDecls[i].Variable.Free();
  inherited Destroy();
end;

procedure TLapeCompiler.AddText(const Text: string);
begin
  SetLength(FDecls, Length(FDecls) + 1);
  FDecls[High(FDecls)].Text := Text;
end;

function TLapeCompiler.FindObject(const Name: string): Int32;
begin
  for Result := High(FDecls) downto 0 do
    if (FDecls[Result].ObjectName <> '') and SameText(FDecls[Result].ObjectName, Name) then Exit;
  Result := -1;
end;

function TLapeCompiler.NextName(const Prefix: string): string;
begin
  Inc(FCount);
  Result := '_Lape' + Prefix + IntToStr(FCount);
end;

function TLapeCompiler.NativeName(Addr: Pointer): string;
begin
  SetLength(FNatives, Length(FNatives) + 1);
  FNatives[High(FNatives)] := Addr;
  Result := ' external ''!host'' name ''' + IntToStr(High(FNatives)) + ''';';
end;

procedure TLapeCompiler.addBaseDefine(const AName: lpString);
begin
  AddText('{$DEFINE ' + AName + '}');
end;

procedure TLapeCompiler.addGlobalCode(const ACode: lpString);
begin
  AddText(ACode);
end;

// Behind every other declaration, and before the script. (AfterCompilation and
// IsGlobal say when Lape runs its statements; here they run in order.)
procedure TLapeCompiler.addDelayedCode(ACode: lpString; AFileName: lpString; AfterCompilation: Boolean; IsGlobal: Boolean);
var
  i, n: Int32;
  Name: string;
begin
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

procedure TLapeCompiler.addDelayedCode(ACode: TStringArray; AFileName: lpString);
begin
  addDelayedCode(Lines(ACode), AFileName);
end;

procedure TLapeCompiler.addGlobalType(Str, AName: lpString);
var
  S, Inner: string;
  i: Int32;
begin
  S := WithSemicolon(Str);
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
    raise lpException.CreateFmt('Object `%s` has no end: `%s`', [AName, Str]);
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

procedure TLapeCompiler.addGlobalType(Str: TStringArray; AName: lpString);
begin
  addGlobalType(Lines(Str), AName);
end;

procedure TLapeCompiler.addGlobalType(Typ: ELapeBaseType; AName: lpString);
begin
  addGlobalType(BaseTypeNames[Typ], AName);
end;

procedure TLapeCompiler.addClass(AName: lpString; Parent: lpString);
begin
  addGlobalType('type ' + Parent, AName);
end;

procedure TLapeCompiler.addClassConstructor(Obj, Params: lpString; Func: Pointer; IsOverload: Boolean);
begin
  addGlobalFunc('function ' + Obj + '.Create' + Params + ': ' + Obj + '; static; overload;', Func);
end;

// function T.Construct(..): T: a constructor of the class T
procedure TLapeCompiler.AddConstructor(Obj: Int32; const H: THeader; Func: Pointer);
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
procedure TLapeCompiler.AddDestructor(Obj: Int32; Func: Pointer);
var Native, T: string;
begin
  T := FDecls[Obj].ObjectName;
  FDecls[Obj].Members := FDecls[Obj].Members + ' destructor Destroy;';

  Native := NextName('Destroy');
  AddText('procedure ' + Native + '(var _Obj: ' + T + ');' + NativeName(Func));
  AddText('destructor ' + T + '.Destroy; begin ' + Native + '(Self); end;');
end;

procedure TLapeCompiler.addGlobalFunc(Header: lpString; Value: Pointer);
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
  AddText(WithSemicolon(Header) + NativeName(Value));
end;

procedure TLapeCompiler.addGlobalFunc(Header: lpString; Body: TStringArray);
begin
  AddText(WithSemicolon(Header) + LineEnding + WithSemicolon(Lines(Body)));
end;

procedure TLapeCompiler.addGlobalMethod(Header: lpString; AMethod, ASelf: Pointer);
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

procedure TLapeCompiler.addGlobalMethod(Header: lpString; Value: TMethod);
begin
  addGlobalMethod(Header, Value.Code, Value.Data);
end;

procedure TLapeCompiler.addProperty(Obj, AName, Typ: lpString; ReadFunc, WriteFunc: Pointer);
begin
  if ReadFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + ': ' + Typ + ';', ReadFunc);
  if WriteFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + '(Value: ' + Typ + ');', WriteFunc);
end;

procedure TLapeCompiler.addPropertyIndexed(Obj, AName, Params, Typ: lpString; ReadFunc, WriteFunc: Pointer);
begin
  if ReadFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + '(' + Params + '): ' + Typ + ';', ReadFunc);
  if WriteFunc <> nil then
    addGlobalFunc('property ' + Obj + '.' + AName + '(' + Params + '; Value: ' + Typ + ');', WriteFunc);
end;

// -----------------------------------------------------------------------------
//  Variables
// -----------------------------------------------------------------------------

function TLapeCompiler.AddVariable(const AName, AType, AValue: string): TLapeGlobalVar;
begin
  Result := TLapeGlobalVar.Create();
  Result.FName  := AName;
  Result.FType  := AType;
  Result.FValue := AValue;
  AddText('');
  FDecls[High(FDecls)].Variable := Result;
end;

function TLapeCompiler.addGlobalVar(Typ: lpString; Value: Pointer; AName: lpString): TLapeGlobalVar;
begin
  if Value = nil then
    Result := AddVariable(AName, Typ, '')
  else
    Result := AddVariable(AName, Typ, NativeName(Value));
end;

function TLapeCompiler.addGlobalVar(Typ: ELapeBaseType; Value: Pointer; AName: lpString): TLapeGlobalVar;
begin
  Result := addGlobalVar(BaseTypeNames[Typ], Value, AName);
end;

function TLapeCompiler.addGlobalVar(Typ, Value, AName: lpString): TLapeGlobalVar;
begin
  if (FindObject(Typ) >= 0) and (Trim(Value) = '[]') then Value := '';
  if Trim(Value) <> '' then Value := ' = ' + Value + ';';
  Result := AddVariable(AName, Typ, Value);
end;

function TLapeCompiler.addGlobalVar(Value: Int32; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'Int32', ' = ' + IntToStr(Value) + ';');
end;

function TLapeCompiler.addGlobalVar(Value: UInt32; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'UInt32', ' = ' + IntToStr(Value) + ';');
end;

function TLapeCompiler.addGlobalVar(Value: Int64; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'Int64', ' = ' + IntToStr(Value) + ';');
end;

function TLapeCompiler.addGlobalVar(Value: UInt64; AName: lpString): TLapeGlobalVar;
begin
  // through its bits: a literal goes to High(Int64)
  Result := AddVariable(AName, 'UInt64', ' = UInt64(' + IntToStr(Int64(Value)) + ');');
end;

function TLapeCompiler.addGlobalVar(Value: Single; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'Single', ' = ' + FloatText(Value) + ';');
end;

function TLapeCompiler.addGlobalVar(Value: Double; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'Double', ' = ' + FloatText(Value) + ';');
end;

function TLapeCompiler.addGlobalVar(Value: Boolean; AName: lpString): TLapeGlobalVar;
const Names: array[Boolean] of string = ('False', 'True');
begin
  Result := AddVariable(AName, 'Boolean', ' = ' + Names[Value] + ';');
end;

function TLapeCompiler.addGlobalVar(Value: lpString; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'string', ' = ' + StringText(Value) + ';');
end;

function TLapeCompiler.addGlobalVar(Value: Pointer; AName: lpString): TLapeGlobalVar;
begin
  Result := AddVariable(AName, 'Pointer', ' = ' + PointerText(Value) + ';');
end;

// -----------------------------------------------------------------------------
//  Compiling and running
// -----------------------------------------------------------------------------

function TLapeCompiler.Declarations(): string;
var
  i: Int32;
  Source: TStringList;
begin
  Source := TStringList.Create();
  try
    Source.Add('{$mode lape}');
    Source.Add(BaseDeclarations);
    for i := 0 to High(FDecls) do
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

procedure TLapeCompiler.HandleOutput(const Text: string; NewLine: Boolean);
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
      TLapeNative(FWrite)(PParamArray(@Args[0]), nil);
    end;
    if NewLine and (FWriteLn <> nil) then
      TLapeNative(FWriteLn)(PParamArray(@Args[0]), nil);
  end
  else if NewLine then
    System.WriteLn(Text)
  else
    System.Write(Text);
end;

// The first one is what Run raises. Threads of the script get here too.
procedure TLapeCompiler.HandleError(const Msg: string; const DocPos: TDocPos; const Trace: string);
begin
  if InterLockedExchange(FHasError, 1) <> 0 then Exit;
  FErrorMsg   := Msg;
  FErrorPos   := DocPos;
  FErrorTrace := Trace;
end;

procedure TLapeCompiler.HandleHint(const Diag: TDiagnostic);
begin
  FOnHint(Self, Diag.ToString(), ToLapePos(Diag.DocPos));
end;

procedure TLapeCompiler.RaiseScriptError();
var E: lpException;
begin
  if FHasError = 0 then Exit;
  FHasError := 0;
  E := lpException.Create(DocPosStr(FErrorPos) + ': runtime error: ' + FErrorMsg);
  E.Detail     := FErrorMsg;
  E.DocPos     := ToLapePos(FErrorPos);
  E.StackTrace := FErrorTrace;
  raise E;
end;

function TLapeCompiler.Compile(): Boolean;
var
  i: Int32;
  Error: lpException;
begin
  FExpress.ClearSources();
  for i := 0 to High(FNatives) do
    FExpress.AddNative(IntToStr(i), FNatives[i]);
  FExpress.AddSource(DECLARATIONS_NAME, Declarations());
  for i := 0 to High(FDelayed) do
    FExpress.AddSource(FDelayed[i].Name, FDelayed[i].Text);

  FExpress.OnOutput       := @Self.HandleOutput;
  FExpress.OnRuntimeError := @Self.HandleError;
  if Assigned(FOnHint) then
    FExpress.Context.OnDiagnostic := @Self.HandleHint;

  try
    FExpress.Compile(FScript, FFileName, xlPascal);
  except
    on E: ExpressError do
    begin
      Error := lpException.Create(E.Message);
      Error.Detail := E.Detail;
      Error.DocPos := ToLapePos(E.DocPos);
      raise Error;
    end;
  end;
  Result := True;
end;

procedure TLapeCompiler.Run();
begin
  FHasError := 0;
  FExpress.Run();
  RaiseScriptError();
end;

procedure TLapeCompiler.CallProc(ProcName: lpString);
begin
  if FExpress.GetMethod(ProcName) = -1 then
    raise lpException.CreateFmt('CallProc: the script has no procedure `%s`', [ProcName]);
  FHasError := 0;
  FExpress.Call(ProcName, []);
  RaiseScriptError();
end;

procedure TLapeCompiler.Stop();
begin
  FExpress.Stop();
end;

procedure TLapeCompiler.Pause();
begin
  FExpress.Pause();
end;

procedure TLapeCompiler.Resume();
begin
  FExpress.Resume();
end;

function TLapeCompiler.isPaused(): Boolean;
begin
  Result := FExpress.IsPaused();
end;

function TLapeCompiler.NewObject(const AName: lpString; Instance: Pointer): Pointer;
begin
  Result := FExpress.NewObject(AName);
  PPointer(Result)^ := Instance;
end;

end.
