unit testlape;
{
  Express under a host written for Lape: a small one that binds as Simba does,
  through xpr.Lape. Its natives have Simba's form, down to the double pointer
  that an object's natives go through.
}
{$i header.inc}
{$IF DEFINED(CPUI386) AND DEFINED(LINUX)}{$DEFINE I386_CDECL}{$ENDIF}

interface

function RunLapeTests(): Int32;

implementation

uses
  SysUtils, Classes,
  {$IFDEF UNIX}dynlibs,{$ENDIF}
  xpr.libffi,
  xpr.Types,
  xpr.Express,
  xpr.Lape;

type
  // stands for TSimbaImage
  THostImage = class(TObject)
    Width, Height: Int32;
    constructor Create(AWidth, AHeight: Int32);
    destructor Destroy; override;
  end;
  PHostImage   = ^THostImage;
  PPHostImage  = ^PHostImage;

  THostLock = class(TObject)
    Count: Int32;
  end;
  PHostLock = ^THostLock;

  TPoint = record X, Y: Int32; end;
  PPoint = ^TPoint;
  TPointArray = array of TPoint;
  PPointArray = ^TPointArray;

  // Methods of the script that the host calls. In cdecl where 32-bit Linux
  // would have `register`: its libffi crashes in a closure of that convention.
  TJoinEvent  = function(N: Integer; const Text: String; P: TPoint): String of object; {$IFDEF I386_CDECL}cdecl;{$ENDIF}
  TCountEvent = function(N: Integer; Value: Double): Integer of object; {$IFDEF I386_CDECL}cdecl;{$ENDIF}

const
  EVENT_ABI = {$IFDEF I386_CDECL}FFI_CDECL{$ELSE}FFI_DEFAULT_ABI{$ENDIF};

type
  PStringArray = ^TStringArray;

  // a set within a record: both sides must have it in the same size
  THostAlign = set of (haLeft, haCenter, haRight);
  PHostAlign = ^THostAlign;
  TTextStyle = packed record Align: THostAlign; Size: Byte; end;
  PTextStyle = ^TTextStyle;

  // Simba's TSimbaScriptPlugin in short. The library is plugin/testplugin.lpr
  TPlugin = class(TObject)
    Handle: TLibHandle;
    destructor Destroy; override;
    constructor Create(const FileName: string);
    procedure Import(Compiler: TExpressCompiler);
  end;

  THost = class(TObject)
    Title: string;
    Loaded: Int32;     // the {$loadlib}s
    Plugin: TPlugin;
    function  HandleDirective(Sender: TExpressCompiler; Directive, Argument: string; InPeek, InIgnore: Boolean): Boolean;
    procedure FindFile(Sender: TExpressCompiler; var FileName: string);
    function  Macro(Sender: TExpressCompiler; Name, Argument: string; out Value: string): Boolean;
    function  Func(Sender: TExpressCompiler; Name, Argument: string; out Value: string): Boolean;
    procedure Hint(Sender: TObject; const Msg: string; const DocPos: TExpressDocPos);
  end;

  TStopper = class(TThread)
    Compiler: TExpressCompiler;
    procedure Execute; override;
  end;

  TWorker = class(TThread)
    Method: PExpressMethod;
    Param: Int32;
    Error: string;
    procedure Execute; override;
  end;

  TPauser = class(TThread)
    Compiler: TExpressCompiler;
    StoodStill, WentOn: Boolean;
    procedure Execute; override;
  end;

var
  Output: string;         // what the script wrote
  Images: Int32;          // how many are alive
  Speed: Int32 = 10;      // a variable of the host's
  Counter: TMethod;       // an event that the script set
  Compiler: TExpressCompiler;
  Failed: Int32;

constructor THostImage.Create(AWidth, AHeight: Int32);
begin
  Width  := AWidth;
  Height := AHeight;
  Inc(Images);
end;

destructor THostImage.Destroy;
begin
  Dec(Images);
  inherited Destroy();
end;

procedure THost.Hint(Sender: TObject; const Msg: string; const DocPos: TExpressDocPos);
begin
  Output += 'hint at ' + IntToStr(DocPos.Line) + LineEnding;
end;

constructor TPlugin.Create(const FileName: string);
begin
  Handle := LoadLibrary(FileName);
  if Handle = NilHandle then
    raise Exception.Create('Plugin "' + FileName + '" not found');
end;

destructor TPlugin.Destroy;
begin
  FreeLibrary(Handle);
  inherited Destroy();
end;

procedure TPlugin.Import(Compiler: TExpressCompiler);
type
  TCount  = function: Int32; cdecl;
  TInfo   = function(Index: Int32; var Address: Pointer; var Header: PChar): Int32; cdecl;
  TType   = function(Index: Int32; var Name, Str: PChar): Int32; cdecl;
  TCode   = procedure(var Code: PChar); cdecl;
  TMemory = procedure(MemoryManager: TMemoryManager); cdecl;
var
  A, B: PChar;
  Addr: Pointer;
  Header: string;
  i: Int32;
  Memory: TMemoryManager;
begin
  GetMemoryManager(Memory);
  TMemory(GetProcAddress(Handle, 'SetPluginMemManager'))(Memory);

  A := StrAlloc(4096);
  B := StrAlloc(4096);
  for i := 0 to TCount(GetProcAddress(Handle, 'GetTypeCount'))() - 1 do
  begin
    TType(GetProcAddress(Handle, 'GetTypeInfo'))(i, A, B);
    Compiler.addGlobalType(B, A);
  end;
  for i := 0 to TCount(GetProcAddress(Handle, 'GetFunctionCount'))() - 1 do
  begin
    TInfo(GetProcAddress(Handle, 'GetFunctionInfo'))(i, Addr, A);
    Header := A;
    if Header.EndsWith('native;') then
      Compiler.addGlobalFunc(Copy(Header, 1, Length(Header) - 7), Addr)
    else
      Compiler.addGlobalFunc(Header, Addr, FFI_CDECL);
  end;
  TCode(GetProcAddress(Handle, 'GetCode'))(A);
  Compiler.pushCode(A);
  StrDispose(A);
  StrDispose(B);
end;

function Within(const A, B: Int32): Int32; cdecl;
begin
  Result := A * 1000 + B;
end;

procedure _Seven(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := 7;
end;

// {$loadlib name}, and {$give name} for one without a library
function THost.HandleDirective(Sender: TExpressCompiler; Directive, Argument: string; InPeek, InIgnore: Boolean): Boolean;
begin
  Result := True;
  case UpperCase(Directive) of
    'LOADLIB':
      begin
        Inc(Loaded);
        Plugin := TPlugin.Create('plugin' + DirectorySeparator + Argument + '.plugin');
        Plugin.Import(Sender);
      end;
    'GIVE':
      begin
        if Argument = '' then
          raise Exception.Create('give what?');
        Sender.addGlobalType('record N: Int32; end', 'T' + Argument);
        Sender.addGlobalFunc('function ' + Argument + '(const A, B: Int32): Int32;', @Within, FFI_CDECL);
        Sender.addGlobalFunc('function Seven' + Argument + ': Int32;', @_Seven);
        Sender.addGlobalVar(5, Argument + 'Five').isConstant := True;
        Sender.addBaseDefine('HAS' + Argument);
        Sender.pushCode('function ' + Argument + 'More(R: T' + Argument + '): Int32; begin Result := R.N + ' + Argument + 'Five; end;');
      end;
    'PACKED':
      begin
        Sender.addGlobalType('packed record A: Byte; B: Int32; end', 'TOdd');
        Sender.addGlobalFunc('procedure Odd(A: TOdd);', @Within, FFI_CDECL);
      end;
    'BADCODE': Sender.pushCode('function Bad: Int32;'#10'begin'#10'  Result := Nope;'#10'end;');
  else
    Result := False;
  end;
end;

procedure THost.FindFile(Sender: TExpressCompiler; var FileName: string);
begin
  if FileName = 'library' then FileName := 'hooks/lib.simba';
end;

function THost.Macro(Sender: TExpressCompiler; Name, Argument: string; out Value: string): Boolean;
begin
  Result := Argument <> 'bad';
  if Name = 'SHOW' then
    Value := 'procedure Show; begin WriteLn(''' + Argument + ', ' + ExtractFileName(Sender.Tokenizer.FileName) + ' ' + IntToStr(Sender.DocPos.Line) + '''); end;'
  else
    Value := '''' + Argument + '''';
end;

function THost.Func(Sender: TExpressCompiler; Name, Argument: string; out Value: string): Boolean;
begin
  Value  := BoolToStr(Argument = 'yes', 'True', 'False');
  Result := Argument <> 'bad';
end;

// The script sets Speed: until then it is still being compiled, however long
// that takes on this machine, and there is nothing to stop.
procedure WaitForScript();
var Since: QWord;
begin
  Since := GetTickCount64();
  while (Speed = 0) and (GetTickCount64() - Since < 60000) do Sleep(5);
end;

// Pauses the script, looks if it stands still, calls into it, and lets it go
procedure TPauser.Execute;
var Before: Int32;
begin
  WaitForScript();
  Sleep(50);
  Compiler.Pause();
  Sleep(50);
  Before := Speed;
  Compiler.CallProc('_CallOnPause');
  Sleep(50);
  StoodStill := Compiler.isPaused() and (Speed = Before) and (Before > 0);
  Compiler.Resume();
  Sleep(50);
  WentOn := Speed <> Before;
  Compiler.Pause();
  Sleep(20);
  Compiler.Stop();
end;

procedure TWorker.Execute;
var Runner: TExpressCodeRunner;
begin
  Runner := TExpressCodeRunner.Create(Compiler);
  try
    try
      Runner.Run(Method, [@Param]);
    except
      on E: Exception do Error := E.Message;
    end;
  finally
    Runner.Free();
  end;
end;

procedure TStopper.Execute;
begin
  WaitForScript();
  Sleep(50);
  Compiler.Stop();
end;

// ----------------------------------------------------------------------------
//  Natives

procedure _Write(const Params: PParamArray); cdecl;
begin
  Output += PAnsiString(Params^[0])^;
end;

procedure _WriteLn(const Params: PParamArray); cdecl;
begin
  Output += LineEnding;
end;

procedure _PointAddTo(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Inc(PPoint(Params^[0])^.X, 100 * PPoint(Params^[1])^.X);
  Inc(PPoint(Params^[0])^.Y, 100 * PPoint(Params^[1])^.Y);
  PPoint(Result)^ := PPoint(Params^[0])^;
end;

procedure _Turn(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  with PTextStyle(Params^[0])^ do
  begin
    Align := Align + PHostAlign(Params^[1])^;
    Inc(Size);
  end;
end;

procedure _SumBytes(const Params: PParamArray; const Result: Pointer); cdecl;
var i: Int32;
begin
  PInt32(Result)^ := 0;
  for i := 0 to PInt32(Params^[1])^ - 1 do
    Inc(PInt32(Result)^, PByte(Params^[0])[i]);
end;

procedure _PointAdd(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PPoint(Result)^.X := PPoint(Params^[0])^.X + PPoint(Params^[1])^.X;
  PPoint(Result)^.Y := PPoint(Params^[0])^.Y + PPoint(Params^[1])^.Y;
end;

procedure _PointOffset(const Params: PParamArray); cdecl;
begin
  Inc(PPoint(Params^[0])^.X, PInt32(Params^[1])^);
  Inc(PPoint(Params^[0])^.Y, PInt32(Params^[1])^);
end;

procedure _PointLen_Read(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := Abs(PPoint(Params^[0])^.X) + Abs(PPoint(Params^[0])^.Y);
end;

procedure _PointLen_Write(const Params: PParamArray); cdecl;
begin
  PPoint(Params^[0])^.X := PInt32(Params^[1])^;
  PPoint(Params^[0])^.Y := 0;
end;

procedure _PointCoord_Read(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  if PInt32(Params^[1])^ = 0 then PInt32(Result)^ := PPoint(Params^[0])^.X
  else                            PInt32(Result)^ := PPoint(Params^[0])^.Y;
end;

procedure _PointCoord_Write(const Params: PParamArray); cdecl;
begin
  if PInt32(Params^[1])^ = 0 then PPoint(Params^[0])^.X := PInt32(Params^[2])^
  else                            PPoint(Params^[0])^.Y := PInt32(Params^[2])^;
end;

procedure _Diagonal(const Params: PParamArray; const Result: Pointer); cdecl;
var i: Int32;
begin
  SetLength(PPointArray(Result)^, PInt32(Params^[0])^);
  for i := 0 to High(PPointArray(Result)^) do
  begin
    PPointArray(Result)^[i].X := i;
    PPointArray(Result)^[i].Y := i;
  end;
end;

procedure _Split(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PStringArray(Result)^ := PAnsiString(Params^[0])^.Split([PAnsiString(Params^[1])^]);
end;

procedure _Pos(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := Pos(PAnsiString(Params^[0])^, PAnsiString(Params^[1])^);
end;

procedure _Bounds(const Params: PParamArray); cdecl;
begin
  PInt32(Params^[1])^ := -PInt32(Params^[0])^;
  PInt32(Params^[2])^ := PInt32(Params^[0])^;
end;

procedure _Ticks(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := 1234567890123;
end;

procedure _Fail(const Params: PParamArray); cdecl;
begin
  raise Exception.Create('the host says no: ' + PAnsiString(Params^[0])^);
end;

procedure _StringInArray(const Params: PParamArray; const Result: Pointer); cdecl;
var S: string;
begin
  PBoolean(Result)^ := False;
  for S in PStringArray(Params^[1])^ do
    if S = PAnsiString(Params^[0])^ then PBoolean(Result)^ := True;
end;

// Self is the host's
procedure _GetTitle(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PAnsiString(Result)^ := THost(Params^[0]).Title + PAnsiString(Params^[1])^;
end;

procedure _SetTitle(const Params: PParamArray); cdecl;
begin
  THost(Params^[0]).Title := PAnsiString(Params^[1])^;
end;

procedure _Image_Construct1(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PPHostImage(Result)^^ := THostImage.Create(1, 1);
end;

procedure _Image_Construct2(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PPHostImage(Result)^^ := THostImage.Create(PInt32(Params^[0])^, PInt32(Params^[1])^);
end;

procedure _Image_Destroy(const Params: PParamArray); cdecl;
begin
  FreeAndNil(PPHostImage(Params^[0])^^);
end;

procedure _Image_Width_Read(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := PPHostImage(Params^[0])^^.Width;
end;

procedure _Image_Resize(const Params: PParamArray); cdecl;
begin
  PPHostImage(Params^[0])^^.Width  := PInt32(Params^[1])^;
  PPHostImage(Params^[0])^^.Height := PInt32(Params^[2])^;
end;

procedure _Image_Area(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  with PPHostImage(Params^[0])^^ do
    PInt32(Result)^ := Width * Height;
end;

procedure _Image_Copy(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  with PPHostImage(Params^[0])^^ do
    PPointer(PPointer(Result)^)^ := THostImage.Create(Width, Height);
end;

procedure _Lock_Create(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PHostLock(Result)^ := THostLock.Create();
end;

procedure _Lock_Enter(const Params: PParamArray); cdecl;
begin
  Inc(PHostLock(Params^[0])^.Count);
end;

procedure _Lock_Count(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := PHostLock(Params^[0])^.Count;
end;

// two objects in an array: they are the host's to make
procedure _Images(const Params: PParamArray; const Result: Pointer); cdecl;
type
  PPointers = ^TPointers;
  TPointers = array of Pointer;
begin
  SetLength(PPointers(Result)^, 2);
  PPointers(Result)^[0] := Compiler.NewObject('TImage', THostImage.Create(2, 3));
  PPointers(Result)^[1] := Compiler.NewObject('TImage', THostImage.Create(4, 5));
end;

procedure _Join(const Params: PParamArray; const Result: Pointer); cdecl;
var P: TPoint;
begin
  P.X := 7; P.Y := 8;
  PAnsiString(Result)^ := '<' + TJoinEvent(PMethod(Params^[0])^)(5, PAnsiString(Params^[1])^, P) + '>';
end;

procedure _SetCounter(const Params: PParamArray); cdecl;
begin
  Counter := PMethod(Params^[0])^;
end;

procedure _GetCounter(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PMethod(Result)^ := Counter;
end;

procedure _Count(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  if Counter.Code = nil then PInt32(Result)^ := -1
  else PInt32(Result)^ := TCountEvent(Counter)(PInt32(Params^[0])^, 2.5);
end;

// runs the method in a thread, and waits for it
procedure _InThread(const Params: PParamArray); cdecl;
var Worker: TWorker;
begin
  Worker := TWorker.Create(True);
  Worker.Method := Compiler.KeepMethod(Params^[0]);
  Worker.Param  := PInt32(Params^[1])^;
  Worker.Start();
  Worker.WaitFor();
  if Worker.Error <> '' then Output += 'error: ' + Worker.Error + '|';
  Worker.Free();
end;

procedure _BaseClass_Free(const Params: PParamArray); cdecl;
begin
  FreeAndNil(PHostLock(Params^[0])^);
end;

// ----------------------------------------------------------------------------
//  The host

procedure Import(Host: THost);
begin
  with Compiler do
  begin
    addBaseDefine('FAKESIMBA');

    addGlobalType('Int32', 'TColor');
    addGlobalType('record X, Y: Integer; end', 'TPoint');
    addGlobalType('array of TPoint', 'TPointArray');
    addGlobalType('(LEFT, RIGHT)', 'EMouseButton');
    addGlobalType('set of enum(LEFT, CENTER, RIGHT)', 'EAlign');
    addGlobalType('packed record Align: EAlign; Size: Byte; end', 'TTextStyle');
    addGlobalFunc('procedure Turn(var Style: TTextStyle; Add: EAlign)', @_Turn);
    addGlobalFunc('function SumBytes(constref Buffer; Count: Integer): Integer', @_SumBytes);

    addGlobalFunc('procedure _Write(S: String); override', @_Write);
    addGlobalFunc('procedure _WriteLn; override', @_WriteLn);

    addGlobalFunc('operator + (Left, Right: TPoint): TPoint', @_PointAdd);
    addGlobalFunc('operator += (var Left: TPoint; Right: TPoint): TPoint', @_PointAddTo);
    addGlobalFunc('operator in(Left: String; Right: array of String): Boolean', @_StringInArray);
    addGlobalFunc('procedure TPoint.Offset(N: Integer = 5);', @_PointOffset);
    addProperty('TPoint', 'Len', 'Integer', @_PointLen_Read, @_PointLen_Write);
    addPropertyIndexed('TPoint', 'Coord', 'Index: Integer', 'Integer', @_PointCoord_Read, @_PointCoord_Write);

    addGlobalFunc('function Diagonal(N: Integer): TPointArray;', @_Diagonal);
    addGlobalFunc('function SplitText(constref Text: String; const Sep: String = '',''): TStringArray;', @_Split);
    addGlobalFunc('function PosText(Sub, Text: String): Integer;', @_Pos);
    addGlobalFunc('procedure Bounds(N: Integer; out Lo, Hi: Integer);', @_Bounds);
    addGlobalFunc('function Ticks: Int64;', @_Ticks);
    addGlobalFunc('procedure Fail(Why: String);', @_Fail);

    addGlobalMethod('function GetTitle(Suffix: String = ''!''): String;', @_GetTitle, Host);
    addGlobalMethod('procedure SetTitle(Value: String)', @_SetTitle, Host);

    // an object, as LapeObjectImport adds it
    addGlobalType('object {%CODETOOLS OFF} Instance: Pointer; DontManage: Boolean; {%CODETOOLS ON} end;', 'TImage');
    addGlobalFunc('function TImage.Construct: TImage; static; overload;', @_Image_Construct1);
    addGlobalFunc('function TImage.Construct(Width, Height: Integer): TImage; static; overload', @_Image_Construct2);
    addGlobalFunc('procedure TImage.Destroy;', @_Image_Destroy);
    addProperty('TImage', 'Width', 'Integer', @_Image_Width_Read);
    addGlobalFunc('procedure TImage.Resize(W, H: Integer);', @_Image_Resize);
    addGlobalFunc('function TImage.Area: Integer;', @_Image_Area);
    addGlobalFunc('function TImage.Copy: TImage;', @_Image_Copy);

    addGlobalFunc('function Images: array of TImage;', @_Images);

    addGlobalType('function(N: Integer; const Text: String; P: TPoint): String of object', 'TJoinEvent', EVENT_ABI);
    addGlobalType('function(N: Integer; Value: Double): Integer of object', 'TCountEvent', EVENT_ABI);
    addGlobalFunc('function Join(Event: TJoinEvent; Text: String): String;', @_Join);
    addGlobalFunc('procedure SetCounter(Event: TCountEvent);', @_SetCounter);
    addGlobalFunc('function GetCounter: TCountEvent;', @_GetCounter);
    addGlobalFunc('function Count(N: Integer): Integer;', @_Count);
    addGlobalFunc('procedure InThread(Method: procedure(N: Integer) of object; N: Integer);', @_InThread);

    // the script holds the host's own pointer
    addGlobalType('type Pointer', 'TBaseClass');
    addGlobalFunc('procedure TBaseClass.Free;', @_BaseClass_Free);
    addClass('TLock', 'TBaseClass');
    addClassConstructor('TLock', '', @_Lock_Create);
    addGlobalFunc('procedure TLock.Enter;', @_Lock_Enter);
    addProperty('TLock', 'Count', 'Integer', @_Lock_Count);

    addGlobalVar(xtInt32, @Speed, 'Speed');
    addGlobalVar(3.25, 'SCALE').isConstant := True;
    addGlobalVar('it''s'#10'here', 'MOTTO').isConstant := True;
    addGlobalVar('/', 'PATH_SEP').isConstant := True;
    addGlobalVar(High(UInt64), 'BIG');
    addGlobalVar('TImage', '[]', 'Screen');
    addGlobalVar('array of TLock', nil, 'Locks');

    addGlobalFunc('function TPoint.Swapped: TPoint; overload;', [
      'begin',
      '  Result.X := Self.Y;',
      '  Result.Y := Self.X;',
      'end;'
    ]);

    addDelayedCode([
      'function Describe(Img: TImage): String;',
      'begin',
      '  Result := "image of " + ToStr(Img.Area());',
      'end;',
      '',
      'procedure _CallOnPause;',
      'begin',
      '  WriteLn(''paused'');',
      'end;',
      '',
      'procedure _CallOnTerminate;',
      'begin',
      '  WriteLn(''terminated, scale '', SCALE);',
      'end;'
    ], '!Image');
  end;
end;

procedure Report(const Name, Got, Want: string);
begin
  if Got = Want then
    WriteLn('PASS lape host: ', Name)
  else
  begin
    Inc(Failed);
    WriteLn('FAIL lape host: ', Name);
    WriteLn('--- expected');
    WriteLn(Want);
    WriteLn('--- got');
    WriteLn(Got);
  end;
end;

// With a | for every line break
function InLine(const S: string): string;
begin
  Result := StringReplace(StringReplace(S, #13, '', [rfReplaceAll]), #10, '|', [rfReplaceAll]);
end;

// What the script wrote, and the exception it ended with
function RunOutput(const Lines: array of string): string;
var i: Int32;
begin
  Output := '';
  Compiler.Script := '';
  for i := 0 to High(Lines) do
    Compiler.Script := Compiler.Script + Lines[i] + LineEnding;
  try
    Compiler.Compile();
    Compiler.Run();
  except
    on E: xpException do
    begin
      Output += Format('%s [%s %d:%d]', [E.Detail, E.DocPos.FileName, E.DocPos.Line, E.DocPos.Col]) + LineEnding;
      if E.StackTrace <> '' then
        Output += 'calls: ' + IntToStr(Length(E.StackTrace.Trim().Split([#10]))) + LineEnding;
    end;
  end;
  Result := InLine(Output);
end;

// A routine with a calling convention is a pointer that native code can call
procedure TestCallbacks();
const
  LIBC = {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF};
begin
  Report('cdecl routines as native pointers', RunOutput([
    'type',
    '  PInt = ^Int32;',
    '  TCmp = function(a, b: PInt): Int32; cdecl;',
    'procedure qsort(base: Pointer; count, size: NativeInt; cmp: TCmp); cdecl; external ''' + LIBC + ''';',
    'procedure qsort_p(base: Pointer; count, size: NativeInt; cmp: Pointer); cdecl; external ''' + LIBC + ''' name ''qsort'';',
    'function c_abs(x: Int32): Int32; cdecl; external ''' + LIBC + ''' name ''abs'';',
    'function Up(a, b: PInt): Int32; cdecl; begin Result := a^ - b^; end;',
    'function Down(a, b: PInt): Int32; cdecl; begin Result := b^ - a^; end;',
    'procedure Foo; cdecl; begin Write(''foo '') end;',
    'var',
    '  list: array of Int32;',
    '  cmp: TCmp;',
    '  p: Pointer;',
    '  x, y: Int32;',
    'begin',
    '  list := [5, 3, 9];',
    '  qsort(@list[0], 3, 4, @Up);     WriteLn(list);',
    '  qsort_p(@list[0], 3, 4, @Down); WriteLn(list);',
    '  cmp := @Up;',
    '  qsort(@list[0], 3, 4, cmp);     WriteLn(list);',
    '  x := 1; y := 4;',
    '  p := @Up;',
    '  WriteLn(cmp(@x, @y), '' '', Up(@x, @y), '' '', p = Pointer(@Up), '' '', c_abs(-7));',
    '  var temp := @Foo;',
    '  Foo(); temp();',
    '  var t2 := @Up;',
    '  WriteLn(t2(@y, @x), '' '', Pointer(t2) = p);',
    'end.']),
    '[3, 5, 9]|[9, 5, 3]|[3, 5, 9]|-3 -3 True 7|foo foo 3 True|');

  Report('a routine without a convention', RunOutput([
    'type TCall = procedure(x: Int32); cdecl;',
    'procedure P(x: Int32); begin end;',
    'var c: TCall;',
    'begin',
    '  c := @P;',
    'end.']),
    '`P` has no calling convention, so native code cannot call it: declare it `cdecl` [script.simba 5:9]|');
end;

procedure TestHooks(Host: THost);
begin
  Compiler.OnHandleDirective := @Host.HandleDirective;
  Compiler.OnFindFile := @Host.FindFile;
  Compiler.addPreprocessorMacro('Show', @Host.Macro);
  Compiler.addPreprocessorMacro('FindLib', @Host.Macro);
  Compiler.addPreprocessorFunc('LoadedLib', @Host.Func);

  Report('macros and functions of the host', RunOutput([
    '{$define V := 5}',
    '{$MACRO SHOW(a, b)}',
    'begin',
    '  Show; WriteLn({$macro findlib(some lib)}, {$macro V});',
    '  {$if LOADEDLIB(yes)}WriteLn(1);{$else}WriteLn(2);{$endif}',
    '  {$if LoadedLib(no) or not defined(V)}WriteLn(3);{$elseif loadedlib(yes)}WriteLn(4);{$else}WriteLn(5);{$endif}',
    '  {$if declared(Show) and LoadedLib(yes)}WriteLn(6);{$endif}',
    '  {$ifdecl Nope}{$macro findlib(bad)}{$macro nope}{$error no}{$give}{$endif}',
    'end.']),
    'a, b, script.simba 2|some lib5|1|4|6|');

  Report('a macro there is none of', RunOutput(['begin', '  WriteLn({$macro nope});', 'end.']),
    'Unknown macro `nope` [script.simba 2:11]|');
  Report('a macro that fails', RunOutput(['begin', '  WriteLn({$macro findlib(bad)});', 'end.']),
    'Cannot evaluate `findlib(bad)` [script.simba 2:11]|');
  Report('a function that fails', RunOutput(['{$if loadedlib(bad)}{$endif}', 'begin', 'end.']),
    'Cannot evaluate `loadedlib(bad)` [script.simba 1:1]|');
  Report('error and hint', RunOutput(['{$hints on}{$hint look here}', 'begin', '  {$ifdecl Show}{$else}{$error no Show}{$endif}', 'end.']),
    'hint at 1|no Show [script.simba 3:24]|');

  Report('a directive of the host', RunOutput([
    '{$ifndef HASAlpha}{$give Alpha}{$endif} {$give Beta}',
    '{$ifdef NOTHING}{$give}{$endif}',
    'program Test;',
    'var r: TAlpha;',
    '{$ifndef HASAlpha}{$give Alpha}{$endif}',
    'const n = {$ifdecl BetaMore}1{$else}0{$endif};',
    '{$give Gamma}',
    'begin',
    '  r.N := 10;',
    '  WriteLn(Alpha(1, 2), '' '', SevenBeta(), '' '', AlphaMore(r), '' '', n, '' '', GammaFive, '' '', {$ifdef HASGAMMA}1{$endif});',
    'end.']),
    '1002 7 15 1 5 1|');
  Report('only for the program with it', RunOutput(['begin', '  WriteLn(Alpha(1, 2));', 'end.']),
    'Function `Alpha` is not defined [script.simba 2:11]|');
  Report('a directive that fails', RunOutput(['', '  {$give}', 'begin', 'end.']),
    'give what? [script.simba 2:3]|');
  Report('error in what a directive adds', RunOutput(['{$badcode x}', 'begin', 'end.']),
    'Identifier `Nope` is not defined [badcode x 3:13]|');

  if not FileExists('plugin/testplugin.plugin') then
  begin
    WriteLn('SKIP lape host: plugin (lazbuild plugin/testplugin.lpi builds it)');
    Exit;
  end;
  Host.Loaded := 0;
  Report('plugin', RunOutput([
    'program Test;',
    '{$define HOOKS}',
    '{$include_once library}',
    '{$include_once library}',
    'var',
    '  p: TPluginPoint; s: TPluginSpot; m: TPluginMix; q: TPluginQuad; t: TPluginTiny;',
    '  a: TPluginPoints; sum: Int64; n: Int8; guard: Int32;',
    'begin',
    '  Show; WriteLn(LIB, '' '', PLUGIN_NAME, '' '', PluginTwice(21), '' '', PluginAdd(-5, 3));',
    '  guard := 99; n := PluginNegate(100); WriteLn(n, '' '', guard, '' '', PluginIsBig(2.5, 2), '' '', PluginIsBig(1, 2), '' '', PluginHalf(5));',
    '  p := [1, 2]; p := PluginSwap(p); WriteLn(p.X, '' '', p.Y); p := PluginSwapConst(p); WriteLn(p.X, '' '', p.Y, '' '', p.Sum);',
    '  s := [1.5, 2.5]; s := PluginMove(s, 1); WriteLn(s.X, '' '', s.Y);',
    '  m.A := 7.5; m.B := 3; m := PluginMix(m, 1); WriteLn(m.A, '' '', m.B);',
    '  q.A := [1, 2]; q.D := [7, 8]; q := PluginTurn(q); WriteLn(q.A.X, '' '', q.B.Y, '' '', q.D.X);',
    '  t.A := 200; t.B := 9; t.C := 7; t := PluginTiny(t); WriteLn(t.A, '' '', t.B, '' '', t.C);',
    '  WriteLn(PluginGreet(''you''), '' '', Length(PluginGreet('''')));',
    '  PluginLine(a, 4, sum); WriteLn(Length(a), '' '', sum, '' '', PluginReversed(a)[0].Y, '' '', PluginNative(a, 3));',
    '  SetLength(a, 9); a := PluginReversed(a); WriteLn(a[8].X, '' '', a[7].Y);',
    'end.']),
    'from more, more.simba 2|lib test 42 -2|-100 99 True False 2.5|2 1|1 2 3|2.5 1.5|3 8|7 2 0|9 7 200|hello you 6|4 12 6 7|0 2|');
  {$IF DEFINED(CPUX64) AND DEFINED(UNIX)}
  Report('a record that libffi cannot pass', RunOutput(['{$packed x}', 'var r: TOdd;', 'begin', '  Odd(r);', 'end.']),
    'Cannot call `Odd`: it takes or returns a packed record by value [packed x 2:1]|');
  {$ENDIF}
  Report('plugins loaded', IntToStr(Host.Loaded), '1');
  FreeAndNil(Host.Plugin);
end;

function RunLapeTests(): Int32;
var
  Host: THost;
  Stopper: TStopper;
  Pauser: TPauser;
  Got: string; // on its own where the host's state is read after the run: `+` has no fixed order
begin
  Failed := 0;
  Host := THost.Create();
  Host.Title := 'none';
  Compiler := TExpressCompiler.Create('', 'script.simba');
  Compiler.Express.Context.LibrarySearchPaths.Add('../../');
  Import(Host);
  try
    Report('output', RunOutput([
      'begin',
      '  Write(1); Write('' a''); WriteLn; WriteLn(2, '' b'');',
      '  {$IFDEF FAKESIMBA} WriteLn("two',
      'lines"); {$ENDIF}',
      'end.']),
      '1 a|2 b|two|lines|');

    Report('types, natives and properties', RunOutput([
      'program Test;',
      'var p, q: TPoint; a: TPointArray; lo, hi: Integer; s: String; b: EMouseButton;',
      'begin',
      '  p := [1, 2]; p.Offset(); p.Offset(10); q := p + p;',
      '  WriteLn(p.X, '' '', q.Y, '' '', p.Len, '' '', p.Swapped.X, '' '', p.Coord[1]);',
      '  p.Len := 4; p.Coord[1] := 9; WriteLn(p.X, '' '', p.Y);',
      '  a := Diagonal(4); WriteLn(Length(a), '' '', a[3].Y);',
      '  for s in SplitText(''x,y'') do Write(s, ''.''); WriteLn(''y'' in SplitText(''x-y'', ''-''));',
      '  Bounds(7, lo, hi); WriteLn(lo, '' '', hi, '' '', Ticks);',
      '  b := EMouseButton.RIGHT; WriteLn(Ord(b));',
      'end.']),
      '16 34 33 17 17|4 9|4 3|x.y.True|-7 7 1234567890123|1|');

    Report('strings count from 1', RunOutput([
      'var s: String = ''hello'';',
      'begin',
      '  WriteLn(s[1], '' '', s[PosText(''l'', s)], '' '', Copy(s, 1, 2), '' '', Low(s), '' '', High(s), '' '', s[High(s)]);',
      'end.']),
      'h l he 1 5 o|');

    Got := RunOutput([
      'begin',
      '  Speed := Speed * 2;',
      '  WriteLn(Speed, '' '', SCALE, '' '', MOTTO, '' '', PATH_SEP, '' '', BIG, '' '', Screen = nil);',
      'end.']);
    Report('variables', Got + IntToStr(Speed),
      '20 3.25 it''s|here / 18446744073709551615 True|20');

    Got := RunOutput([
      'procedure Test;',
      'var img, other: TImage;',
      'begin',
      '  img := new TImage(3, 4); other := img; other.Resize(5, 4);',
      '  WriteLn(img.Area, '' '', img.Width, '' '', Describe(img));',
      '  img := TImage.Create(2, 2); WriteLn(img.Area(), '' '', other.Area());',
      '  img := other.Copy(); img.Resize(1, 7); WriteLn(img.Area, '' '', other.Area);',
      '  WriteLn(new TImage().Area());',
      '  Screen := new TImage(); Screen := nil;',
      'end;',
      'begin',
      '  Test(); WriteLn(''done'');',
      'end.']);
    Report('objects', Got + IntToStr(Images),
      '20 5 image of 20|4 20|7 20|1|done|0');

    Report('classes of the host', RunOutput([
      'var l: TLock;',
      'begin',
      '  l := new TLock(); l.Enter(); l.Enter; WriteLn(l.Count); l.Free();',
      '  l := TLock.Create(); WriteLn(l.Count, '' '', Length(Locks)); l.Free();',
      'end.']),
      '2|0 0|');

    Got := RunOutput([
      'begin',
      '  WriteLn(GetTitle()); SetTitle(''new''); WriteLn(GetTitle(''?''));',
      'end.']);
    Report('methods of the host', Got + Host.Title,
      'none!|new?|new');

    // Describe and Swapped mean what they did, whatever the script calls its own
    Report('names of the script''s own', RunOutput([
      'function Ticks: Integer; begin Result := 5; end;',
      'function ToStr(I: Integer): String; begin Result := ''mine''; end;',
      'type TPoint = record Z: Integer; end;',
      'var p: TPoint;',
      'begin',
      '  p.Z := 1; WriteLn(Ticks, '' '', p.Z, '' '', Describe(new TImage(2, 2)), '' '', Diagonal(2)[1].Y);',
      'end.']),
      '5 1 image of 4 1|');

    Report('containers', RunOutput([
      'function ToString(constref I: TImage): String; override; begin Result := ''an image''; end;',
      'var m: TMap<String, TPoint>; s: TStringMap(TImage);',
      'begin',
      '  m.Value[''a''] := [1, 2]; WriteLn(m.Values, m.Exists(''b''));',
      '  s.Value[''x''] := new TImage(2, 2); WriteLn(s.Count, '' '', s.Values, '' '', ToString(s.Value[''X'']));',
      'end.']),
      '[{X = 1, Y = 2}]False|1 [an image] an image|');

    Report('error in the script', RunOutput(['begin', '  Nope(1);', 'end.']),
      'Function `Nope` is not defined [script.simba 2:3]|');

    Report('error when it runs', RunOutput([
      'procedure Deep(N: Integer);',
      'begin',
      '  if N = 0 then Fail(''stop'') else Deep(N - 1);',
      'end;',
      'begin',
      '  try Fail(''first''); except WriteLn(GetTitle('' caught'')); end;',
      '  Deep(2);',
      '  WriteLn(''not here'');',
      'end.']),
      'new caught|the host says no: stop [script.simba 3:17]|calls: 4|');

    Report('call a procedure', RunOutput(['begin', '  WriteLn(''main'');', 'end.']), 'main|');
    Compiler.CallProc('_CallOnTerminate');
    Report('call a procedure after it', InLine(Output), 'main|terminated, scale 3.25|');

    Compiler.OnHint := @Host.Hint;
    Report('hints', RunOutput(['{$hints on}', 'procedure P;', 'begin', '  Exit;', '  WriteLn(1);', 'end;', 'begin', 'end.']),
      'hint at 5|');

    Speed := 0;
    Stopper := TStopper.Create(True);
    Stopper.Compiler := Compiler;
    Stopper.Start();
    Report('stop', RunOutput(['begin', '  WriteLn(''on''); while True do Speed := 1;', 'end.']), 'on|');
    Stopper.WaitFor();
    Stopper.Free();

    Report('sets, += and untyped parameters', RunOutput([
      'var p, q: TPoint; t: TTextStyle; a: array of Byte = [1, 2, 3, 4];',
      'begin',
      '  p := [1, 2]; q := [3, 4]; p += q; p += [1, 1]; WriteLn(p.X, '' '', p.Y);',
      '  t.Align := [EAlign.LEFT]; t.Size := 7; Turn(t, [EAlign.RIGHT]);',
      '  WriteLn(t.Align, '' '', t.Size, '' '', SizeOf(t));',
      '  WriteLn(SumBytes(a[1], 3));',
      '  try raise ''text''; except WriteLn(''caught''); end;',
      'end.']),
      '401 502|[EAlign.LEFT, EAlign.RIGHT] 8 5|9|caught|');

    Report('objects in an array', RunOutput([
      'var a: array of TImage;',
      'begin',
      '  a := Images(); WriteLn(a[0].Area(), '' '', a[1].Area(), '' '', a[1].Copy().Width);',
      'end.']),
      '6 20 4|');
    Report('objects in an array, freed', IntToStr(Images), '0');

    Report('events', RunOutput([
      'type TBox = record Base: Integer; end;',
      'function TBox.Add(N: Integer; Value: Double): Integer;',
      'begin',
      '  Result := Base + Round(N * Value);',
      'end;',
      'function Describe(N: Integer; const Text: String; P: TPoint): String;',
      'begin',
      '  Result := Text + ToStr(N) + ''-'' + ToStr(P.X) + ''-'' + ToStr(P.Y);',
      'end;',
      'function Failing(N: Integer; const Text: String; P: TPoint): String;',
      'begin',
      '  Fail(Text);',
      'end;',
      'var b: TBox; e: TCountEvent; i: Integer;',
      'begin',
      '  WriteLn(Count(1));',
      '  WriteLn(Join(@Describe, ''a''));',
      '  b.Base := 100; SetCounter(@b.Add); WriteLn(Count(2));',
      '  e := GetCounter(); WriteLn(Count(4), '' '', e(6, 0.5));',
      '  SetCounter(nil); WriteLn(Count(1), '' '', Assigned(GetCounter()));',
      '  for i := 1 to 100 do Join(@Describe, ''again'');',
      '  Join(@Failing, ''event''); // stops the script',
      '  while True do Speed := 1;',
      'end.']),
      '-1|<a5-7-8>|105|110 103|-1 False|the host says no: event [script.simba 12:3]|calls: 1|');

    Report('methods in threads', RunOutput([
      'var Total: Integer;',
      'procedure Work(N: Integer);',
      'var i: Integer; s: String;',
      'begin',
      '  for i := 1 to N do begin Total += i; s += ''x''; end;',
      '  WriteLn(''worked '', Length(s));',
      'end;',
      'procedure Bad(N: Integer);',
      'begin',
      '  Fail(''thread'');',
      'end;',
      'begin',
      '  InThread(@Work, 1000); WriteLn(Total);',
      '  InThread(@Bad, 1); WriteLn(''on'');',
      'end.']),
      'worked 1000|500500|error: script.simba:10:3: runtime error: the host says no: thread|on|');

    Speed := 0;
    Pauser := TPauser.Create(True);
    Pauser.Compiler := Compiler;
    Pauser.Start();
    Got := RunOutput(['begin', '  while True do Speed := (Speed + 1) and $FFFFFFF;', 'end.']);
    Pauser.WaitFor();
    Report('pause', Got + BoolToStr(Pauser.StoodStill, True) + ' ' + BoolToStr(Pauser.WentOn, True), 'paused|True True');
    Pauser.Free();

    TestHooks(Host);
    TestCallbacks();

    // in a declaration: Compile says which
    Compiler.addGlobalFunc('function Broken(A: ): Integer;', @_Ticks);
    Report('error in a declaration', Copy(RunOutput(['begin', 'end.']), 1, 23), 'Invalid type definition');
  finally
    Compiler.Free();
    Host.Free();
  end;
  Result := Failed;
end;

end.
