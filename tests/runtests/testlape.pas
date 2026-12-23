unit testlape;
{
  Express under a host written for Lape: a small one that binds as Simba does,
  through xpr.Lape. Its natives have Simba's form, down to the double pointer
  that an object's natives go through.
}
{$i header.inc}

interface

function RunLapeTests(): Int32;

implementation

uses
  SysUtils, Classes,
  xpr.Types,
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
  PStringArray = ^TStringArray;

  // a set within a record: both sides must have it in the same size
  THostAlign = set of (haLeft, haCenter, haRight);
  PHostAlign = ^THostAlign;
  TTextStyle = packed record Align: THostAlign; Size: Byte; end;
  PTextStyle = ^TTextStyle;

  THost = class(TObject)
    Title: string;
    procedure Hint(Sender: TObject; const Msg: string; const DocPos: TLapeDocPos);
  end;

  TStopper = class(TThread)
    Compiler: TLapeCompiler;
    procedure Execute; override;
  end;

  TPauser = class(TThread)
    Compiler: TLapeCompiler;
    StoodStill, WentOn: Boolean;
    procedure Execute; override;
  end;

var
  Output: string;         // what the script wrote
  Images: Int32;          // how many are alive
  Speed: Int32 = 10;      // a variable of the host's
  Compiler: TLapeCompiler;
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

procedure THost.Hint(Sender: TObject; const Msg: string; const DocPos: TLapeDocPos);
begin
  Output += 'hint at ' + IntToStr(DocPos.Line) + LineEnding;
end;

// Pauses the script, looks if it stands still, calls into it, and lets it go
procedure TPauser.Execute;
var Before: Int32;
begin
  Sleep(100);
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

procedure TStopper.Execute;
begin
  Sleep(200);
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
    PPointer(Result)^ := Compiler.NewObject('TImage', THostImage.Create(Width, Height));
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

    // the script holds the host's own pointer
    addGlobalType('type Pointer', 'TBaseClass');
    addGlobalFunc('procedure TBaseClass.Free;', @_BaseClass_Free);
    addClass('TLock', 'TBaseClass');
    addClassConstructor('TLock', '', @_Lock_Create);
    addGlobalFunc('procedure TLock.Enter;', @_Lock_Enter);
    addProperty('TLock', 'Count', 'Integer', @_Lock_Count);

    addGlobalVar(ltInt32, @Speed, 'Speed');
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
    on E: lpException do
    begin
      Output += Format('%s [%s %d:%d]', [E.Detail, E.DocPos.FileName, E.DocPos.Line, E.DocPos.Col]) + LineEnding;
      if E.StackTrace <> '' then
        Output += 'calls: ' + IntToStr(Length(E.StackTrace.Trim().Split([#10]))) + LineEnding;
    end;
  end;
  Result := InLine(Output);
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
  Compiler := TLapeCompiler.Create('', 'script.simba');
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
      '401 502|[LEFT, RIGHT] 8 5|9|caught|');

    Speed := 0;
    Pauser := TPauser.Create(True);
    Pauser.Compiler := Compiler;
    Pauser.Start();
    Got := RunOutput(['begin', '  while True do Speed := (Speed + 1) and $FFFFFFF;', 'end.']);
    Pauser.WaitFor();
    Report('pause', Got + BoolToStr(Pauser.StoodStill, True) + ' ' + BoolToStr(Pauser.WentOn, True), 'paused|True True');
    Pauser.Free();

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
