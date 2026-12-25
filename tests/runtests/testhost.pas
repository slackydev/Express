unit testhost;
{
  What a host does with a TExpress (xpr.Express): binds its own variables and
  routines, runs a program and calls its routines, reads its variables, and
  stops it. (testlape does the same through the names that Lape has.)
}
{$i header.inc}

interface

// How many checks failed
function RunHostTests(): Int32;

implementation

uses
  SysUtils, Classes, Variants, xpr.Utils, xpr.Types, xpr.Tokenizer, xpr.Express;

type
  THost = class(TObject)
    Text, Error, Trace: string;
    Line: Int32;
    procedure Output(const S: string; NewLine: Boolean);
    procedure Failure(const Msg: string; const DocPos: TDocPos; const ATrace: string);
  end;

  // What another thread does to a program that runs
  TMeddler = class(TThread)
    Script: TExpress;
    Round: PInt64;
    Paused, WentOn, Called: Boolean;
    procedure Execute; override;
  end;

var
  Failed: Int32;
  Host: THost;

procedure THost.Output(const S: string; NewLine: Boolean);
begin
  Text += S;
  if NewLine then Text += '|';
end;

procedure THost.Failure(const Msg: string; const DocPos: TDocPos; const ATrace: string);
begin
  Error := Msg;
  Line  := DocPos.Line;
  Trace := ATrace;
end;

procedure TMeddler.Execute;
var
  Before: Int64;
  N: Int64 = 4;
  Sum: Int64 = 0;
begin
  while Round^ = 0 do Sleep(1);
  Script.Pause();
  Sleep(30);
  Before := Round^;
  Sleep(30);
  Paused := Script.IsPaused() and (Round^ = Before);
  Called := Script.Call('Triple', [@Sum, @N]) and (Sum = 12);
  Script.Resume();
  Sleep(30);
  WentOn := Round^ <> Before;
  Script.Stop();
end;

procedure Check(const What, Got, Want: string);
begin
  if Got = Want then
    WriteLn('passed: host, ', What)
  else
  begin
    WriteLn('FAIL: host, ', What, LineEnding, '  got  `', Got, '`', LineEnding, '  want `', Want, '`');
    Inc(Failed);
  end;
end;

// Natives, as Lape has them: the addresses of the arguments, and of the result

procedure _Twice(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := 2 * PInt64(Params^[0])^;
end;

procedure _Upper(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PAnsiString(Result)^ := UpperCase(PAnsiString(Params^[0])^);
end;

procedure _Append(const Params: PParamArray); cdecl;
begin
  PAnsiString(Params^[0])^ += PAnsiString(Params^[1])^;
end;

procedure _Refuse(const Params: PParamArray); cdecl;
begin
  raise Exception.Create('no ' + PAnsiString(Params^[0])^);
end;

procedure _Names(const Params: PParamArray; const Result: Pointer); cdecl;
var i: Int32;
begin
  SetLength(PStringArray(Result)^, PInt64(Params^[0])^);
  for i := 0 to High(PStringArray(Result)^) do
    PStringArray(Result)^[i] := 'name' + IntToStr(i);
end;

function NewScript(): TExpress;
begin
  Host.Text  := '';
  Host.Error := '';
  Host.Line  := 0;
  Result := TExpress.Create();
  Result.Context.LibrarySearchPaths.Add('../../');
  Result.OnOutput       := @Host.Output;
  Result.OnRuntimeError := @Host.Failure;
end;

function Lines(const List: array of string): string;
var i: Int32;
begin
  Result := '';
  for i := 0 to High(List) do Result += List[i] + LineEnding;
end;

procedure TestBindings();
var
  Script: TExpress;
  Number: Int64 = 5;
  Text: string;
begin
  Text   := 'from the ' + LowerCase('HOST');
  Script := NewScript();
  try
    Script.Bind.AddVar('Number', @Number, xInt64);
    Script.Bind.AddVar('Text', @Text, xString);
    Script.Bind.AddVar('Limit', 40);
    Script.Bind.AddVar('Greeting', 'hello');
    Script.Bind.AddFunction('Twice', @_Twice, [xInt64], xInt64);
    Script.Bind.AddFunction('Upper', @_Upper, [xString], xString);
    Script.Bind.AddFunction('Append', @_Append, [xString, xString], nil, [pbRef, pbCopy]);
    Script.Bind.AddFunction('Refuse', @_Refuse, [xString]);

    Script.Compile(Lines([
      'print Twice(Number) + Limit',
      'print Upper(Greeting) + '' '' + Text',
      'Number := 77',
      'Text := ''from the script''',
      'var mine := ''a''',
      'for var i := 0; i < 3; i += 1 do Append(mine, ''bc'')',
      'print mine',
      'try',
      '  Refuse(''way'')',
      'except on e: Exception do',
      '  print ''caught '' + e.Message']));
    Script.Run();
    Check('natives and variables', Host.Text, '50|HELLO from the host|abcbcbc|caught no way|');
    Check('what the script wrote to them', IntToStr(Number) + ' ' + Text, '77 from the script');

    // the same, once more, and then another program with the same bindings
    Number := 1;
    Host.Text := '';
    Script.Run();
    Check('a second run', Host.Text, '42|HELLO from the script|abcbcbc|caught no way|');
    Host.Text := '';
    Script.Compile('print Twice(Twice(Number))');
    Script.Run();
    Check('another program', Host.Text, '308|');
  finally
    Script.Free();
  end;
  Check('a literal outlives its program', Text, 'from the script');
end;

procedure TestCalls();
var
  Script: TExpress;
  A: Int64 = 20;
  B: Int64 = 3;
  R: Int64 = 0;
  S, Res: string;
  D: Double = 0;
  Zero: Int64 = 0;
begin
  Script := NewScript();
  try
    Script.Compile(Lines([
      'var Count: Int := 0',
      'var Name := ''it''',
      'var Ratio := 1.5',
      'func Mul(x, y: Int): Int',
      '  Count += 1',
      '  return x * y',
      'func Div2(x, y: Int): Int',
      '  return x div y',
      'func Increase(ref x: Int)',
      '  x += 1',
      'func Quoted(s: String): String',
      '  return ''<'' + s + ''>''',
      'func Never(): Double',
      '  return 1.0 / 0.0',
      'print ''main''']));

    // without a run
    Script.Prepare();
    Check('call', BoolToStr(Script.Call('Mul', [@R, @A, @B]), True) + ' ' + IntToStr(R), 'True 60');
    Script.Call('Increase', [@R]);
    Check('call with a reference', IntToStr(R), '61');
    S := 'text';
    Script.Call('Quoted', [@Res, @S]);
    Script.Call('Quoted', [@Res, @Res]);
    Check('call with strings', Res, '<<text>>');
    Check('no such routine', BoolToStr(Script.Call('Nothing', []), True), 'False');
    Script.Call('Never', [@D]);
    Check('no division by zero for floats', BoolToStr(D > 1E300, True), 'True');
    Check('main did not run', Host.Text, '');

    Check('call that fails', BoolToStr(Script.Call('Div2', [@R, @A, @Zero]), True) + ' ' + Host.Error + ' ' +
          IntToStr(Host.Line), 'False Division by zero 8');
    Host.Error := '';

    Script.Run();
    Check('run', Host.Text + ' ' + IntToStr(Script.ExitCode) + ' ' + BoolToStr(Script.UnhandledError(), True), 'main| 0 False');
    Check('variables', VarToStr(Script.GetVar('Count')) + ' ' + VarToStr(Script.GetVar('Ratio')) + ' ' +
          BoolToStr(VarIsNull(Script.GetVar('Missing')), True), '0 1.5 True');
    Script.Call('Mul', [@R, @A, @B]);
    Check('call after it', IntToStr(R) + ' ' + VarToStr(Script.GetVar('Count')), '60 1');
    Script.Call('Div2', [@R, @A, @Zero]);
    Check('call after it that fails', Host.Error, 'Division by zero');
  finally
    Script.Free();
  end;
end;

procedure TestErrors();
var Script: TExpress;
begin
  Script := NewScript();
  try
    Script.Compile(Lines([
      'func Inner(n: Int): Int',
      '  if n = 0 then raise Exception(''deep'')',
      '  return Inner(n - 1)',
      'try',
      '  print ''on''',
      '  Inner(2)',
      'finally',
      '  print ''finally''']), 'errors.xpr');
    Script.Run();
    Check('unhandled error', Format('%s %s %d %d %s', [Host.Text, Host.Error, Host.Line, Script.ExitCode, BoolToStr(Script.UnhandledError(), True)]),
          'on|finally| deep 2 1 True');
    Check('its trace', IntToStr(Length(Host.Trace.Trim().Split([#10]))) + ' ' + Copy(Host.Trace, 1, 5), '4 from ');

    Script.Compile('Halt(7)');
    Script.Run();
    Check('exit code', IntToStr(Script.ExitCode) + ' ' + BoolToStr(Script.UnhandledError(), True), '7 False');
  finally
    Script.Free();
  end;
end;

procedure TestArrays();
var
  Script: TExpress;
  Names: TStringArray;
begin
  Script := NewScript();
  try
    Names := ['a', 'b'];
    Script.AddNative('Names', @_Names);
    Script.AddNative('List', @Names);
    Script.AddSource('!host.pas', Lines([
      'type TStringArray = array of string;',
      'function Names(N: Int64): TStringArray; external ''!host'' name ''Names'';',
      'var List: TStringArray; external ''!host'' name ''List'';']));
    Script.Compile(Lines([
      'begin',
      '  WriteLn(Names(3));',
      '  SetLength(List, 4);',
      '  List[3] := List[0] + List[1];',
      'end.']), 'arrays.pas', xlPascal);
    Script.Run();
    Check('arrays', Host.Text + ' ' + string.Join(',', Names), '[''name0'', ''name1'', ''name2'']| a,b,,ab');
  finally
    Script.Free();
  end;
end;

procedure TestStop();
var
  Script: TExpress;
  Meddler: TMeddler;
  Round: Int64 = 0;
begin
  Script := NewScript();
  try
    Script.Bind.AddVar('Round', @Round, xInt64);
    Script.Compile(Lines([
      'func Triple(n: Int): Int',
      '  return 3 * n',
      'try',
      '  while True do Round += 1',
      'finally',
      '  print ''not here''']));
    Meddler := TMeddler.Create(True);
    Meddler.Script := Script;
    Meddler.Round  := @Round;
    Meddler.Start();
    Script.Run();
    Meddler.WaitFor();
    Check('pause, call, go on, stop', Format('%s %s %s `%s` `%s`', [BoolToStr(Meddler.Paused, True), BoolToStr(Meddler.Called, True),
          BoolToStr(Meddler.WentOn, True), Host.Text, Host.Error]), 'True True True `` ``');
    Meddler.Free();
  finally
    Script.Free();
  end;
end;

function RunHostTests(): Int32;
begin
  Failed := 0;
  Host   := THost.Create();
  try
    TestBindings();
    TestCalls();
    TestErrors();
    TestArrays();
    TestStop();
  finally
    Host.Free();
  end;
  Result := Failed;
end;

end.
