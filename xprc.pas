program xprc;
{
  The Express compiler. It makes LLVM IR of a program (xpr.llvm), and LLVM makes
  machine code of that (xpr.machine). There is no interpreter.

    xprc <file> [arguments]           compiles it in memory and runs it
    xprc emit <file> [-o out.ll]      its LLVM IR
    xprc ir <file>                    Express's own IR
    xprc export <unit> [-o dir]       one .xpu file, to import it without its source

  Free Pascal compiles it, see README.md.
}
{$IFDEF WINDOWS}{$APPTYPE CONSOLE}{$ENDIF}
{$i header.inc}

uses
  SysUtils, xpr.Types, xpr.Utils, xpr.Express;

procedure Usage();
begin
  WriteLn('usage: xprc [options] <file> [arguments]');
  WriteLn('       xprc emit [options] <file> [-o out.ll]');
  WriteLn('       xprc ir [options] <file>');
  WriteLn('       xprc export [options] <unit> [-o dir]');
  WriteLn('options: -u <dir>            look for units there too. Repeat it, or give');
  WriteLn('                             several with a ; between them');
  WriteLn('         -O0..-O3            how much to optimize, 2 unless given');
  WriteLn('         --unit-cache=<dir>  keep imported units compiled there, and read them');
  WriteLn('                             for as long as their source stays the same');
  Halt(2);
end;

procedure AddPaths(Script: TExpress; const List: string);
var
  i, Start: Int32;
begin
  Start := 1;
  for i := 1 to Length(List) + 1 do
    if (i > Length(List)) or (List[i] = ';') then
    begin
      if i > Start then Script.Context.LibrarySearchPaths.Add(Copy(List, Start, i - Start));
      Start := i + 1;
    end;
end;

function Execute(): Int32;
const
  CACHE = '--unit-cache=';
var
  Command, FileName, OutName, Arg, Home: string;
  i, k: Int32;
  Script: TExpress;
begin
  Result := 0;
  Script := TExpress.Create();
  Script.Interruptible := False;
  i      := 1;
  while i <= ParamCount() do
  begin
    Arg := ParamStr(i);
    Inc(i);
    if (Arg = '-u') and (i <= ParamCount()) then
    begin
      AddPaths(Script, ParamStr(i));
      Inc(i);
    end else if (Arg = '-o') and (i <= ParamCount()) then
    begin
      OutName := ParamStr(i);
      Inc(i);
    end else if (Length(Arg) = 3) and (Copy(Arg, 1, 2) = '-O') and (Arg[3] in ['0'..'3']) then
      Script.OptimizeLevel := Ord(Arg[3]) - Ord('0')
    else if Copy(Arg, 1, Length(CACHE)) = CACHE then
      Script.UnitCacheDir := Copy(Arg, Length(CACHE) + 1, Length(Arg))
    else if Copy(Arg, 1, 1) = '-' then
      Usage()
    else if (Command = '') and ((Arg = 'emit') or (Arg = 'ir') or (Arg = 'run') or (Arg = 'export')) then
      Command := Arg
    else begin
      FileName := Arg;
      if (Command = '') or (Command = 'run') then Break; // the rest is for the program
    end;
  end;
  if FileName = '' then Usage();
  if Command = '' then Command := 'run';

  // last, where Express is: system/ is found from anywhere
  Home := GetEnvironmentVariable('XPR_HOME');
  if Home <> '' then Script.Context.LibrarySearchPaths.Add(Home);
  Home := ExtractFilePath(ExpandFileName(ParamStr(0)));
  Script.Context.LibrarySearchPaths.Add(Home);
  Script.Context.LibrarySearchPaths.Add(Home + '..');

  if Command = 'export' then
  begin
    if OutName = '' then OutName := ExtractFilePath(ExpandFileName(FileName));
    WriteLn('Exported ', Script.ExportUnit(FileName, OutName));
    Script.Free();
    Exit;
  end;

  Script.CompileFile(FileName);
  if Command = 'ir' then
    WriteLn(Script.Context.Intermediate.ToString())
  else if Command = 'emit' then
  begin
    if OutName = '' then OutName := ChangeFileExt(FileName, '.ll');
    SaveFileContents(OutName, Script.LLVMText());
  end else
  begin
    Script.Prepare();
    SetLength(Script.NativeProgram.Arguments, 1 + ParamCount() - i + 1);
    Script.NativeProgram.Arguments[0] := FileName;
    for k := i to ParamCount() do
      Script.NativeProgram.Arguments[k - i + 1] := ParamStr(k);
    Script.Run();
    Result := Script.ExitCode;
  end;
  Script.Free();
end;

var
  Code: Int32;
begin
  FormatSettings.DecimalSeparator := '.';
  try
    Code := Execute();
  except
    on E: Exception do
    begin
      WriteLn(E.Message);
      if GetEnvironmentVariable('BT') = '1' then DumpExceptionBackTrace(Output);
      Code := 1;
    end;
  end;
  Halt(Code);
end.
