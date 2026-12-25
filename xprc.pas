program xprc;
{
  The Express compiler. It makes LLVM IR of a program (xpr.llvm), and LLVM makes
  machine code of that (xpr.machine). There is no interpreter.

    xprc <file> [arguments]           compiles it in memory and runs it
    xprc build <file> [-o out.exe]    makes an executable
    xprc emit <file> [-o out.ll]      its LLVM IR
    xprc ir <file>                    Express's own IR
    xprc export <unit> [-o dir]       one .xpu file, to import it without its source

  It compiles itself. The first time Free Pascal does, see README.md.
}
{$IFDEF WINDOWS}{$APPTYPE CONSOLE}{$ENDIF}
{$i header.inc}

uses
  SysUtils, xpr.Types, xpr.Utils, xpr.Express, xpr.Machine;

procedure Usage();
begin
  WriteLn('usage: xprc [options] <file> [arguments]');
  WriteLn('       xprc build [options] <file> [-o out.exe]');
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
  i, Level: Int32;
  Script: TExpress;
  Native: TNativeProgram;
begin
  Result := 0;
  Level  := 2;
  Script := TExpress.Create();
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
      Level := Ord(Arg[3]) - Ord('0')
    else if Copy(Arg, 1, Length(CACHE)) = CACHE then
      Script.UnitCacheDir := Copy(Arg, Length(CACHE) + 1, Length(Arg))
    else if Copy(Arg, 1, 1) = '-' then
      Usage()
    else if (Command = '') and ((Arg = 'build') or (Arg = 'emit') or (Arg = 'ir') or (Arg = 'run') or (Arg = 'export')) then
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
  end else if Command = 'build' then
  begin
    if OutName = '' then OutName := ChangeFileExt(FileName, '.exe');
    BuildExecutable(Script.LLVMText(), OutName, Level);
  end else
  begin
    Native := TNativeProgram.Create(Script.LLVMText(), Level);
    Native.AddArgument(FileName);
    while i <= ParamCount() do
    begin
      Native.AddArgument(ParamStr(i));
      Inc(i);
    end;
    Script.Free();
    Script := nil;
    Native.CatchCrashes();
    Result := Native.Run();
    Native.Free();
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
