program XprStub;
{
  The runtime of programs that were compiled to an executable. By itself it
  does nothing: a build puts the image of a program behind a copy of it (see
  xpr.native.build), and that is the executable.
}
{$I header.inc}
{$IFDEF WINDOWS}
  {$APPTYPE CONSOLE}
  {$R-}
{$ENDIF}
{$M 16777216, 0}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes, SysUtils,
  {$IFDEF WINDOWS}
  Windows,
  {$ENDIF}
  xpr.Native.Image, xpr.Native.Runtime;

// The image at the end of this file
function LoadImage(out Image: TProgramImage): Boolean;
var
  F: TFileStream;
  M: TMemoryStream;
  Size: Int64;
begin
  Result := False;
  F := TFileStream.Create(ParamStr(0), fmOpenRead or fmShareDenyNone);
  M := TMemoryStream.Create();
  try
    if F.Size < 16 then Exit;
    F.Position := F.Size - 16;
    Size := F.ReadQWord();
    if (F.ReadQWord() <> IMAGE_MAGIC) or (Size <= 0) or (Size > F.Size - 16) then Exit;
    F.Position := F.Size - 16 - Size;
    M.CopyFrom(F, Size);
    M.Position := 0;
    Image.Load(M);
    Result := True;
  finally
    M.Free();
    F.Free();
  end;
end;

var Image: TProgramImage;
begin
  {$IFDEF WINDOWS}
  SetConsoleOutputCP(CP_UTF8);
  {$ENDIF}
  try
    if LoadImage(Image) then
      ExitCode := RunProgram(Image)
    else
    begin
      WriteLn(StdErr, 'This is the runtime of Express programs. There is no program in it.');
      ExitCode := 1;
    end;
  except
    on E: Exception do
    begin
      WriteLn(StdErr, E.Message);
      ExitCode := 1;
    end;
  end;
end.
