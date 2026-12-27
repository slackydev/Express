unit xpr.Native.Build;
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
  Makes an executable of a program: a copy of the runtime (xprstub), with the
  image of the program behind it. Nothing has to be linked.
}
{$I header.inc}

interface

uses
  Classes, SysUtils, xpr.Types, xpr.Intermediate, xpr.Native.Image;

type
  EBuildError = class(Exception);

const
  // the runtime for the system this was compiled for, as the build of
  // xprstub.lpi names it
  STUB_NAME = 'xprstub-' + {$I %FPCTARGETCPU%} + '-' + {$IFDEF WINDOWS}'win64.exe'{$ELSE}'linux'{$ENDIF};

// Looks for the runtime beside this program, and where its project file puts it
function FindStub(): string;

// IR is as the linker left it, and is used up
procedure BuildExecutable(var IR: TIntermediateCode; const Stub, FileName: string);

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  xpr.Native.CodeGen, xpr.Import.System;

function FindStub(): string;
var Dir: string;
begin
  Dir := ExtractFilePath(ExpandFileName(ParamStr(0)));
  Result := Dir + STUB_NAME;
  if FileExists(Result) then Exit;
  Result := Dir + 'compiler' + PathDelim + 'backends' + PathDelim + 'native_x64' + PathDelim + 'bin' + PathDelim + STUB_NAME;
  if not FileExists(Result) then
    raise EBuildError.Create('The runtime of executables, ' + STUB_NAME + ', is not there: compile ' +
      'compiler/backends/native_x64/xprstub.lpi once');
end;

procedure BuildExecutable(var IR: TIntermediateCode; const Stub, FileName: string);
var
  Image: TProgramImage;
  Output: TMemoryStream;
  Start: Int64;
begin
  {$IFNDEF CPUX86_64}
  raise EBuildError.Create('Executables can only be made by a 64-bit x86 build so far');
  {$ENDIF}
  GenerateImage(IR, {$IFDEF WINDOWS}abiWin64{$ELSE}abiSysV{$ENDIF}, @NativeNameOf, Image);

  Output := TMemoryStream.Create();
  try
    Output.LoadFromFile(Stub);
    Output.Position := Output.Size;
    Start := Output.Position;
    Image.Save(Output);
    Output.WriteQWord(Output.Position - Start);
    Output.WriteQWord(IMAGE_MAGIC);
    // one that runs can not be written to, but it can be replaced
    if FileExists(FileName) and not DeleteFile(FileName) then
      raise EBuildError.Create('Cannot replace ' + FileName);
    Output.SaveToFile(FileName);
  finally
    Output.Free();
  end;
  {$IFDEF UNIX}
  if fpChmod(FileName, &755) <> 0 then
    raise EBuildError.Create('Cannot make ' + FileName + ' executable');
  {$ENDIF}
end;

end.
