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
  Classes, SysUtils, xpr.Types, xpr.Intermediate, xpr.CompilerContext, xpr.Native.Image;

type
  EBuildError = class(Exception);

const
  // the runtime for the system this was compiled for, as the build of
  // xprstub.lpi names it
  STUB_NAME = 'xprstub-' + {$I %FPCTARGETCPU%} + '-' + {$IFDEF WINDOWS}'win64.exe'{$ELSE}'linux'{$ENDIF};

// Looks for the runtime beside this program, and where its project file puts it
function FindStub(): string;

// IR is as the linker left it, and is used up. On Windows AppType says if the
// program has a console. atAuto: it has none if it can open a window. Icon is an
// .ico file or '', and only for Windows: other systems have none in the file.
procedure BuildExecutable(var IR: TIntermediateCode; const Stub, FileName: string; AppType: EAppType = atAuto; const Icon: string = '');

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF WINDOWS}Windows,{$ENDIF}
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

{$IFDEF WINDOWS}
function OpensWindows(const Image: TProgramImage): Boolean;
var i: Int32;
begin
  for i := 0 to High(Image.Slots) do
    if (Image.Slots[i].Kind = slLibrary) and
       (Image.Slots[i].Text.EndsWith(#0'CreateWindowExW') or Image.Slots[i].Text.EndsWith(#0'CreateWindowExA')) then
      Exit(True);
  Result := False;
end;

// Windows gives a program a console if its file says that it wants one
procedure SetNoConsole(Exe: TMemoryStream);
const
  HEADER_AT    = $3C;     // where the offset of the PE header is
  SUBSYSTEM_AT = 24 + 68; // behind the start of that header
  SUBSYSTEM_GUI = 2;
begin
  PWord(Exe.Memory + PInt32(Exe.Memory + HEADER_AT)^ + SUBSYSTEM_AT)^ := SUBSYSTEM_GUI;
end;

// Puts the pictures of an .ico file into the resources of FileName. Windows
// shows the first group of them, which is number 1.
procedure SetIcon(const FileName, Icon: string);
type
  TIconHeader = packed record
    Reserved, Kind, Count: UInt16;
  end;
  // the same in the file and in a resource. Behind it a file has where the
  // picture starts (UInt32), and a resource its number (UInt16)
  TIconEntry = packed record
    Width, Height, Colors, Reserved: Byte;
    Planes, Bits: UInt16;
    Size: UInt32;
  end;
  PIconHeader = ^TIconHeader;
const
  ENTRY_IN_FILE = 16;
var
  Source, Group: TMemoryStream;
  Entry: TIconEntry;
  Offset: UInt32;
  Update: THandle;
  i: Int32;
  Done: Boolean;
begin
  Source := TMemoryStream.Create();
  Group  := TMemoryStream.Create();
  try
    Source.LoadFromFile(Icon);
    if (Source.Size < SizeOf(TIconHeader)) or (PIconHeader(Source.Memory)^.Reserved <> 0) or
       (PIconHeader(Source.Memory)^.Kind <> 1) or (PIconHeader(Source.Memory)^.Count = 0) or
       (Source.Size < SizeOf(TIconHeader) + ENTRY_IN_FILE * PIconHeader(Source.Memory)^.Count) then
      raise EBuildError.Create(Icon + ' is not an .ico file');

    Update := BeginUpdateResourceW(PWideChar(UnicodeString(FileName)), False);
    if Update = 0 then raise EBuildError.Create('Cannot put an icon into ' + FileName);
    Done := False;
    try
      Group.WriteBuffer(Source.Memory^, SizeOf(TIconHeader));
      for i := 1 to PIconHeader(Source.Memory)^.Count do
      begin
        Source.Position := SizeOf(TIconHeader) + ENTRY_IN_FILE * (i - 1);
        Source.ReadBuffer(Entry, SizeOf(Entry));
        Offset := Source.ReadDWord();
        if Int64(Offset) + Entry.Size > Source.Size then
          raise EBuildError.Create(Icon + ' ends in the middle of a picture');
        if not UpdateResourceW(Update, PWideChar(RT_ICON), PWideChar(i), 0, Source.Memory + Offset, Entry.Size) then
          raise EBuildError.Create('Cannot put an icon into ' + FileName);
        Group.WriteBuffer(Entry, SizeOf(Entry));
        Group.WriteWord(i);
      end;
      Done := UpdateResourceW(Update, PWideChar(RT_GROUP_ICON), PWideChar(1), 0, Group.Memory, Group.Size);
    finally
      Done := EndUpdateResourceW(Update, not Done) and Done;
    end;
    if not Done then raise EBuildError.Create('Cannot put an icon into ' + FileName);
  finally
    Group.Free();
    Source.Free();
  end;
end;
{$ENDIF}

procedure BuildExecutable(var IR: TIntermediateCode; const Stub, FileName: string; AppType: EAppType; const Icon: string);
var
  Image: TProgramImage;
  Output: TMemoryStream;
  Start: Int64;
begin
  {$IFNDEF CPUX86_64}
  raise EBuildError.Create('Executables can only be made by a 64-bit x86 build so far');
  {$ENDIF}
  GenerateImage(IR, {$IFDEF WINDOWS}abiWin64{$ELSE}abiSysV{$ENDIF}, @NativeNameOf, Image);

  // one that runs can not be written to, but it can be replaced
  if FileExists(FileName) and not SysUtils.DeleteFile(FileName) then
    raise EBuildError.Create('Cannot replace ' + FileName);

  Output := TMemoryStream.Create();
  try
    Output.LoadFromFile(Stub);
    {$IFDEF WINDOWS}
    if Icon <> '' then
    begin
      // Windows does that in a file, and has to before the program is behind it
      Output.SaveToFile(FileName);
      try
        SetIcon(FileName, Icon);
        Output.LoadFromFile(FileName);
      finally
        SysUtils.DeleteFile(FileName);
      end;
    end;
    if (AppType = atGUI) or ((AppType = atAuto) and OpensWindows(Image)) then SetNoConsole(Output);
    {$ENDIF}
    Output.Position := Output.Size;
    Start := Output.Position;
    Image.Save(Output);
    Output.WriteQWord(Output.Position - Start);
    Output.WriteQWord(IMAGE_MAGIC);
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
