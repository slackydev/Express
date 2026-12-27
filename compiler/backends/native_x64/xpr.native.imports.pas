unit xpr.Native.Imports;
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
  The natives of the system library for programs that were compiled to an
  executable: the same source as the compiler's own (xpr.import.system), by
  their names.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types;

// The address of a native routine or variable, nil if there is none of that name
function NativeByName(const Name: string): Pointer;

implementation

uses
  Classes, Math, DateUtils, StrUtils, serial, sockets, DynLibs,
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  xpr.Errors, xpr.Utils, xpr.Objects, xpr.Cycles, xpr.Waiting, xpr.MainThread;

function ProgramClasses(): PVMTList;
begin
  Result := GActiveVMTs;
end;

procedure WriteProgramText(const Text: string);
begin
  Write(Text);
end;

procedure XprUnregisterAndFreeClosure(FuncPtr: Pointer);
begin
  raise RuntimeError.Create('Callbacks are not supported in an executable yet');
end;

{$I xpr.inc.import.system.inc}
{$I xpr.inc.import.sort.inc}
{$I xpr.inc.import.atomic.inc}
{$I xpr.inc.import.names.inc}

function NativeByName(const Name: string): Pointer;
var i: Int32;
begin
  for i := 0 to High(NATIVES) do
    if NATIVES[i].Name = Name then Exit(NATIVES[i].Ptr);
  Result := nil;
end;

initialization
  InitCriticalSection(AtomicLock);

end.
