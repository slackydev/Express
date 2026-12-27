unit xpr.Native.Callback;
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
  The addresses that a program gives to a library as functions to call.

  Each is a few bytes of code of its own, that load what belongs to it and go
  on in the adapter (TCodeGen.EmitAdapter). They come by the page, written once:
  what they load is in the page behind, so none of them changes after that and
  no page has to be both written to and run.
}
{$I header.inc}

interface

uses xpr.Types;

// Func has the code of a function, or is the record of a lambda:
// [code][count][refs][owner]. What that has captured lives as long as the
// callback. A shared one is made once for each function, and never freed.
function NewCallback(Func: PPointer; Adapter: Pointer; Shared: Boolean): Pointer;
procedure FreeCallback(Address: Pointer);

implementation

uses SysUtils, xpr.Errors, xpr.Objects, xpr.x64, xpr.Native.Image;

type
  PNativeCallback = ^TNativeCallback;
  TNativeCallback = record
    Code:    Pointer; // CB_CODE
    Adapter: Pointer; // CB_ADAPTER
    Closure: array[0..3] of Pointer; // CB_CLOSURE
    Shared:  Boolean;
  end;

const
  PAGE_SIZE  = 4096;
  ENTRY_SIZE = 16;
  PAGE_COUNT = PAGE_SIZE div ENTRY_SIZE;

var
  Lock:  TRTLCriticalSection;
  Pages: array of PByte;

// where the code of entry k loads its callback from
function CallbackAt(Page: PByte; k: Int32): PPointer;
begin
  Result := PPointer(Page + PAGE_SIZE + k * SizeOf(Pointer));
end;

procedure AddPage();
var
  Memory: Pointer;
  Page, P: PByte;
  k: Int32;
begin
  Memory := AllocateExecutableMemory(2 * PAGE_SIZE - 64); // (it has a header)
  if Memory = nil then OutOfMemoryError();
  Page := PByte(PtrUInt(Memory) and not PtrUInt(PAGE_SIZE - 1));
  for k := 0 to PAGE_COUNT - 1 do
  begin
    P := Page + k * ENTRY_SIZE;
    if P < Memory then Continue; // the header
    P[0] := $4C; P[1] := $8B; P[2] := $15;  // mov r10, [rip + ..]
    PInt32(P + 3)^ := PByte(CallbackAt(Page, k)) - (P + 7);
    P[7] := $41; P[8] := $FF; P[9] := $62;  // jmp [r10 + CB_ADAPTER]
    P[10] := CB_ADAPTER;
  end;
  for k := 0 to PAGE_COUNT - 1 do
    CallbackAt(Page, k)^ := nil;
  if not SetMemoryExecutable(Memory, PAGE_SIZE - (PByte(Memory) - Page)) then
    raise RuntimeError.Create('The system does not let this program run its code');
  SetLength(Pages, Length(Pages) + 1);
  Pages[High(Pages)] := Page;
end;

function NewCallback(Func: PPointer; Adapter: Pointer; Shared: Boolean): Pointer;
var
  i, k: Int32;
  Item: PNativeCallback;
begin
  EnterCriticalSection(Lock);
  try
    if Shared then
      for i := 0 to High(Pages) do
        for k := 1 to PAGE_COUNT - 1 do
        begin
          Item := CallbackAt(Pages[i], k)^;
          if (Item <> nil) and Item^.Shared and (Item^.Code = Func^) and (Item^.Adapter = Adapter) then
            Exit(Pages[i] + k * ENTRY_SIZE);
        end;

    Item := AllocMem(SizeOf(TNativeCallback));
    Item^.Code    := Func^;
    Item^.Adapter := Adapter;
    Item^.Shared  := Shared;
    if not Shared then
    begin
      Move(Func^, Item^.Closure, SizeOf(Item^.Closure));
      if Item^.Closure[2] <> nil then XprIncRef(Item^.Closure[2], xtArray);
      if Item^.Closure[3] <> nil then XprIncRef(Item^.Closure[3], xtClass);
    end;

    for i := 0 to High(Pages) + 1 do
    begin
      if i > High(Pages) then AddPage();
      for k := 1 to PAGE_COUNT - 1 do // (the first is the header)
        if CallbackAt(Pages[i], k)^ = nil then
        begin
          CallbackAt(Pages[i], k)^ := Item;
          Exit(Pages[i] + k * ENTRY_SIZE);
        end;
    end;
    Result := nil;
  finally
    LeaveCriticalSection(Lock);
  end;
end;

procedure FreeCallback(Address: Pointer);
var
  i, k: Int32;
  Item: PNativeCallback;
begin
  Item := nil;
  EnterCriticalSection(Lock);
  for i := 0 to High(Pages) do
    if (PByte(Address) > Pages[i]) and (PByte(Address) < Pages[i] + PAGE_SIZE) then
    begin
      k    := (PByte(Address) - Pages[i]) div ENTRY_SIZE;
      Item := CallbackAt(Pages[i], k)^;
      // a shared one may be in use elsewhere
      if (Item <> nil) and Item^.Shared then Item := nil;
      if Item <> nil then CallbackAt(Pages[i], k)^ := nil;
    end;
  LeaveCriticalSection(Lock);
  if Item = nil then Exit;
  XprReleaseManaged(Item^.Closure[2], xtArray, nil, -1);
  XprReleaseManaged(Item^.Closure[3], xtClass, nil, -1);
  FreeMem(Item);
end;

initialization
  InitCriticalSection(Lock);

end.
