unit xpr.Objects;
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
  The objects, strings and arrays of a running program: how references to them
  are counted, and how they are freed.

  Every backend uses this, however it runs the code: the interpreter and its
  JIT, and programs that were compiled to an executable.
}
{$I header.inc}
{$hints off}
{$R-}

interface

uses
  SysUtils, xpr.Types;

// =============================================================================
// Internal FPC memory manager hooks
// We piggyback heavily on FPCs native refcounting for strings and arrays.
// It saves us writing a lot of garbage collection logic from scratch.
// =============================================================================

{$IFDEF EXPRESS}
procedure fpc_dynarray_incr_ref(p: Pointer);
procedure fpc_dynarray_decr_ref(var p: Pointer; typeinfo: Pointer);
procedure fpc_ansistr_incr_ref(s: Pointer);
procedure fpc_ansistr_decr_ref(var s: Pointer);
procedure fpc_unicodestr_incr_ref(s: Pointer);
procedure fpc_unicodestr_decr_ref(var s: Pointer);
{$ELSE}
procedure fpc_dynarray_incr_ref(p: Pointer);
  [external name 'FPC_DYNARRAY_INCR_REF'];

procedure fpc_dynarray_decr_ref(var p: Pointer; typeinfo: Pointer);
  [external name 'FPC_DYNARRAY_DECR_REF'];

procedure fpc_ansistr_incr_ref(s: Pointer);
  [external name 'FPC_ANSISTR_INCR_REF'];

procedure fpc_ansistr_decr_ref(var s: Pointer);
  [external name 'FPC_ANSISTR_DECR_REF'];

procedure fpc_unicodestr_incr_ref(s: Pointer);
  [external name 'FPC_UNICODESTR_INCR_REF'];

procedure fpc_unicodestr_decr_ref(var s: Pointer);
  [external name 'FPC_UNICODESTR_DECR_REF'];
{$ENDIF}

threadvar
  // VMTs of the program running on this thread (set when it starts to run).
  GActiveVMTs: PVMTList;
  // The exception that this thread is handling, or nil (Pascal's ExceptObject)
  GHandledException: Pointer;

// Releases the managed fields of a class instance by its runtime class, so a
// field declared in a subclass is released even when the object is freed
// through a variable of a parent type.
procedure XprFinalizeObject(Obj: Pointer);
procedure XprReleaseManaged(var P: Pointer; BaseType: EExpressBaseType; const Fields: TManagedFields; Index: Int32);

function XprReleaseObject(Obj: Pointer; Done: Boolean): Pointer;
function XprFreeBody(Obj: Pointer): PtrInt;
function XprMarkDestroyed(Obj: Pointer): Boolean;
function XprFinishDestroyed(Obj: Pointer): Pointer;

// An object of the class, with one reference. The address is that of its
// fields, the header is before it: [class][references][size]
function XprNewObject(Table: TVirtualMethodTable): Pointer;

// A new exception of the class that Template is an object of. The fields besides
// Message are zero, which is all that the built-in ones have.
function XprExceptionLike(Template: Pointer; const Message: string): Pointer;

procedure XprIncRef(P: Pointer; BaseType: EExpressBaseType);

// P becomes nil when it was the last reference
procedure XprDecRef(var P: Pointer; BaseType: EExpressBaseType);

// Is class ID the class or interface Other, or does it come from it?
function XprInherits(const Classes: TVMTList; ID, Other: Int32): Boolean;

// Frees an object whose last reference is gone, and what it alone kept. For
// where no script can run, so their Free is not called.
procedure XprDestroyObject(Obj: Pointer);

// The exception that this thread handles from here on
procedure NoteHandled(Obj: Pointer);

procedure UniqueLiteralStr(Slot: Pointer); inline;

implementation

uses
  xpr.Cycles;

{$IFDEF EXPRESS}
// Compiled by Express: no FPC runtime to link against. The values are the
// running Express's own strings and arrays, so its own assignments keep the
// counts: a string slot is taken over by a local (released when it ends)
// or copied into one (counted up), then the local is let go raw.
procedure fpc_dynarray_incr_ref(p: Pointer);
begin
  if (p <> nil) and (PSizeInt(p - 2*SizeOf(SizeInt))^ > 0) then
    Inc(PSizeInt(p - 2*SizeOf(SizeInt))^);
end;

procedure fpc_dynarray_decr_ref(var p: Pointer; typeinfo: Pointer);
begin
  // an array of the script: its items are released by the script's own code
  if (p <> nil) and (PSizeInt(p - 2*SizeOf(SizeInt))^ > 0) then
  begin
    Dec(PSizeInt(p - 2*SizeOf(SizeInt))^);
    if PSizeInt(p - 2*SizeOf(SizeInt))^ = 0 then
      FreeMem(p - 2*SizeOf(SizeInt));
  end;
  p := nil;
end;

procedure fpc_ansistr_incr_ref(s: Pointer);
var h: AnsiString;
begin
  h := PAnsiString(@s)^;  // counted up
  PPointer(@h)^ := nil;   // and let go without counting down
end;

procedure fpc_ansistr_decr_ref(var s: Pointer);
var h: AnsiString;
begin
  PPointer(@h)^ := s;     // h owns the reference now, released at the end
  s := nil;
end;

procedure fpc_unicodestr_incr_ref(s: Pointer);
var h: UnicodeString;
begin
  h := PUnicodeString(@s)^;
  PPointer(@h)^ := nil;
end;

procedure fpc_unicodestr_decr_ref(var s: Pointer);
var h: UnicodeString;
begin
  PPointer(@h)^ := s;
  s := nil;
end;
{$ENDIF}

// Copy-on-write for literals only. Slot is the address of an AnsiString
// variable. A constant string (a literal from the string table, or a Pascal
// constant) gets its own copy; any other string, shared or not, is written
// in place as before.
procedure UniqueLiteralStr(Slot: Pointer); inline;
var
  S: Pointer;
begin
  S := PPointer(Slot)^;
  if (S <> nil) and XprStrIsConst(S) then
    UniqueString(PAnsiString(Slot)^);
end;

threadvar
  GDying:     Pointer; // objects to free, linked through their refcount words
  GReleasing: Boolean;

// a routine of its own: a threadvar takes a call, which Run stays free of
procedure NoteHandled(Obj: Pointer);
begin
  GHandledException := Obj;
end;

// Queues an object whose last reference is gone. The + 1 keeps its count from
// being 0, which a cycle collection would take for garbage.
procedure QueueDying(Obj: Pointer);
begin
  PSizeInt(Obj - 2*SizeOf(SizeInt))^ := SizeInt(GDying) + 1;
  GDying := Obj;
end;

function NextDying(): Pointer;
begin
  Result := GDying;
  GDying := Pointer(PSizeInt(Result - 2*SizeOf(SizeInt))^ - 1);
end;

// Frees an object whose last reference is gone, then those it alone kept.
// One after the other: a long list would overflow the stack if nested.
// Used where no script can run, so their Free is not called.
procedure XprDestroyObject(Obj: Pointer);
var
  Last: Pointer;
begin
  Last := GDying; // a release further out handles these
  QueueDying(Obj);
  if GReleasing then Exit;
  GReleasing := True;
  try
    while GDying <> Last do
    begin
      Obj := NextDying();
      XprFinalizeObject(Obj);
      FreeMem(Obj - 3*SizeOf(SizeInt));
    end;
  finally
    GReleasing := False;
  end;
end;

// Frees the objects that wait, up to one whose Free has to run: that is returned
function ReleaseDying(): Pointer;
var Obj: Pointer;
begin
  Result := nil;
  while (GDying <> nil) and (Result = nil) do
  begin
    Obj := NextDying();
    if XprFreeBody(Obj) <> -1 then
    begin
      PSizeInt(Obj - 2*SizeOf(SizeInt))^ := 1;
      Result := Obj;
    end else
    begin
      XprFinalizeObject(Obj);
      FreeMem(Obj - 3*SizeOf(SizeInt));
    end;
  end;
end;

// The same for a script: stops at an object whose class has a Free, and returns
// it with its count at 1. The script runs that, then calls again with Done set.
// (No try..finally, it costs too much here: the next call resets GReleasing.)
function XprReleaseObject(Obj: Pointer; Done: Boolean): Pointer;
begin
  Result := nil;
  if Done then
  begin
    if {$IFDEF CPU64}InterlockedDecrement64(PInt64(Obj - 2*SizeOf(SizeInt))^)
       {$ELSE}InterlockedDecrement(PLongInt(Obj - 2*SizeOf(SizeInt))^){$ENDIF} > 0 then
      Obj := nil; // its Free stored it somewhere: it lives on
  end
  else if XprFreeBody(Obj) <> -1 then
    Exit(Obj);

  GReleasing := True;
  if Obj <> nil then
  begin
    XprFinalizeObject(Obj);
    FreeMem(Obj - 3*SizeOf(SizeInt));
  end;
  Result := ReleaseDying();
  GReleasing := False;
end;

// In the size word of an object whose Destroy has run while references to it
// were left (Pascal: x.Free). It only waits for those to go.
const
  DESTROYED = -2;

// Code location of the Free of an object's runtime class, -1 if it has none
// that is still to run
function XprFreeBody(Obj: Pointer): PtrInt;
begin
  Result := -1;
  if (GActiveVMTs <> nil) and (PSizeInt(Obj - SizeOf(SizeInt))^ <> DESTROYED) then
    Result := GActiveVMTs^.Data[PSizeInt(Obj - 3*SizeOf(SizeInt))^].FreeAddr;
end;

// Before the Destroy of a Pascal object runs: it runs only once, however many
// references are left. False for an object that has none to run at once.
function XprMarkDestroyed(Obj: Pointer): Boolean;
var
  VMTIndex: SizeInt;
  VMT: TVirtualMethodTable;
begin
  Result := False;
  if GActiveVMTs = nil then Exit;
  VMTIndex := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if (VMTIndex < 0) or (PSizeInt(Obj - SizeOf(SizeInt))^ = DESTROYED) then Exit;
  VMT := GActiveVMTs^.Data[VMTIndex];
  if not VMT.DestroyOnFree then Exit;
  if VMT.Cycles <> nil then TCycleHeap(VMT.Cycles).Remove(Obj);
  PSizeInt(Obj - SizeOf(SizeInt))^ := DESTROYED;
  Result := True;
end;

// After it: gives up what the object refers to, while its own memory stays for
// the references that are left. Returns an object whose Free has to run first.
function XprFinishDestroyed(Obj: Pointer): Pointer;
begin
  GReleasing := True;
  XprFinalizeObject(Obj);
  Result := ReleaseDying();
  GReleasing := False;
end;

function XprNewObject(Table: TVirtualMethodTable): Pointer;
begin
  Result := AllocMem(Table.ObjectSize);
  PSizeInt(Result)[0] := Table.SelfID;
  // The result slot of the caller is the first owner. A named variable adds
  // its own reference, and the one of an unused temporary is collected.
  PSizeInt(Result)[1] := 1;
  PSizeInt(Result)[2] := Table.ObjectSize;
  Inc(Result, 3*SizeOf(SizeInt));
  if Table.Cycles <> nil then
    TCycleHeap(Table.Cycles).Add(Result);
end;

function XprExceptionLike(Template: Pointer; const Message: string): Pointer;
const
  HEADER = 3*SizeOf(SizeInt);
var
  Size: SizeInt;
begin
  Size   := PSizeInt(Template - SizeOf(SizeInt))^;
  Result := AllocMem(Size);
  Move((Template - HEADER)^, Result^, HEADER);
  Inc(Result, HEADER);
  PSizeInt(Result - 2*SizeOf(SizeInt))^ := 1;
  PAnsiString(Result)^ := Message;
end;

procedure XprIncRef(P: Pointer; BaseType: EExpressBaseType);
begin
  if P = nil then Exit;
  case BaseType of
    xtAnsiString:    fpc_ansistr_incr_ref(P);
    xtUnicodeString: fpc_unicodestr_incr_ref(P);
    xtArray:         fpc_dynarray_incr_ref(P);
    xtClass:
      {$IFDEF CPU64}
      InterlockedIncrement64(PInt64(P - 2*SizeOf(SizeInt))^);
      {$ELSE}
      InterlockedIncrement(PLongInt(P - 2*SizeOf(SizeInt))^);
      {$ENDIF}
  end;
end;

procedure XprDecRef(var P: Pointer; BaseType: EExpressBaseType);
begin
  if P = nil then Exit;
  case BaseType of
    xtAnsiString:    fpc_ansistr_decr_ref(P);
    xtUnicodeString: fpc_unicodestr_decr_ref(P);
    xtArray:         fpc_dynarray_decr_ref(P, nil);
    xtClass:
      {$IFDEF CPU64}
      if InterlockedDecrement64(PInt64(P - 2*SizeOf(SizeInt))^) <= 0 then
      {$ELSE}
      if InterlockedDecrement(PLongInt(P - 2*SizeOf(SizeInt))^) <= 0 then
      {$ENDIF}
      begin
        XprDestroyObject(P);
        P := nil;
      end;
  end;
end;

function XprInherits(const Classes: TVMTList; ID, Other: Int32): Boolean;
var i: Int32;
begin
  for i := 0 to High(Classes.Data[ID].Interfaces) do
    if Classes.Data[ID].Interfaces[i] = Other then Exit(True);
  while ID <> -1 do
  begin
    if ID = Other then Exit(True);
    ID := Classes.Data[ID].ParentID;
  end;
  Result := False;
end;

procedure XprReleaseFields(Base: Pointer; const Fields: TManagedFields; First, Last: Int32); forward;

// Fields[Index] describes P; without one (Index -1) array items are not released.
procedure XprReleaseManaged(var P: Pointer; BaseType: EExpressBaseType; const Fields: TManagedFields; Index: Int32);
var
  k: SizeInt;
begin
  if P = nil then Exit;
  case BaseType of
    xtAnsiString:    fpc_ansistr_decr_ref(P);
    xtUnicodeString: fpc_unicodestr_decr_ref(P);
    xtArray:
      begin
        // header is [refcount][high] before the elements, as __array_setlength
        // builds it; a negative refcount marks a constant
        if PSizeInt(P - 2*SizeOf(SizeInt))^ > 0 then
        {$IFDEF CPU64}
          if InterlockedDecrement64(PInt64(P - 2*SizeOf(SizeInt))^) = 0 then
        {$ELSE}
          if InterlockedDecrement(PLongInt(P - 2*SizeOf(SizeInt))^) = 0 then
        {$ENDIF}
          begin
            if (Index >= 0) and (Fields[Index].ItemLast >= Fields[Index].ItemFirst) then
              for k := 0 to PSizeInt(P - SizeOf(SizeInt))^ do
                XprReleaseFields(P + k * Fields[Index].ItemSize, Fields, Fields[Index].ItemFirst, Fields[Index].ItemLast);
            FreeMem(P - 2*SizeOf(SizeInt));
          end;
      end;
    xtClass:
      begin
        {$IFDEF CPU64}
        if InterlockedDecrement64(PInt64(P - 2*SizeOf(SizeInt))^) <= 0 then
        {$ELSE}
        if InterlockedDecrement(PLongInt(P - 2*SizeOf(SizeInt))^) <= 0 then
        {$ENDIF}
          XprDestroyObject(P);
      end;
  end;
  P := nil;
end;

procedure XprReleaseFields(Base: Pointer; const Fields: TManagedFields; First, Last: Int32);
var
  k: Int32;
  n: SizeInt;
  Slot: PPointer;
begin
  for k := First to Last do
  begin
    if Fields[k].BaseType = xtRecord then // a static array
    begin
      for n := 0 to Fields[k].Count - 1 do
        XprReleaseFields(Base + Fields[k].Offset + n * Fields[k].ItemSize, Fields, Fields[k].ItemFirst, Fields[k].ItemLast);
      Continue;
    end;
    Slot := PPointer(Base + Fields[k].Offset);
    XprReleaseManaged(Slot^, Fields[k].BaseType, Fields, k);
  end;
end;

procedure XprFinalizeObject(Obj: Pointer);
var
  VMTIndex: SizeInt;
  VMT: TVirtualMethodTable;
begin
  if (Obj = nil) or (GActiveVMTs = nil) then Exit;
  VMTIndex := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if (VMTIndex < 0) or (VMTIndex > GActiveVMTs^.High()) then Exit;
  VMT := GActiveVMTs^.Data[VMTIndex];
  if VMT = nil then Exit;
  if (VMT.Cycles <> nil) and (PSizeInt(Obj - SizeOf(SizeInt))^ <> DESTROYED) then
    TCycleHeap(VMT.Cycles).Remove(Obj);
  XprReleaseFields(Obj, VMT.ManagedFields, 0, VMT.ManagedCount - 1);
end;

end.
