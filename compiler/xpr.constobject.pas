unit xpr.ConstObject;
{
  Author: Jarl K. Holta
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  Constant objects: TFoo(Pointer(-1)), a constant address used as an object.

  Nothing at -1 can hold the references that an object is counted with, so the
  compiler puts a constant object in its place, as a string literal is a constant
  string. There is one for each address, kept for the life of the process, so it
  equals itself and nothing else, whatever unit it comes from. It has more
  references than a script can give back: it is counted like any object, with no
  check for it, and never freed.

  It is an identity, and no more. It has no class, so `is`, `as` and a virtual
  call raise an error. Its fields lie in memory that cannot be touched: to read or
  write one is an access violation.
}
{$I header.inc}

interface

function ConstObject(Address: Int64): Pointer;
function ConstObjectAddress(Obj: Pointer; out Address: Int64): Boolean;

implementation

uses
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  SysUtils;

const
  HEAD_SIZE  = 64 * 1024;   // whole pages, on any system: the header is at its end
  FIELD_SIZE = 1024 * 1024; // more than the fields of a class take

var
  Lock: TRTLCriticalSection;
  Objects: array of record Address: Int64; Obj: Pointer; end;

function NewConstObject(): Pointer;
var
  Base: Pointer;
  Header: PSizeInt;
begin
  {$IFDEF WINDOWS}
  Base := VirtualAlloc(nil, HEAD_SIZE + FIELD_SIZE, MEM_RESERVE, PAGE_NOACCESS);
  if (Base <> nil) and (VirtualAlloc(Base, HEAD_SIZE, MEM_COMMIT, PAGE_READWRITE) = nil) then
  begin
    VirtualFree(Base, 0, MEM_RELEASE);
    Base := nil;
  end;
  {$ELSE}
  Base := fpmmap(nil, HEAD_SIZE + FIELD_SIZE, PROT_NONE, MAP_PRIVATE or MAP_ANONYMOUS, -1, 0);
  if PtrInt(Base) = -1 then
    Base := nil
  else if fpmprotect(Base, HEAD_SIZE, PROT_READ or PROT_WRITE) <> 0 then
  begin
    fpmunmap(Base, HEAD_SIZE + FIELD_SIZE);
    Base := nil;
  end;
  {$ENDIF}
  if Base = nil then
    raise EOutOfMemory.Create('No memory for a constant object');

  Result := Base + HEAD_SIZE;
  Header := Result - 3 * SizeOf(SizeInt);
  Header[0] := -1;                  // VMT index: no class
  Header[1] := High(SizeInt) div 2; // references
  Header[2] := -1;                  // place in the list of the cycle collector: none
end;

// The object that stands for a constant address
function ConstObject(Address: Int64): Pointer;
var i: Int32;
begin
  EnterCriticalSection(Lock);
  try
    for i := 0 to High(Objects) do
      if Objects[i].Address = Address then Exit(Objects[i].Obj);
    Result := NewConstObject();
    SetLength(Objects, Length(Objects) + 1);
    Objects[High(Objects)].Address := Address;
    Objects[High(Objects)].Obj     := Result;
  finally
    LeaveCriticalSection(Lock);
  end;
end;

// The address that Obj stands for, False if it is no constant object
function ConstObjectAddress(Obj: Pointer; out Address: Int64): Boolean;
var i: Int32;
begin
  Result  := False;
  Address := 0;
  EnterCriticalSection(Lock);
  try
    for i := 0 to High(Objects) do
      if Objects[i].Obj = Obj then
      begin
        Address := Objects[i].Address;
        Exit(True);
      end;
  finally
    LeaveCriticalSection(Lock);
  end;
end;

procedure FreeObjects();
var i: Int32;
begin
  for i := 0 to High(Objects) do
    {$IFDEF WINDOWS}
    VirtualFree(Objects[i].Obj - HEAD_SIZE, 0, MEM_RELEASE);
    {$ELSE}
    fpmunmap(Objects[i].Obj - HEAD_SIZE, HEAD_SIZE + FIELD_SIZE);
    {$ENDIF}
  Objects := nil;
end;

initialization
  InitCriticalSection(Lock);

finalization
  FreeObjects();
  DoneCriticalSection(Lock);

end.
