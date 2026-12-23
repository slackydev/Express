unit dynlibs;
{$zerobasedstrings off}
// FPC's dynlibs on Express's native LoadLib / GetProc / FreeLib.
interface

type
  TLibHandle = PtrInt;

const
  NilHandle: TLibHandle = 0;

function LoadLibrary(Name: PChar): TLibHandle; overload;
function LoadLibrary(const Name: string): TLibHandle; overload;
function GetProcAddress(Lib: TLibHandle; ProcName: string): Pointer;
function FreeLibrary(Lib: TLibHandle): Boolean;
function UnloadLibrary(Lib: TLibHandle): Boolean;

implementation

function LoadLibrary(Name: PChar): TLibHandle;
begin
  Result := LoadLib(string(Name));
end;

function LoadLibrary(const Name: string): TLibHandle;
begin
  Result := LoadLib(Name);
end;

function GetProcAddress(Lib: TLibHandle; ProcName: string): Pointer;
begin
  Result := Pointer(PtrInt(GetProc(Lib, ProcName)));
end;

function FreeLibrary(Lib: TLibHandle): Boolean;
begin
  FreeLib(Lib);
  Result := True;
end;

function UnloadLibrary(Lib: TLibHandle): Boolean;
begin
  Result := FreeLibrary(Lib);
end;

end.
