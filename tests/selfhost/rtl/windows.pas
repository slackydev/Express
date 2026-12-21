unit Windows;
{$zerobasedstrings off}
// Stand-in for FPC's Windows unit: what Express's own source uses on Windows.
// Libraries go through Express's native LoadLib / GetProc / FreeLib, as in
// dynlibs.pas; the console colours are left out; there is no executable
// memory, so the native JIT stays off (as fpmmap does in baseunix.pas).
interface

type
  TLibHandle = Int64;
  HANDLE = PtrUInt;
  HMODULE = PtrUInt;
  DWORD = UInt32;
  PDWORD = ^DWORD;
  BOOL = Boolean;
  COORD = record
    X, Y: Int16;
  end;
  SMALL_RECT = record
    Left, Top, Right, Bottom: Int16;
  end;
  CONSOLE_SCREEN_BUFFER_INFO = record
    dwSize, dwCursorPosition: COORD;
    wAttributes: UInt16;
    srWindow: SMALL_RECT;
    dwMaximumWindowSize: COORD;
  end;

const
  NilHandle: TLibHandle = 0;
  STD_OUTPUT_HANDLE = DWORD(-11);
  MEM_COMMIT = $1000; MEM_RESERVE = $2000; MEM_RELEASE = $8000;
  PAGE_READWRITE = $04; PAGE_EXECUTE_READ = $20; PAGE_EXECUTE_READWRITE = $40;

function LoadLibrary(Name: PChar): TLibHandle; overload;
function LoadLibrary(const Name: string): TLibHandle; overload;
function GetProcAddress(Lib: TLibHandle; ProcName: string): Pointer;
function FreeLibrary(Lib: TLibHandle): Boolean;

// no clock: the counter stays 0 (as fpGetTimeOfDay in baseunix.pas)
function QueryPerformanceFrequency(var Frequency: Int64): BOOL;
function QueryPerformanceCounter(var Count: Int64): BOOL;

function GetStdHandle(nStdHandle: DWORD): HANDLE;
function GetConsoleScreenBufferInfo(hConsole: HANDLE; var Info: CONSOLE_SCREEN_BUFFER_INFO): BOOL;
function SetConsoleTextAttribute(hConsole: HANDLE; wAttributes: UInt16): BOOL;

function VirtualAlloc(lpAddress: Pointer; dwSize: PtrUInt; flAllocationType, flProtect: DWORD): Pointer;
function VirtualProtect(lpAddress: Pointer; dwSize: PtrUInt; flNewProtect: DWORD; lpflOldProtect: PDWORD): BOOL;
function VirtualFree(lpAddress: Pointer; dwSize: PtrUInt; dwFreeType: DWORD): BOOL;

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
  Result := Pointer(GetProc(Lib, ProcName));
end;

function FreeLibrary(Lib: TLibHandle): Boolean;
begin
  FreeLib(Lib);
  Result := True;
end;

function QueryPerformanceFrequency(var Frequency: Int64): BOOL;
begin
  Frequency := 1;
  Result := True;
end;

function QueryPerformanceCounter(var Count: Int64): BOOL;
begin
  Count := 0;
  Result := True;
end;

function GetStdHandle(nStdHandle: DWORD): HANDLE;
begin
  Result := 0;
end;

function GetConsoleScreenBufferInfo(hConsole: HANDLE; var Info: CONSOLE_SCREEN_BUFFER_INFO): BOOL;
begin
  Info.wAttributes := 7;
  Result := False;
end;

function SetConsoleTextAttribute(hConsole: HANDLE; wAttributes: UInt16): BOOL;
begin
  Result := False;
end;

function VirtualAlloc(lpAddress: Pointer; dwSize: PtrUInt; flAllocationType, flProtect: DWORD): Pointer;
begin
  Result := nil;
end;

function VirtualProtect(lpAddress: Pointer; dwSize: PtrUInt; flNewProtect: DWORD; lpflOldProtect: PDWORD): BOOL;
begin
  Result := False;
end;

function VirtualFree(lpAddress: Pointer; dwSize: PtrUInt; dwFreeType: DWORD): BOOL;
begin
  Result := False;
end;

end.
