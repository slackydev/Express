unit BaseUnix;
{$zerobasedstrings off}
// Stand-in for FPC's BaseUnix: what Express's own source uses.
interface

type
  TTimeVal = record
    tv_sec, tv_usec: Int64;
  end;
  PTimeVal = ^TTimeVal;
  PFDSet = Pointer;
  TTimeZone = record
    tz_minuteswest, tz_dsttime: Int32;
  end;
  PTimeZone = ^TTimeZone;

function fpGetTimeOfDay(tp: PTimeVal; tzp: PTimeZone): Int32;

// No mmap in Express: fpmmap always fails, so the native JIT stays off
const
  PROT_READ = 1; PROT_WRITE = 2; PROT_EXEC = 4;
  MAP_PRIVATE = 2; MAP_ANONYMOUS = $20; MAP_ANON = $20;
  MAP_FAILED = Pointer(-1);

function fpmmap(start: Pointer; len: SizeUInt; prot, flags, fd: Int32; offset: Int64): Pointer;
function fpmunmap(start: Pointer; len: SizeUInt): Int32;
function fpmprotect(addr: Pointer; len: SizeUInt; prot: Int32): Int32;
function fpgeterrno: Int32;

implementation

function fpmmap(start: Pointer; len: SizeUInt; prot, flags, fd: Int32; offset: Int64): Pointer;
begin
  Result := MAP_FAILED;
end;

function fpmunmap(start: Pointer; len: SizeUInt): Int32;
begin
  Result := -1;
end;

function fpmprotect(addr: Pointer; len: SizeUInt; prot: Int32): Int32;
begin
  Result := -1;
end;

function fpgeterrno: Int32;
begin
  Result := 0;
end;

function fpGetTimeOfDay(tp: PTimeVal; tzp: PTimeZone): Int32;
begin
  tp^.tv_sec := 0;
  tp^.tv_usec := 0;
  Result := 0;
end;

end.
