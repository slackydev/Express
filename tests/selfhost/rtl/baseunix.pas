unit BaseUnix;
{$zerobasedstrings off}
// Stand-in for FPC's BaseUnix: what Express's own source uses, on libc
// (Linux's libc.so.6) through the FFI.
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

// Linux's values
const
  PROT_READ = 1; PROT_WRITE = 2; PROT_EXEC = 4;
  MAP_PRIVATE = 2; MAP_ANONYMOUS = $20; MAP_ANON = $20;
  MAP_FAILED = Pointer(-1);

function fpmmap(start: Pointer; len: SizeUInt; prot, flags, fd: Int32; offset: Int64): Pointer;
function fpmunmap(start: Pointer; len: SizeUInt): Int32;
function fpmprotect(addr: Pointer; len: SizeUInt; prot: Int32): Int32;
function fpgeterrno: Int32;

implementation

function c_mmap(start: Pointer; len: SizeUInt; prot, flags, fd: Int32; offset: Int64): Pointer; cdecl; external 'libc.so.6' name 'mmap';
function c_munmap(start: Pointer; len: SizeUInt): Int32; cdecl; external 'libc.so.6' name 'munmap';
function c_mprotect(addr: Pointer; len: SizeUInt; prot: Int32): Int32; cdecl; external 'libc.so.6' name 'mprotect';
function c_errno_location(): Pointer; cdecl; external 'libc.so.6' name '__errno_location';
function c_gettimeofday(tp: PTimeVal; tzp: PTimeZone): Int32; cdecl; external 'libc.so.6' name 'gettimeofday';

function fpmmap(start: Pointer; len: SizeUInt; prot, flags, fd: Int32; offset: Int64): Pointer;
begin
  Result := c_mmap(start, len, prot, flags, fd, offset);
end;

function fpmunmap(start: Pointer; len: SizeUInt): Int32;
begin
  Result := c_munmap(start, len);
end;

function fpmprotect(addr: Pointer; len: SizeUInt; prot: Int32): Int32;
begin
  Result := c_mprotect(addr, len, prot);
end;

function fpgeterrno: Int32;
type PErr = ^Int32;
begin
  Result := PErr(c_errno_location())^;
end;

function fpGetTimeOfDay(tp: PTimeVal; tzp: PTimeZone): Int32;
begin
  Result := c_gettimeofday(tp, tzp);
end;

end.
