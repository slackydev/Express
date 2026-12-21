unit sockets;
{$zerobasedstrings off}
// FPC's Sockets, on Express's own fp* socket routines. Routines that take
// the address length by pointer forward to the ones that take it by ref.
interface

type
  TSockLen = UInt32;
  PSockLen = ^TSockLen;
  PSockAddr = Pointer;

function fpAccept(s: Int32; addr: PSockAddr; addrlen: PSockLen): Int32;
function fpRecvFrom(s: Int32; buf: Pointer; len, flags: Int32; from: PSockAddr; fromlen: PSockLen): Int32;
function fpGetSockOpt(s, level, optname: Int32; optval: Pointer; optlen: PSockLen): Int32;
function CloseSocket(s: Int32): Int32;

implementation

function fpAccept(s: Int32; addr: PSockAddr; addrlen: PSockLen): Int32;
var n: Int32;
begin
  n := 0;
  if addrlen <> nil then n := addrlen^;
  Result := fpAccept(s, Pointer(addr), n);
  if addrlen <> nil then addrlen^ := n;
end;

function fpRecvFrom(s: Int32; buf: Pointer; len, flags: Int32; from: PSockAddr; fromlen: PSockLen): Int32;
var n: Int32;
begin
  n := 0;
  if fromlen <> nil then n := fromlen^;
  Result := fpRecvFrom(s, buf, len, flags, Pointer(from), n);
  if fromlen <> nil then fromlen^ := n;
end;

function fpGetSockOpt(s, level, optname: Int32; optval: Pointer; optlen: PSockLen): Int32;
var n: Int32;
begin
  n := 0;
  if optlen <> nil then n := optlen^;
  Result := fpGetSockOpt(s, level, optname, optval, n);
  if optlen <> nil then optlen^ := n;
end;

function CloseSocket(s: Int32): Int32;
begin
  Result := fpClose(s);
end;

end.
