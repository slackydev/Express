unit serial;
{$zerobasedstrings off}
// FPC's Serial, on Express's own Ser* routines. Untyped buffers are not
// supported: the buffer is a Char variable.
interface

type
  TSerialHandle = Int32;
  TParityType = TSerialParity;
  TSerialFlag = (RtsCtsFlowControl);
  TSerialFlags = set of TSerialFlag;

procedure SerSetParams(Handle: TSerialHandle; BitsPerSec: Int32; ByteSize: Int32;
  Parity: TParityType; StopBits: Int32; Flags: TSerialFlags);
function SerRead(Handle: TSerialHandle; var Buffer: Char; Count: Int32): Int32;
function SerWrite(Handle: TSerialHandle; var Buffer: Char; Count: Int32): Int32;

implementation

procedure SerSetParams(Handle: TSerialHandle; BitsPerSec: Int32; ByteSize: Int32;
  Parity: TParityType; StopBits: Int32; Flags: TSerialFlags);
var F: Int32;
begin
  F := 0;
  if RtsCtsFlowControl in Flags then F := 1;
  SerSetParams(Int32(Handle), BitsPerSec, ByteSize, Parity, StopBits, F);
end;

function SerRead(Handle: TSerialHandle; var Buffer: Char; Count: Int32): Int32;
begin
  Result := SerRead(Int32(Handle), Pointer(@Buffer), Count);
end;

function SerWrite(Handle: TSerialHandle; var Buffer: Char; Count: Int32): Int32;
begin
  Result := SerWrite(Int32(Handle), Pointer(@Buffer), Count);
end;

end.
