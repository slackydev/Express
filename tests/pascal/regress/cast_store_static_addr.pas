program cast_store_static_addr;
{$mode objfpc}
// A string stored through a cast pointer is counted like any other store
// (it was freed under the slot), and the address of a global static array
// taken in one routine is not reused by the next routine.
const
  Sizes: array[0..3] of Int64 = (1, 2, 4, 8);
var
  tbl: array of string;

function SizeA(i: Integer): Int64;
begin
  Result := Sizes[i];
end;

function SizeB(i: Integer): Int64;
begin
  Result := Sizes[i] * 10;
end;

procedure Go;
var buf: array[0..3] of Int64; s: string;
begin
  buf[0] := 0; buf[1] := 0;
  PAnsiString(@buf[0])^ := tbl[0];
  PAnsiString(@buf[1])^ := PAnsiString(@buf[0])^ + 'z';
  PAnsiString(@buf[0])^ := PAnsiString(@buf[0])^ + PAnsiString(@buf[1])^;
  s := PAnsiString(@buf[0])^;
  PAnsiString(@buf[0])^ := '';
  PAnsiString(@buf[1])^ := '';
  WriteLn(s);
end;

begin
  SetLength(tbl, 1);
  tbl[0] := 'x' + IntToStr(1);
  Go;
  Go;
  WriteLn(tbl[0]);
  WriteLn(SizeA(2), ' ', SizeB(3));
end.
