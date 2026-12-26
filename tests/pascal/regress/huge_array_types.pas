// array[0..MaxInt - 1] of Byte behind a pointer
program fn;{$mode objfpc}{$H+}
type TB = array[0..MaxInt-1] of Byte; PB=^TB;
  EE=(a,b,c); TS=set of EE;
  function FullNil(p: Pointer; Size: Integer): Boolean;
  var
    i: Integer;
  begin
    if (p = nil) then
      Exit(True);
    case Size of
      SizeOf(UInt8):  Result := PUInt8(p)^  = 0;
      SizeOf(UInt16): Result := PUInt16(p)^ = 0;
      SizeOf(UInt32): Result := PUInt32(p)^ = 0;
      SizeOf(UInt64): Result := PUInt64(p)^ = 0;
      else
      begin
        for i := 0 to Size - 1 do
          if (PB(p)^[i] <> 0) then
            Exit(False);
        Result := True;
      end;
    end;
  end;
var x: array[0..31] of Byte; i: Integer; pp: Pointer; q: ^Byte; s: TS;
begin
  FillChar(x,32,0);
  for i in [1,2,3,4,8,16,32] do Write(FullNil(@x, i),' ');
  x[0]:=1; for i in [1,2,3,4,8,16,32] do Write(FullNil(@x, i),' ');
  pp := AllocMem(16); Write(FullNil(pp,16)); s:=[]; s:=s+[a]; Write(b in s, a in s, FullNil(@s,SizeOf(s)));
  WriteLn;
end.
