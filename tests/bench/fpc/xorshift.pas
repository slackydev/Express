program xorshift; {$mode objfpc}{$H+}
uses SysUtils, btimer;
procedure main;
var s,acc: UInt64; i: Int64; t: Double;
begin
  s := 88172645463325252; acc := 0; t := MarkTime;
  for i := 0 to 50000000-1 do begin
    s := s xor (s shl 13); s := s xor (s shr 7); s := s xor (s shl 17); acc := acc + (s and 255);
  end;
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', acc);
end;
begin main; end.
