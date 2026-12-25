program strcat; {$mode objfpc}{$H+}
uses SysUtils, btimer;
procedure main;
var s: AnsiString; i,commas: Int64; t: Double;
begin
  t := MarkTime; s := '';
  for i := 0 to 50000-1 do begin s := s + IntToStr(i mod 1000); s := s + ','; end;
  commas := 0; for i := 1 to Length(s) do if Ord(s[i]) = 44 then Inc(commas);
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', Length(s), ' ', commas);
end;
begin main; end.
