program collatz; {$mode objfpc}{$H+}
uses SysUtils, btimer;
procedure main;
var best,bestn,n,x,steps: Int64; t: Double;
begin
  best := 0; bestn := 0; t := MarkTime;
  for n := 1 to 1000000-1 do begin
    x := n; steps := 0;
    while x <> 1 do begin
      if (x and 1) = 0 then x := x shr 1 else x := 3*x+1;
      Inc(steps);
    end;
    if steps > best then begin best := steps; bestn := n; end;
  end;
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', bestn, ' ', best);
end;
begin main; end.
