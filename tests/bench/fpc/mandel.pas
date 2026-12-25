program mandel; {$mode objfpc}{$H+}{$minfpconstprec 64}
uses SysUtils, btimer;
procedure main;
var w,h,maxit,total,x,y,it: Int64; ci,cr,zr,zi,tmp,t: Double;
begin
  w := 800; h := 600; maxit := 200; total := 0; t := MarkTime;
  for y := 0 to h-1 do begin
    ci := y*2.0/h - 1.0;
    for x := 0 to w-1 do begin
      cr := x*3.0/w - 2.0; zr := 0; zi := 0; it := 0;
      while (it < maxit) and (zr*zr+zi*zi < 4.0) do begin
        tmp := zr*zr - zi*zi + cr; zi := 2.0*zr*zi + ci; zr := tmp; Inc(it);
      end;
      total += it;
    end;
  end;
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', total);
end;
begin main; end.
