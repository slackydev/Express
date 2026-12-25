program life; {$mode objfpc}{$H+}
uses SysUtils, btimer;
type TGrid = array of array of Int8;
procedure main;
var n,i,j,gen,c,alive: Int64; g,g2,tmp: TGrid; t: Double;
begin
  n := 400; SetLength(g,n,n); SetLength(g2,n,n);
  for i := 0 to n-1 do for j := 0 to n-1 do if ((i*7+j*13) mod 5) = 0 then g[i][j] := 1;
  t := MarkTime;
  for gen := 0 to 99 do begin
    for i := 1 to n-2 do for j := 1 to n-2 do begin
      c := g[i-1][j-1]+g[i-1][j]+g[i-1][j+1]+g[i][j-1]+g[i][j+1]+g[i+1][j-1]+g[i+1][j]+g[i+1][j+1];
      if (c = 3) or ((c = 2) and (g[i][j] = 1)) then g2[i][j] := 1 else g2[i][j] := 0;
    end;
    tmp := g; g := g2; g2 := tmp;
  end;
  alive := 0; for i := 0 to n-1 do for j := 0 to n-1 do alive += g[i][j];
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', alive);
end;
begin main; end.
