// pointers to procedure variables
{$mode objfpc}
type TP = procedure(x: Integer); PP = ^TP; TR = record F: TP; end;
procedure A(x: Integer); begin writeln('A', x); end;
procedure V(p: TP; k: PP); begin writeln('PP'); k^(1); end;
procedure W(p: TP); overload; begin writeln('val'); end;
procedure W(p: PP); overload; begin writeln('addr'); end;
var p, z: TP; q: PP; r: TR;
begin p := @A; q := @p; q^(5); r.F := @A; q := @r.F; q^(6);  V(p, @p); W(@p); W(@A); end.
