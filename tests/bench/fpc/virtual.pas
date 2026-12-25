program virt; {$mode objfpc}{$H+}
uses SysUtils, btimer;
type
  TShape = class k: Int64; constructor Create(ak: Int64); function Area(x: Int64): Int64; virtual; end;
  TSquare = class(TShape) function Area(x: Int64): Int64; override; end;
  TTri = class(TShape) function Area(x: Int64): Int64; override; end;
constructor TShape.Create(ak: Int64); begin k := ak; end;
function TShape.Area(x: Int64): Int64; begin Result := 0; end;
function TSquare.Area(x: Int64): Int64; begin Result := x*k; end;
function TTri.Area(x: Int64): Int64; begin Result := (x*k) shr 1; end;
procedure main;
var shapes: array of TShape; acc,i: Int64; t: Double;
begin
  SetLength(shapes,2); shapes[0] := TSquare.Create(3); shapes[1] := TTri.Create(5);
  acc := 0; t := MarkTime;
  for i := 0 to 10000000-1 do acc += shapes[i and 1].Area(i and 1023);
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', acc);
end;
begin main; end.
