// nil as the default of a dynamic array parameter
{$mode objfpc}
type TArr = array of TObject; TF = function(N: Integer; P: TArr = nil; Q: TObject = nil): TObject of object;
  TA = class public OnF: TF; function Q: TObject; end;
  TB = class function H(N: Integer; P: TArr; Q: TObject): TObject; end; TD = array of TObject;
function TA.Q: TObject; begin Result := Self; end;
function TB.H(N: Integer; P: TArr; Q: TObject): TObject; begin writeln(N, Length(P)); Result := Self; end;
var a: TA; b: TB; o: TObject;
function Get(const s: string): TObject; begin Result := a; end;
begin a := TA.Create; b := TB.Create; a.OnF := @b.H; 
 with a do begin o := OnF(3); writeln(o = b); end;
 with a as TA do begin o := OnF(4); writeln(o = b); end;
 with Get('x') as TA do begin o := OnF(5); writeln(o = b); end;
 with Get('x') as TA do o := OnF(6); with TA(Get('y')) do o := OnF(7);
end.
