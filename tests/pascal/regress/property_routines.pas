// properties and fields that hold a routine, called through with
{$mode objfpc}
type TO1 = class end;
  TF = function(Sender: TO1; N: Integer = 0): TO1 of object; TG = function(Sender: TO1; N: Integer): Integer;
  TA = class private FOn: TF; FG: TG; function H(S: TO1; N: Integer): TO1; protected public property OnF: TF read FOn write FOn; property G: TG read FG write FG; end;
function TA.H(S: TO1; N: Integer): TO1; begin writeln('H', N); Result := S; end;
function J(S: TO1; N: Integer): Integer; begin Result := N + 1; end;
var a: TA; o, q: TO1;
begin a := TA.Create; o := TO1.Create; a.OnF := @a.H; a.G := @J; with a do begin q := OnF(o, 4); writeln(q = o); writeln(G(o, 5)); if Assigned(OnF) then writeln('as'); end; q := a.OnF(o, 6); writeln(a.G(o, 7)); end.
