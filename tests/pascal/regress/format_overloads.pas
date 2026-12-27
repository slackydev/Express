// array of const beside other overloads
{$mode objfpc}{$H+}
uses SysUtils;
type TCB = procedure(const Msg: string; Args: array of const; N: Integer) of object;
  TC2 = function(const Msg: string; const Args: array of const): string;
  TO1 = class procedure P(const Msg: string; Args: array of const; N: Integer); procedure Q(C: TCB; const s: string); end;
procedure TO1.P(const Msg: string; Args: array of const; N: Integer); begin writeln(Format(Msg, Args), N); end;
procedure TO1.Q(C: TCB; const s: string); begin C('%s-%s', [s, 'x'], 1); C('%s-%d', [s, 5], 2); C('none', [], 3); end;
function F(const Msg: string; const Args: array of const): string; begin Result := Format(Msg, Args); end;
type TH = class E: TCB; R: record G: TC2; end; procedure Go; end; procedure TH.Go; begin E('%s %d', ['a', 1], 4); writeln(R.G('%d', [2])); Self.E('%d%d', [1,2], 5); end;
var h: TH; o: TO1; g: TC2;
begin o := TO1.Create; o.Q(@o.P, 'hi'); g := @F; writeln(g('%d %s', [1, 'q'])); h := TH.Create; h.E := @o.P; h.R.G := @F; h.Go; h.E('%s', ['z'], 6); h.R.G('%s', ['z']); o.Free; end.
