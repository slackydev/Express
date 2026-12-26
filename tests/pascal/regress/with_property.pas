// + and - of properties inside with
{$mode objfpc}{$H+}
type TP = ^TS; TS = record Tok, Pos: Integer; end;
  TT = class private FTok, FPos: Integer; public function G: Pointer; procedure S(p: Pointer); property Tok: Integer read FTok; property Pos: Integer read FPos write FPos; end;
function TT.G: Pointer; begin New(TP(Result)); with TP(Result)^ do begin Tok := FTok; Pos := FPos; end; end;
procedure TT.S(p: Pointer); begin with TP(p)^ do begin FTok := Tok + 1; FPos := Pos + 1; end; end;
var t: TT;
begin
  t := TT.Create; t.FTok := 6; t.FPos := 8; t.S(t.G); writeln(t.Tok, t.Pos); 
end.
