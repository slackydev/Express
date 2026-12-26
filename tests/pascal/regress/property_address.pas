// @ of a property that reads a field
{$mode objfpc}
type TP = record X, Y: Integer; end; TA = class private F: Integer; R: TP; Q: Pointer; public property V: Integer read F; property Y: Integer read R.Y write R.Y; property P: Pointer read Q; procedure T; end;
procedure TA.T; var P2: ^Integer; begin P2 := @V; writeln(P2^); P2^ := 6; writeln(V); writeln(@V = @F); end;
var a: TA; q: ^Integer;
begin a := TA.Create; a.F := 5; a.T; a.Y := 8; q := @a.Y; writeln(q^); q^ := 9; writeln(a.R.Y); q := @a.V; writeln(q^); with a do q := @Y; writeln(q^); writeln(@a.P = @a.Q); end.
