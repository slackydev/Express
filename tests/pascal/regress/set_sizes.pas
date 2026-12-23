// A set takes 4 bytes when no element is above 31, as in FPC and Lape, else 32.
// The two sizes of one element type convert and mix in the operators.
type EA = enum(LEFT, CENTER, RIGHT); TA = set of EA; TR = record S: TA; N: Integer; end;
 TI = set of enum(ONE, TWO, THREE = 40); TJ = set of enum(P, Q);
 TS = set of 0..9; TB = set of Byte;
var a: TA; r: TR; i: TI; j: TJ; s: TS; b: TB; x: Integer;
function Cnt(q: TB): Integer; begin Result := Length(q); end;
begin
 r.N := 7; r.S := [EA.LEFT, EA.RIGHT]; r.S += EA.CENTER; r.S -= EA.LEFT; WriteLn(r.S, ' ', r.N, ' ', SizeOf(a), ' ', SizeOf(r), ' ', SizeOf(i), ' ', SizeOf(j));
 a := r.S; Exclude(a, EA.RIGHT); Include(a, EA.LEFT); WriteLn(a, a = r.S, a <> r.S, a * r.S, a - r.S, a <= r.S, Length(a));
 i := [TI.ONE, TI.THREE]; WriteLn(i, TI.THREE in i); j := [TJ.Q]; WriteLn(j, TJ.P in j);
 s := [1..3, 9]; b := s; b := b + [31, 32, 200]; WriteLn(b, ' ', s + b, ' ', b * s, ' ', s <= b, ' ', b <= s, ' ', b = s, ' ', b <> s, ' ', Cnt(s), ' ', b - s, s - b);
 s := b; WriteLn(s, ' ', 31 in b, ' ', 31 in s, ' ', 32 in s); x := 77; WriteLn(x in s, x in b); for x in s do Write(x, ' '); WriteLn;
end.
