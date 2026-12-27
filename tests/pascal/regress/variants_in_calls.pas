// Variant and UnicodeString arguments
{$mode objfpc}
type TA = class procedure P(V: Variant; S: string = ''); virtual; end;
procedure TA.P(V: Variant; S: string); begin writeln(V, S); end;
procedure Q(V: Variant); begin writeln(V); end;
var u: UnicodeString; v: Variant; w: WideString; p: PChar; d: TDateTime; s: ShortString; c: Char; b: Boolean; x: Single; cc: Currency; e: Extended;
begin u := 'hey'; v := u; writeln(v); Q(u); TA.Create.P(u, 'z'); w := 'wi'; Q(w); c := 'c'; Q(c); b := True; Q(b); x := 1.5; Q(x); u := v; writeln(u); s := v; writeln(s); e := 2.25; Q(e); u := v + u; writeln(u); if v = u then writeln('no'); end.
