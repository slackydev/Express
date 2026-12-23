{ What {$mode lape} writes: strings have no quotes in a list, a record has the
  names of its fields, and a ToString of the script says it for its type. }
{$mode lape}
type TR = record a: Int32; s: String; end; TE = (ea, eb); TI = record q: TR; end; TC = class n: Int32; function ToString: String; end;
function ToString(const r: TR): String; override; begin Result := '<' + r.s + '>'; end;
function TC.ToString: String; begin Result := 'TC!'; end;
type TPos = record X, Y: Int32; end; TSize = record W, H: Int32; end;
var ps: TPos; sz: TSize; F: array[1..3] of String; r: TR; rr: array of TR; e: set of TE; i: TI; c: TC; d: Double; ch: Char; u: String;
begin F[1] := 'a'; F[3] := 'c'; WriteLn(F); r.s := 'x'; rr := [r, r]; WriteLn(r, rr, ToString(rr)); e := [ea]; WriteLn(e, ' ', eb, ' ', ToString(eb)); WriteLn(i); 
c := new TC(); WriteLn(c, ToString(c)); d := 1.25; WriteLn(d:8:3, '|', d, '|', 5:4); ch := 'z'; WriteLn(ch, ToStr(ch), ToString('lit'), ToString([1,2,3])); WriteLn([1,2]); u := ToString(1 = 1); WriteLn(u);  
WriteLn(ps, sz, ToString(ps), ToString(sz)); // the same type, but for the names
end.
