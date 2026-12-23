// A list in a cast to an array type is built as that type, [] too
type TIA = array of Int32; TP = record X,Y: Int32; end; TPA = array of TP; T2 = array of TPA; TS = set of 0..31;
function F(a: TPA): Int32; begin Result := Length(a); end;
function G: TPA; begin Result := TPA([]); end;
var a: TIA; b: T2; i: Int32; s: TS; p: TPA;
begin
  a := [1,2]; a := TIA([]); WriteLn(Length(a)); a := TIA([4,5]); WriteLn(a);
  for i := 1 to 3 do begin SetLength(b, i); b[i-1] := TPA([]); WriteLn(Length(b), F(TPA([]))); end;
  p := TPA([[1,2],[3,4]]); WriteLn(Length(p)); p := G(); WriteLn(Length(p), Length(TPA([]))); s := TS([]); WriteLn(s); b := T2([]); WriteLn(b);
  WriteLn(TPA([]) = p);
  // an empty list next to an array, and a record that is looked for
  WriteLn(a = [], [] = p, p <> [], TPA([]).Equals([]));
  p := TPA([[1,2],[3,4]]);
  WriteLn(p = [], p.IndexOf([3,4]), p.IndexOf([3,5]), p.Contains([1,2]));
end.
