type TC = record Max: array[0..1] of Int32; end;
type TM = array of array of Single;
function TM.Mx(a, b: Int32): Int32; begin Result := Max(a, b); end;
function F(Mean: array of Int32; Max: Int32): Int32; var Sum: array[0..1] of Int32; Len: array of Int32; begin Sum[1] := Mean[0]; Len := [4]; Mean[0] += 1; Result := Sum[1] + Max + Len[0]+Mean[0]; end;
var c: TC; r: record mean, sort: array of Double; end; median: array of Double; mode: array of array of Int32; max: array of Int32; m: TM;
begin r.mean := [1.5]; r.mean[0] += 1; r.sort := [1]; r.sort[0] := 2; WriteLn(r.mean[0], F([3], 2), r.sort[0]); median := [1]; median[0] *= 3; SetLength(mode, 2, 2); mode[1, 1] := 4; mode[0][1] := 7; WriteLn(median[0], mode[1][1], mode[0,1]); max := [1]; max[0] := 9; c.max[1] := 5; WriteLn(max[0], c.Max[1]); WriteLn(m.Mx(1,2)); end.
