// A property of a record that gives an array: indexed, and a method without
// parentheses as an argument
type TI = record Index: Int32; end; TIs = array of TI; 
TR = record private F: TIs; public property Items: TIs read F; end;
TM = record X: Int32; function A: TIs; end;
TC = class F: TIs; property Items: TIs read F; end;
function TM.A: TIs; begin SetLength(Result, 3); end;
var m: TM; r: TR; c: TC; q: array of Int32;
begin SetLength(r.F, 2); r.F[1].Index := 5; WriteLn(r.Items[1].Index); SetLength(q, 2); q[0] := r.Items[1].Index div 2; WriteLn(q[0]);
c := TC.Create; c.F := r.F; q[1] := c.Items[1].Index div 5; WriteLn(q[1]);
WriteLn(Length(m.A), High(m.A)); end.
