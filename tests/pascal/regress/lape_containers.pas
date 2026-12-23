{ TMap, TStringMap, THeap and TArrayBuffer, which {$mode lape} has without an
  import (system/containers.pas) }
{$mode lape}
type TStringArray = array of String; TIA = array of Int32;
type TSI = TMap<String, Int32>; TP = record X, Y: Int32; end; TPM = TMap<TP, TStringArray>;
procedure Fill(var M: TSI); begin M.Value['q'] := 9; end;
function Mk: TSI; begin Result.Value['z'] := 5; end;
procedure Maps;
var A, B: TSI; P: TPM; k: TP; s: String;
begin
  A.Value['a'] := 1; A.Value['b'] := 2; A.Value['c'] := 3;
  B := A; B.Value['a'] := 100;
  WriteLn(A.Value['a'], ' ', B.Value['a']);
  A.Delete('b'); WriteLn(A.Count, ' ', B.Count, ' ', A.Keys, A.Values);
  Fill(A); WriteLn(A.ToString); WriteLn(ToString(A));
  A.Value['a'] += 5; WriteLn(A.Value['a']);
  for s in A.Keys do WriteLn(s);
  A.KeyFromIndex[0] := 'zz'; A.ValueFromIndex[0] := 7; WriteLn(A.KeyFromIndex[0], A.ValueFromIndex[0]);
  try A.DeleteIndex(20) except on E: Exception do WriteLn(E.Message); end;
  A.Clear; WriteLn(A.Count, A.Exists('zz'));
  k.X := 1; P.Value[k] := ['a','b']; WriteLn(P.Value[k]); k.Y := 2; WriteLn(Length(P.Value[k]));
  A := Mk(); WriteLn(A.Value['z']);
end;

var
  S: TStringMap(TIA); // Lape's other spelling
  H: THeap<Single>;
  Buf: TArrayBuffer<TP>;
  n, i: Int32;

function NextKey: String;
begin
  n += 1;
  Result := 'k';
end;

begin
  for i := 1 to 3 do S.Value[NextKey()] += i;
  WriteLn(S.Value['K'], n);
  S.Value['k'] += [8, 9];
  S.Value['b'] := [1];
  WriteLn(S);
  S.Delete('k');
  WriteLn(S.Count, S.Exists('k'), S.Exists('b'));
  S.KeyFromIndex[0] := 'c';
  WriteLn(S.Keys);

  for i := 0 to 9 do H.Push((i * 7) mod 10, i);
  WriteLn(H.Items[0].Index, ' ', H.Peek.Value);
  H.Pop;
  while H.Count > 0 do Write(H.Pop.Value, ' ');
  WriteLn;
  try H.Peek; except on E: Exception do WriteLn(E.Message); end;

  Buf.Add([1, 2]);
  Buf.Add([[3, 4], [5, 6]]);
  WriteLn(Buf.First, Buf.Last, Buf.Count);
  WriteLn(Buf);
  WriteLn(Buf.Pop, Length(Buf.ToArray));
end.
