// fgl: the generic lists and maps
program k3;
{$mode objfpc}{$H+}
uses SysUtils, fgl;
type
  TInts = specialize TFPGList<Integer>;
  TStrs = specialize TFPGList<string>;
  TA = class N: Integer; constructor Create(a: Integer); destructor Destroy; override; end;
  TAs = specialize TFPGObjectList<TA>;
  TMap = specialize TFPGMap<string, Integer>;
  TIM = specialize TFPGMap<Integer, string>;
constructor TA.Create(a: Integer); begin N := a; end;
destructor TA.Destroy; begin Write('~', N); inherited; end;
function Cmp(const a, b: Integer): Integer; begin Result := b - a; end;
function CmpA(const a, b: TA): Integer; begin Result := a.N - b.N; end;
var L: TInts; S: TStrs; A: TAs; M: TMap; IM: TIM; i, k: Integer; t: string;
begin
  L := TInts.Create; for i := 1 to 6 do L.Add((i * 5) mod 7); for i in L do Write(i, ' '); WriteLn; L.Sort(@Cmp); for i := 0 to L.Count-1 do Write(L[i], ' '); WriteLn;
  L.Insert(1, 99); L.Delete(0); L[2] := 50; WriteLn(L.First, ' ', L.Last, ' ', L.IndexOf(50), ' ', L.Remove(50), ' ', L.Count); L.Exchange(0, 1); L.Move(0, 2); for i in L do Write(i, ' '); WriteLn;
  try WriteLn(L[77]); except on E: Exception do WriteLn(E.ClassName, ' ', E.Message); end; L.Free;
  S := TStrs.Create; S.Add('b'); S.Add('a'); WriteLn(S.IndexOf('a'), S[0], S.Count); for t in S do Write(t); WriteLn; S.Free;
  A := TAs.Create; for i := 3 downto 1 do A.Add(TA.Create(i)); A.Sort(@CmpA); WriteLn(A[0].N, A.Last.N); A[1].N := 7; WriteLn(A[1].N); A.Delete(0); WriteLn; A.Free; WriteLn;
  M := TMap.Create; M['one'] := 1; M['two'] := 2; M.Add('three', 3); M['two'] := 22; WriteLn(M.Count, M['two'], M.IndexOf('three'), M.IndexOf('x')); for i := 0 to M.Count-1 do Write(M.Keys[i], '=', M.Data[i], ' '); WriteLn;
  M.Sorted := True; M['aaa'] := 0; for i := 0 to M.Count-1 do Write(M.Keys[i], '=', M.Data[i], ' '); WriteLn; WriteLn(M.Find('two', k), k, M.TryGetData('zz', i), M.TryGetData('one', i), i, M.Remove('one'), M.Count);
  try WriteLn(M['nokey']); except on E: Exception do WriteLn(E.ClassName); end; M.Free;
  IM := TIM.Create; IM.Sorted := True; IM.Add(5, 'five'); IM.Add(2, 'two'); IM.AddOrSetData(5, 'FIVE'); WriteLn(IM.Keys[0], IM.Data[1], IM[2], IM.KeyData[5]); IM.Free;
end.
