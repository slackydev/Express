// Contnrs: object lists, stacks, queues, hash lists
program k1;
{$mode objfpc}{$H+}
uses SysUtils, Classes, Contnrs;
type TA = class N: Integer; constructor Create(a: Integer); destructor Destroy; override; end; TB = class(TA) end;
 TH = class procedure It(Item: string; const Key: string; var Continue: Boolean); end;
constructor TA.Create(a: Integer); begin N := a; end;
destructor TA.Destroy; begin Write('[~', N, ']'); inherited; end;
procedure TH.It(Item: string; const Key: string; var Continue: Boolean); begin Write(Key, '=', Item, ' '); end;
function Cmp(a, b: Pointer): Integer; begin Result := TA(a).N - TA(b).N; end;
var L: TObjectList; F: TFPObjectList; i: Integer; S: TStack; Q: TQueue; OQ: TObjectQueue; H: TFPHashList; HO: TFPHashObjectList; ST: TFPStringHashTable; O: TObject; HD: TH; C: TClassList; BL: TBucketList; p: Pointer;
begin
  L := TObjectList.Create; for i := 1 to 4 do L.Add(TA.Create(5 - i)); L.Add(TB.Create(9));
  L.Sort(@Cmp); for i := 0 to L.Count-1 do Write(TA(L[i]).N, ' '); WriteLn;
  WriteLn(L.FindInstanceOf(TB, True, 0), L.FindInstanceOf(TA, False, 1), TA(L.First).N, TA(L.Last).N, L.OwnsObjects, L.IndexOf(L.Items[2]));
  L.Delete(0); WriteLn; L.Remove(L[0]); WriteLn; L.Free; WriteLn;
  F := TFPObjectList.Create(True); F.Add(TA.Create(1)); F.Add(TA.Create(2)); O := F.Extract(F[0]); WriteLn(TA(O).N, F.Count); O.Free; O := nil; WriteLn;  WriteLn; F.Free; WriteLn;
  S := TStack.Create; S.Push(Pointer(1)); S.Push(Pointer(2)); WriteLn(PtrInt(S.Pop), PtrInt(S.Peek), S.Count, S.AtLeast(2)); S.Free;
  Q := TQueue.Create; Q.Push(Pointer(1)); Q.Push(Pointer(2)); WriteLn(PtrInt(Q.Pop), PtrInt(Q.Peek), Q.Count); Q.Free;
  OQ := TObjectQueue.Create; OQ.Push(TA.Create(5)); OQ.Push(TA.Create(6)); O := OQ.Pop; Write(TA(O).N); O.Free; O := nil; O := OQ.Pop; Write(TA(O).N); O.Free; O := nil; WriteLn(OQ.Pop = nil); OQ.Free;
  H := TFPHashList.Create; for i := 1 to 100 do H.Add('n' + IntToStr(i), Pointer(PtrInt(i))); WriteLn(PtrInt(H.Find('n57')), H.Find('zz') = nil, H.FindIndexOf('n3'), ' ', H.NameOfIndex(9), ' ', H.HashOfIndex(0)); H.Delete(0); WriteLn(PtrInt(H.Find('n57')), H.FindIndexOf('n57'), H.Count, H.Rename('n57', 'x'), PtrInt(H.Find('x'))); H.Free;
  HO := TFPHashObjectList.Create; HO.Add('a', TA.Create(1)); HO.Add('b', TA.Create(2)); WriteLn(TA(HO.Find('b')).N, HO.Find('c') = nil, HO.Count); HO.Free; WriteLn;
  ST := TFPStringHashTable.Create; ST.Add('k', 'v'); ST['q'] := 'w'; WriteLn(ST['k'], ST['q'], ST['none'], ST.Count); try ST.Add('k', 'x'); except on E: Exception do WriteLn(E.ClassName, ' ', E.Message); end; HD := TH.Create; ST.Iterate(@HD.It); WriteLn; ST.Delete('k'); WriteLn(ST.Count, ST.IsEmpty); ST.Free;
  C := TClassList.Create; C.Add(TA); C.Add(TB); WriteLn(C[1].ClassName, C.IndexOf(TB), C.Count); C.Free;
  BL := TBucketList.Create; BL.Add(Pointer(5), Pointer(6)); WriteLn(BL.Exists(Pointer(5)), BL.Find(Pointer(5), p), PtrInt(p), PtrInt(BL[Pointer(5)])); BL.Free;
  WriteLn(RSHash('hello', 1000));
end.
