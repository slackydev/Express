// Classes: lists, string lists, streams, collections, components
program c1;
{$mode objfpc}{$H+}
uses SysUtils, Classes, Types;
type
  TFoo = class
    N: Integer;
    constructor Create(a: Integer);
    destructor Destroy; override;
  end;
  TMyList = class(TList)
  protected
    procedure Notify(Ptr: Pointer; Action: TListNotification); override;
  end;
constructor TFoo.Create(a: Integer); begin N := a; end;
destructor TFoo.Destroy; begin Write('[free ', N, ']'); inherited; end;
procedure TMyList.Notify(Ptr: Pointer; Action: TListNotification);
begin
  Write('<', Ord(Action), '>');
  inherited;
end;
function CmpInt(a, b: Pointer): Integer;
begin Result := PtrInt(a) - PtrInt(b); end;
function CmpFoo(a, b: Pointer): Integer;
begin Result := TFoo(a).N - TFoo(b).N; end;
procedure Show(L: TFPList); overload;
var i: Integer;
begin
  Write(L.Count, ':');
  for i := 0 to L.Count-1 do Write(' ', PtrInt(L[i]));
  WriteLn;
end;
procedure Show(L: TList); overload;
var i: Integer;
begin
  Write(L.Count, ':');
  for i := 0 to L.Count-1 do Write(' ', PtrInt(L[i]));
  WriteLn;
end;
var
  L, L2: TList; F: TFPList; i: Integer; p: Pointer; M: TMyList; B, B2: TBits; T: TThreadList;
begin
  L := TList.Create;
  for i := 1 to 8 do L.Add(Pointer(PtrInt((i*5) mod 9)));
  Show(L);
  L.Sort(@CmpInt); Show(L);
  L.Insert(2, Pointer(PtrInt(77))); L.Delete(0); L.Move(0, 3); L.Exchange(1, 5); Show(L);
  WriteLn(L.IndexOf(Pointer(PtrInt(77))), ' ', L.IndexOf(nil), ' ', L.Remove(Pointer(PtrInt(77))));
  WriteLn(PtrInt(L.First), ' ', PtrInt(L.Last), ' ', PtrInt(L.Extract(Pointer(PtrInt(4)))));
  L[1] := nil; L.Pack; Show(L);
  L2 := TList.Create; L2.Assign(L); L2.Add(Pointer(PtrInt(100))); Show(L2);
  L.Add(Pointer(PtrInt(50)));
  L.Assign(L2, laAnd); Show(L);
  L.Add(Pointer(PtrInt(51))); L.Assign(L2, laOr); Show(L);
  L.Assign(L2, laXor); Show(L);
  try L[10] := nil; except on E: Exception do WriteLn(E.ClassName, ': ', E.Message); end;
  try L.Delete(-1); except on E: EListError do WriteLn(E.Message); end;
  for p in L2 do Write(PtrInt(p), ','); WriteLn;
  L2.Count := 2; Show(L2); L2.Count := 4; Show(L2);
  L.Free; L2.Free;
  L := TList.Create;
  for i := 1 to 4 do L.Add(TFoo.Create(10 - i));
  L.Sort(@CmpFoo);
  for i := 0 to L.Count-1 do Write(TFoo(L[i]).N, ' ');
  TFoo(L[0]).N := 60;
  WriteLn(TFoo(L.First).N);
  for i := 0 to L.Count-1 do TFoo(L[i]).Free;
  WriteLn;
  L.Free;
  M := TMyList.Create;
  M.Add(Pointer(1)); M.Add(Pointer(2)); M[0] := Pointer(3); M.Delete(0); M.Extract(Pointer(2)); M.Add(Pointer(9)); M.Clear; WriteLn;
  M.Free;
  F := TFPList.Create; F.Add(Pointer(4)); F.Add(Pointer(5)); F.Capacity := 20; WriteLn(F.Capacity, ' ', F.Expand = F); Show(F);
  WriteLn(PtrInt(F.List^[1]));
  F.Free;
  T := TThreadList.Create; T.Add(Pointer(4)); T.Add(Pointer(4));
  with T.LockList do try WriteLn(Count); finally T.UnlockList; end;
  T.Free;
  B := TBits.Create(10); B[3] := True; B.SetOn(7); 
  WriteLn(B.Size >= 10, ' ', B[3], B[4], B[7], ' ', B.OpenBit, ' ', B.FindFirstBit(True), ' ', B.FindNextBit, ' ', B.FindNextBit);
  B2 := TBits.Create(10); B2.CopyBits(B); WriteLn(B2.Equals(B)); B2.Clear(3); B.XorBits(B2); WriteLn(B[3], B[7]);
  B.Free; B2.Free;
end.
