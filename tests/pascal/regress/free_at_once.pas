// x.Free runs Destroy at once, also where others refer to the object, which it
// can still find in the list that has it. FreeAndNil and a TObject do the same.
program free_at_once; {$mode objfpc}{$H+}
uses SysUtils, Classes, Contnrs;
type
  TOwner=class;
  TItem=class(TObject) N: Integer; O: TOwner; constructor Create(A: TOwner; i: Integer); destructor Destroy; override; end;
  TOwner=class F: array of TItem; C: Integer; procedure Rem(I: TItem); destructor Destroy; override; end;
constructor TItem.Create(A: TOwner; i: Integer); begin N:=i; O:=A; if Length(O.F)<=O.C then SetLength(O.F,O.C+4); O.F[O.C]:=Self; Inc(O.C); end;
destructor TItem.Destroy; begin Write('I',N,' '); if O<>nil then O.Rem(Self); inherited; end;
procedure TOwner.Rem(I: TItem); var k: Integer; begin for k:=0 to C-1 do if F[k]=I then begin Write('@',k,' '); if k<C-1 then Move(F[k+1],F[k],(C-k-1)*SizeOf(Pointer)); Dec(C); SetLength(F,C); Exit; end; Write('?? '); end;
destructor TOwner.Destroy; begin while C>0 do F[C-1].Free; WriteLn('owner'); inherited; end;
var o: TOwner; a,b: TItem; t: TObject; L: TList; i: Integer;
begin
  o:=TOwner.Create; for i:=1 to 9 do TItem.Create(o,i);
  a:=o.F[2]; a.Free; WriteLn(o.C); b:=o.F[0]; FreeAndNil(b); WriteLn(o.C,' ',b=nil); t:=o.F[1]; t.Free; WriteLn(o.C);
  o.F[0].Free; WriteLn(o.C,' ',o.F[0].N); TObject(o.F[1]).Free; WriteLn(o.C);
  L:=TList.Create; L.Add(o.F[0]); L.Add(o.F[1]); TItem(L[0]).Free; TItem(L[1]).Free; WriteLn(o.C); L.Free;
  o.Free;
end.
