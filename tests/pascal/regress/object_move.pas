// Move in an array of objects, to close or make a gap, keeps the references right
program object_move; {$mode objfpc}{$H+}
type
  TD=class N: Integer; constructor Create(i: Integer); destructor Destroy; override; end;
  TA=array of TD;
  TL=class F: TA; n: Integer; procedure Add(D: TD); procedure Del(i: Integer); procedure Ins(i: Integer; D: TD); procedure MoveTo(a,b: Integer); procedure Show; end;
constructor TD.Create(i: Integer); begin N:=i; end;
destructor TD.Destroy; begin Write('!',N,' '); inherited; end;
procedure TL.Add(D: TD); begin if n>=Length(F) then SetLength(F,4+Length(F)*2); F[n]:=D; Inc(n); end;
procedure TL.Del(i: Integer); begin F[i].Free; if i<n-1 then Move(F[i+1],F[i],(n-(i+1))*SizeOf(TD)); Dec(n); end;
procedure TL.Ins(i: Integer; D: TD); begin if n>=Length(F) then SetLength(F,4+Length(F)*2); if i<n then Move(F[i],F[i+1],(n-i)*SizeOf(TD)); F[i]:=D; Inc(n); end;
procedure TL.MoveTo(a,b: Integer); var t: TD; begin t:=F[a]; if a<b then Move(F[a+1],F[a],(b-a)*SizeOf(TD)) else Move(F[b],F[b+1],(a-b)*SizeOf(TD)); Move(t,F[b],SizeOf(TD)); end;
procedure TL.Show; var i: Integer; begin for i:=0 to n-1 do Write(F[i].N,' '); WriteLn; end;
var l: TL; i,j: Integer; B: TA;
begin
  l:=TL.Create; for i:=1 to 12 do l.Add(TD.Create(i)); l.Show;
  for j:=1 to 3 do begin l.Del(2); l.Del(0); l.Show; end;
  l.Ins(1,TD.Create(20)); l.Ins(0,TD.Create(21)); l.Show; for i:=30 to 36 do l.Add(TD.Create(i)); l.Show;
  l.MoveTo(0,5); l.MoveTo(7,2); l.MoveTo(3,3); l.Show;
  SetLength(B,l.n); Move(l.F[0],B[0],l.n*SizeOf(TD)); FillChar(l.F[0],l.n*SizeOf(TD),0); WriteLn(l.F[0]=nil);
  for i:=0 to High(B) do B[i].Free; WriteLn; l.Free; WriteLn('done');
end.
