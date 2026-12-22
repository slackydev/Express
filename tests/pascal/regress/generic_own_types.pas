// The types declared in a generic's body belong to each specialization: an array
// of its own record, a record that points to itself, an enum of all of them
program generic_own_types;
type
  generic TL<V> = record
  public type
    PNode = ^TNode;
    TNode = record next: PNode; q: V; n: Integer; end;
    TCells = array of TNode;
    TMode = (mEmpty, mFilled);
  var
    Cells: TCells; Head: PNode; Mode: TMode;
    procedure Add(const x: V);
    function Get(i: Integer): TNode;
    function Sum(): V;
  end;
  generic TC<V> = class
  public type
    PNode = ^TNode;
    TNode = record next: PNode; q: V; n: Integer; end;
    TCells = array of TNode;
  var
    Cells: TCells; Head: PNode;
    procedure Add(const x: V);
    function Get(i: Integer): TNode;
    function Sum(): V;
  end;
procedure TL.Add(const x: V);
var c: TNode; p: PNode;
begin
  c.q := x; c.n := 7; c.next := nil;
  Mode := mFilled;
  SetLength(Cells, Length(Cells) + 1);
  Cells[High(Cells)] := c;
  p := GetMem(SizeOf(TNode)); FillChar(p^, SizeOf(TNode), 0); p^.q := x; p^.next := Head; Head := p;
end;
function TL.Get(i: Integer): TNode;
begin Result := Cells[i]; end;
function TL.Sum(): V;
var p: PNode;
begin
  Result := Get(0).q; p := Head;
  while p <> nil do begin Result := Result + p^.q; p := p^.next; end;
end;
procedure TC.Add(const x: V);
var c: TNode; p: PNode;
begin
  c.q := x; c.n := 7; c.next := nil;
  SetLength(Cells, Length(Cells) + 1);
  Cells[High(Cells)] := c;
  p := GetMem(SizeOf(TNode)); FillChar(p^, SizeOf(TNode), 0); p^.q := x; p^.next := Head; Head := p;
end;
function TC.Get(i: Integer): TNode;
begin Result := Cells[i]; end;
function TC.Sum(): V;
var p: PNode;
begin
  Result := Get(0).q; p := Head;
  while p <> nil do begin Result := Result + p^.q; p := p^.next; end;
end;
type
  TD = specialize TL<Double>; TI = specialize TL<Integer>;
  TCD = specialize TC<Double>; TCI = specialize TC<Integer>;
var a: TD; b: TI; c: TCD; d: TCI;
begin
  a.Add(1.5); a.Add(2.25); b.Add(3); b.Add(4);
  WriteLn(a.Cells[1].q:0:2, ' ', a.Sum():0:2, ' ', b.Sum(), ' ', b.Get(1).n, ' ', Ord(b.Mode));
  WriteLn(SizeOf(a.Cells[0]) > SizeOf(b.Cells[0]));
  c := TCD.Create(); d := TCI.Create();
  c.Add(1.5); c.Add(2.25); d.Add(3); d.Add(4);
  WriteLn(c.Cells[1].q:0:2, ' ', c.Sum():0:2, ' ', d.Sum(), ' ', d.Get(1).n);
end.
