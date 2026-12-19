// PNode = ^TNode before TNode, a record that holds PNode fields
type
  PNode = ^TNode;
  TNode = record
    l, r: PNode;
    v: Int32;
  end;

function NewNode(l, r: PNode; v: Int32): PNode;
begin
  Result := GetMem(SizeOf(TNode));
  Result^.l := l;
  Result^.r := r;
  Result^.v := v;
end;

function Sum(n: PNode): Int32;
begin
  if n = nil then Exit(0);
  Result := n^.v + Sum(n^.l) + Sum(n^.r);
end;

procedure Free(n: PNode);
begin
  if n = nil then Exit;
  Free(n^.l);
  Free(n^.r);
  FreeMem(n);
end;

var t: PNode;
begin
  t := NewNode(NewNode(nil, nil, 2), NewNode(NewNode(nil, nil, 4), nil, 3), 1);
  WriteLn(Sum(t));
  WriteLn(t^.r^.l^.v);
  Free(t);
end.
