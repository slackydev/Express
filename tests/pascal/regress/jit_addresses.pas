program jit_addresses;
{$jit max}
// The native JIT folds the constant offsets of `P^.Items[1].Pos.X` into one
// address, and does not write temporaries back that nothing reads again.
// Neither may be seen: not when the pointer moves in between, not through a
// call or another pointer, nor by a handler.
type
  TPos = record X, Y: Int32; end;
  TItem = record Tag: Byte; Pos: TPos; D: Double; F: Single; Q: Int64; end;
  PNode = ^TNode;
  TNode = record
    Head: Int64;
    Items: array[0..3] of TItem;
    Next: PNode;
  end;

var
  A, B: TNode;
  Nodes: array of TNode;

procedure Fill(P: PNode; Base: Int32);
var k: Int32;
begin
  P^.Head := Base;
  for k := 0 to 3 do
  begin
    P^.Items[k].Tag   := Base + k;
    P^.Items[k].Pos.X := -Base * 10 - k;
    P^.Items[k].Pos.Y := Base * 100 + k;
    P^.Items[k].D     := Base + k * 0.25;
    P^.Items[k].F     := Base - k * 0.5;
    P^.Items[k].Q     := Int64(Base) * 10000000000 + k;
  end;
  P^.Next := nil;
end;

// the pointer changes between the parts of an expression
function Walk(P: PNode): Int64;
begin
  Result := 0;
  while P <> nil do
  begin
    Result := Result * 3 + P^.Items[2].Pos.X;
    P := P^.Next;
    if P <> nil then
      Result := Result + P^.Items[1].Pos.Y * 7 + P^.Items[3].Tag;
  end;
end;

function Floats(P: PNode): Double;
begin
  Result := P^.Items[1].D + P^.Items[2].F * 2;
  P^.Items[1].D := Result;
  P^.Items[2].F := Result / 4;
  P^.Items[3].D := P^.Items[2].F;
  Result := P^.Items[1].D - P^.Items[3].D;
end;

procedure MoveOn(var P: PNode);
begin
  P := P^.Next;
end;

// ... in a call that has it by reference
function ThroughCall(P: PNode): Int64;
begin
  Result := P^.Items[1].Pos.X;
  MoveOn(P);
  Result := Result * 1000 + P^.Items[1].Pos.X;
end;

// ... and through a pointer to it
function ThroughPointer(P: PNode): Int64;
var PP: ^PNode;
begin
  PP := @P;
  Result := P^.Items[1].Pos.Y;
  PP^ := P^.Next;
  Result := Result * 1000 + P^.Items[1].Pos.Y;
end;

function SumPos(V: TPos): Int32;
begin
  Result := V.X * 1000 + V.Y;
end;

// the fields of a record are read by the call that takes all of it
function Whole(n: Int32): Int32;
var V: TPos; t: Int32;
begin
  V.X := n + 1;
  V.Y := n + 2;
  t := V.X + V.Y;
  Result := SumPos(V) + t;
end;

// what the handler sees was written before the error
function Handled(P: PNode; n: Int32): Int64;
var s: Int64;
begin
  s := 0;
  try
    s := n * 2 + 1;
    s := s + P^.Items[1].Pos.X;
    Result := P^.Next^.Items[2].Pos.Y;
  except
    Result := s;
  end;
end;

function Steps(P: PNode; n: Int32): Int64;
var i: Int32;
begin
  Result := 0;
  for i := 1 to n do
  begin
    case i mod 3 of
      0: Result := Result + P^.Items[0].Q;
      1: Inc(P);
      2: begin Dec(P); P^.Items[0].Q := P^.Items[0].Q + i; end;
    end;
  end;
end;

begin
  Fill(@A, 1);
  Fill(@B, 2);
  A.Next := @B;
  WriteLn(Walk(@A));
  WriteLn(Floats(@A):0:4, ' ', A.Items[1].D:0:4, ' ', A.Items[2].F:0:4);
  WriteLn(ThroughCall(@A));
  WriteLn(ThroughPointer(@A));
  WriteLn(Whole(5));
  WriteLn(Handled(@A, 20), ' ', Handled(@B, 20));
  SetLength(Nodes, 3);
  Fill(@Nodes[0], 3);
  Fill(@Nodes[1], 4);
  Fill(@Nodes[2], 5);
  WriteLn(Steps(@Nodes[0], 30));
end.
