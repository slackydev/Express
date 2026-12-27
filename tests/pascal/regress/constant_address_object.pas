{ A constant address used as an object, TOp(Pointer(-1)): it can be stored,
  passed and compared like any other, and nothing is counted or freed there }
program constant_address_object;
{$mode objfpc}{$H+}
type
  TBase = class
    N: Integer;
    constructor Create(A: Integer);
    procedure Hello; virtual;
  end;
  TOp = class(TBase)
    Name: string;
    procedure Hello; override;
  end;
  TBox = class
    Op: TOp;
  end;
  TRec = record
    Op: TOp;
    K: Integer;
  end;

constructor TBase.Create(A: Integer);
begin
  N := A;
end;

procedure TBase.Hello;
begin
  WriteLn('base');
end;

procedure TOp.Hello;
begin
  WriteLn('op ', N);
end;

const
  Paren = Pointer(-1);

var
  Stack: array of TOp;

procedure Push(Op: TOp);
begin
  SetLength(Stack, Length(Stack) + 1);
  Stack[High(Stack)] := Op;
end;

function Pop: TOp;
begin
  Result := Stack[High(Stack)];
  SetLength(Stack, Length(Stack) - 1);
end;

function Mark: TOp;
begin
  Result := TOp(Paren);
end;

function Say(Op: TOp): string;
begin
  if Op = nil then Result := 'nil'
  else if Op = TOp(Paren) then Result := 'paren'
  else if Op = TOp(Pointer(-2)) then Result := 'two'
  else Result := 'object';
end;

{ the constant of a routine, in a routine inside it }
procedure Outer;
const
  Inner = Pointer(-3);
var
  Last: TOp;
  procedure Put(Item: TOp);
  begin
    Last := Item;
    WriteLn(Ord(Item = TOp(Inner)), Ord(Last = TOp(Inner)), Ord(Last = TOp(Pointer(-3))));
  end;
begin
  Put(TOp(Inner));
  Put(TOp.Create(1));
end;

procedure Loop;
var
  i, n: Integer;
  a, b: TOp;
  r, q: TRec;
begin
  n := 0;
  a := TOp.Create(5);
  for i := 1 to 20000 do
  begin
    b := TOp(Paren);
    r.Op := b;
    q := r;
    if q.Op = TOp(Paren) then Inc(n);
    b := a;
    r.Op := a;
    q := r;
    if q.Op <> TOp(Paren) then Inc(n);
  end;
  WriteLn(n, ' ', a.N);
end;

var
  Typed: TOp;
  x, y: TOp;
  b: TBase;
  box: TBox;
  fixed: array[0..2] of TOp;
  i: Integer;
begin
  for i := 1 to 3 do
  begin
    Push(TOp.Create(i));
    Push(TOp(Paren));
  end;
  for i := 1 to 6 do
  begin
    x := Pop;
    if x <> TOp(Paren) then x.Hello else WriteLn('paren');
  end;

  Typed := TOp(Pointer(-1));
  box := TBox.Create;
  box.Op := Mark();
  fixed[0] := TOp(Pointer(-2));
  fixed[1] := box.Op;
  fixed[2] := TOp.Create(9);
  WriteLn(Say(fixed[0]), ' ', Say(fixed[1]), ' ', Say(fixed[2]), ' ', Say(nil), ' ', Say(Typed), ' ', Say(TOp(Pointer(0))));

  y := TOp(Pointer(-1));
  WriteLn(Ord(Pointer(y) = Pointer(Mark())), Ord(y = TOp(Pointer(PtrInt(-1)))), Ord(TBase(Paren) = y));

  b := TBase(Paren);
  WriteLn(Ord(b = y), ' ', Ord(b = nil), ' ', Ord(Assigned(b)));
  Loop;
  Outer;
  Push(TOp(Paren));
  Stack := nil;
  box := nil;
  x := nil;
  WriteLn('done');
end.
