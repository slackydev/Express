{ Lape's forms, that all Pascal takes: "..." over lines, and `new`. And
  {$mode lape}: strings count from 1. }
program lape_mode;
type
  TShape = class
    Name: string;
    constructor Create(AName: string = 'none');
    function Twice(): string;
  end;
  TBox<T> = class
    Item: T;
    constructor Create(AItem: T);
  end;
  TPt = record
    X, Y: Int32;
    class function Create(AX, AY: Int32): TPt; static;
  end;
  TSize = Int64;

constructor TShape.Create(AName: string);
begin
  Name := AName;
end;

function TShape.Twice(): string;
begin
  Result := Name + Name;
end;

constructor TBox<T>.Create(AItem: T);
begin
  Item := AItem;
end;

class function TPt.Create(AX, AY: Int32): TPt;
begin
  Result.X := AX;
  Result.Y := AY;
end;

var
  A: TShape;
  B: TBox<Int32>;
  P: TPt;
  s: string;
  i: Int32;
  new: Int32;
begin
  A := new TShape();      WriteLn(A.Name);
  A := new TShape('box'); WriteLn(A.Name);
  A := new TShape;        WriteLn(A.Name);
  WriteLn(new TShape('ab').Twice(), new TShape('c').Twice);
  B := new TBox<Int32>(7);
  WriteLn(B.Item);
  P := new TPt(3, 4);
  WriteLn(P.X, ' ', P.Y);
  new := 5;               // still a name of its own
  WriteLn(new + 1);

  s := "one
  'two' {$three} \n
four";
  WriteLn(s);
  WriteLn("x" + "", Length("x"), Length(""));

  s := 'abc';
  WriteLn(s[0], ' ', Low(s), ' ', High(s), ' ', s.High, ' ', Copy(s, 0, 2));
  {$mode lape}
  WriteLn(s[1], ' ', Low(s), ' ', High(s), ' ', s.Low, ' ', s.High(), ' ', Copy(s, 1, 2));
  for i := Low(s) to High(s) do Write(s[i], '.');
  WriteLn(' ', High([1, 2, 3]));
  {$mode objfpc}
  WriteLn(s[1]);
end.
