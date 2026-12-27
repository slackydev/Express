program item_of_property;
// An item of an array that a property or a call gives is a place like any other:
// what it held is released, and what it gets is kept
type
  TThing = class
    N: Int32;
    constructor Create(AN: Int32);
    destructor Destroy; override;
  end;
  TItem = record
    Key: Int32;
    Val: TThing;
    Name: string;
  end;
  TRow = array of TItem;
  TGrid = array of TRow;
  TThings = array of TThing;
  THolder = class
  private
    FGrid: TGrid;
    FThings: TThings;
  public
    function All: TThings;
    property Grid: TGrid read FGrid;
    property Things: TThings read FThings;
  end;

var Live: Int32;

constructor TThing.Create(AN: Int32);
begin
  N := AN;
  Inc(Live);
end;

destructor TThing.Destroy;
begin
  Dec(Live);
  inherited;
end;

function THolder.All: TThings;
begin
  Result := FThings;
end;

procedure Fill(h: THolder);
var i: Int32;
begin
  for i := 0 to 2 do
  begin
    h.Things[i] := TThing.Create(i);
    h.Grid[1][i].Val := TThing.Create(10 + i);
    h.Grid[1][i].Name := 'item ' + Chr(Ord('0') + i);
  end;
end;

procedure Test;
var
  h: THolder;
  i, Sum: Int32;
begin
  h := THolder.Create;
  SetLength(h.FThings, 3);
  SetLength(h.FGrid, 2);
  SetLength(h.FGrid[1], 3);
  Fill(h);
  Sum := 0;
  for i := 0 to 2 do Sum := Sum + h.Things[i].N + h.Grid[1][i].Val.N;
  WriteLn(Live, ' ', Sum, ' ', h.Grid[1][2].Name);

  for i := 0 to 2 do
  begin
    h.Grid[1][i].Val.Free;
    h.Things[i].Free;
  end;
  WriteLn(Live);

  Fill(h);
  h.All[0].Free;
  h.All[0] := TThing.Create(5);
  WriteLn(Live, ' ', h.Things[0].N);
  for i := 0 to 2 do
  begin
    h.Grid[1][i].Val.Free;
    h.Things[i].Free;
  end;
  h.Free;
  WriteLn(Live);
end;

begin
  Test;
  Test;
end.
