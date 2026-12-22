program object_free;
// x.Free runs Destroy, releases the fields and gives the memory back.
// References to a Pascal object are not counted, as in FPC.
type
  TBase = class
    Name: string;
    constructor Create(AName: string);
    destructor Destroy; override;
    procedure Finish;
  end;

  TNode = class(TBase)
    Data: array of Int32;
    Kids: array of TBase;
    Parent: TNode;
    destructor Destroy; override;
  end;

  TBox = record
    Item: TBase;
    procedure Free;
  end;

  TQuiet = class
    Data: array of Int32;
    destructor Destroy; override;
  end;

  EMine = class(Exception)
    Code: Int32;
  end;

  generic THolder<T> = class
    Items: array of T;
    destructor Destroy; override;
  end;
  TStrings = specialize THolder<string>;

var Quiet: Int32;

destructor TQuiet.Destroy;
begin
  Quiet += Length(Data);
  inherited;
end;

constructor TBase.Create(AName: string);
begin
  Name := AName;
end;

destructor TBase.Destroy;
begin
  WriteLn('  base ', Name, ' (', ClassName, ')');
  inherited;
end;

procedure TBase.Finish;
begin
  Free;
end;

destructor TNode.Destroy;
var i: Int32;
begin
  WriteLn('  node ', Name);
  for i := 0 to High(Kids) do Kids[i].Free;
  inherited Destroy;
end;

procedure TBox.Free;
begin
  WriteLn('  box');
  Item.Free;
end;

destructor THolder.Destroy;
begin
  WriteLn('  holder ', Length(Items));
  inherited;
end;

function Make(AName: string): TBase;
begin
  Result := TBase.Create(AName);
end;

// (quiet: a thread's output is not in order with ours)
procedure FreeIt(q: TQuiet);
begin
  q.Free;
end;

procedure Raises;
var e: EMine;
begin
  e := EMine.Create('mine');
  e.Code := 7;
  raise e;
end;

var
  n, k: TNode;
  b: TBase;
  q: TQuiet;
  o: TObject;
  all: array of TObject;
  box: TBox;
  s: TStrings;
  i, r: Int32;
begin
  WriteLn('tree');
  n := TNode.Create('root');
  SetLength(n.Data, 1000);
  k := TNode.Create('kid');
  k.Parent := n;
  SetLength(n.Kids, 2);
  n.Kids[0] := k;
  n.Kids[1] := Make('leaf');
  n.Free;

  WriteLn('nil');
  b := nil;
  b.Free;

  WriteLn('as TObject, and Destroy');
  o := TNode.Create('obj');
  WriteLn('  ', o is TNode, ' ', TNode(o).Name);
  o.Free;
  b := Make('destroyed');
  b.Destroy;

  WriteLn('from a method, a with, a call and a record');
  Make('finish').Finish;
  b := Make('with');
  with b do Free;
  Make('call').Free;
  box.Item := Make('boxed');
  box.Free;

  WriteLn('generic');
  s := TStrings.Create;
  SetLength(s.Items, 3);
  s.Items[1] := 'a' + 'b';
  s.Free;

  // the variables still refer to freed objects: nothing may touch those
  WriteLn('stale references');
  for r := 1 to 2 do
  begin
    SetLength(all, 100);
    all[0] := TStrings.Create;
    for i := 1 to High(all) do all[i] := all[0];
    all[0].Free;
    SetLength(all, 0);
  end;

  WriteLn('exceptions');
  for r := 1 to 2 do
    try
      Raises;
    except
      on E: EMine do WriteLn('  ', E.Message, ' ', E.Code);
    end;
  WriteLn('freed by a thread');
  for r := 1 to 3 do
  begin
    q := TQuiet.Create;
    SetLength(q.Data, 100);
    WaitForThreadTerminate(ThreadSpawn(FreeIt, q), 5000);
  end;
  WriteLn('  ', Quiet);

  o := TObject.Create;
  WriteLn('  ', o.ClassName);
  o.Free;
end.
