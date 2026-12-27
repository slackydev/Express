program object_free;
// Pascal objects are counted, like Express's own. x.Free runs Destroy at once and
// gives up the reference x holds; other references keep the memory, no more.
// Without a Free, Destroy runs when the last one goes, and objects that only
// refer to each other are collected, without a Destroy.
type
  TBase = class
    Name: string;
    constructor Create(AName: string);
    destructor Destroy; override;
    procedure Finish;
    function Me: TBase;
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

function TBase.Me: TBase;
begin
  Result := Self;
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

procedure LeaveWith(b: TBase);
begin
  with b.Me do
    with TNode.Create('inner') do
    begin
      SetLength(Kids, 1);
      Kids[0] := b;
      Kids[0] := nil;
      if Name = 'inner' then Exit;
    end;
end;

procedure LeaveIf(b: TBase);
begin
  if b.Me = nil then Exit
  else if b.Me = b then Exit;
end;

procedure LeaveTry(b: TBase);
begin
  with b.Me do
  try
    with b.Me do
      if Me = b then Exit;
  finally
    Name := Name;
  end;
end;

procedure Loops(b: TBase);
var
  i, n: Int32;
  item: TBase;
begin
  for i := 0 to 5 do
    if i = 1 then Inc(n, Length(b.Me.Name))
    else if (i > 4) and (b.Me = nil) then Break;

  for i := 0 to 5 do
    if (i = 1) and (b.Me = b) then Inc(n);

  i := 0;
  while (i < 5) and ((i mod 2 = 0) or (b.Me = b)) do i += 1;
  repeat i -= 1; until (b.Me <> b) or (i = 0);

  for item in [b, b] do
    if item.Me = b then Break;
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
  SetLength(n.Kids, 2);
  n.Kids[0] := k;
  n.Kids[1] := Make('leaf');
  k := nil;
  n.Free;
  WriteLn('  ', n = nil);

  // the kid and its parent refer to each other
  WriteLn('cycle');
  n := TNode.Create('root');
  k := TNode.Create('kid');
  k.Parent := n;
  SetLength(n.Kids, 1);
  n.Kids[0] := k;
  k := nil;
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

  WriteLn('other references');
  for r := 1 to 2 do
  begin
    SetLength(all, 100);
    all[0] := TStrings.Create;
    for i := 1 to High(all) do all[i] := all[0];
    all[0].Free;
    WriteLn('  ', all[0] = nil, ' ', all[1] is TStrings);
    SetLength(all, 0);
  end;

  // each of these leaves a statement early, or skips a part of it that
  // an earlier pass of the loop ran
  WriteLn('branches');
  b := Make('branches');
  for i := 1 to 3 do
  begin
    LeaveWith(b);
    LeaveIf(b);
    LeaveTry(b);
    Loops(b);
  end;
  b.Free;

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
    q.Free;
  end;
  WriteLn('  ', Quiet);

  o := TObject.Create;
  WriteLn('  ', o.ClassName);
  o.Free;
end.
