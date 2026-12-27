// procedure ... of object and @obj.Method: a method bound to its object
type
  TNotify = procedure(n: Int32) of object;
  TObj = class
    Name: String;
    procedure Say(n: Int32);
  end;
  TCounter = record
    Total: Int32;
  end;

  // an event of its own: the object and the method pointer refer to each other
  TOwner = class
    Name: String;
    OnSay: TNotify;
    destructor Destroy; override;
    procedure Say(n: Int32);
  end;
  THolder = record
    Name: String;
    Item: TOwner;
    procedure Say(n: Int32);
  end;

destructor TOwner.Destroy;
begin
  WriteLn('gone ', Name);
  inherited;
end;

procedure TOwner.Say(n: Int32);
begin
  WriteLn(Name, ' ', n);
end;

procedure THolder.Say(n: Int32);
begin
  WriteLn(Name, ' holds ', Item.Name, ' ', n);
end;

function MakeOwner(s: String): TOwner;
begin
  Result := TOwner.Create;
  Result.Name := s;
end;

procedure Plain(n: Int32);
begin
  WriteLn('plain ', n);
end;

procedure TObj.Say(n: Int32);
begin
  WriteLn(Name, ' ', n);
end;

function TCounter.Get: Int32;
begin
  Result := Total * 10;
end;

procedure Run(cb: TNotify; n: Int32);
begin
  cb(n);
end;

function Bound(s: String): TNotify;
var o: TObj;
begin
  o := TObj.Create;
  o.Name := s;
  Result := @o.Say;
end;

// a method pointer keeps its object, or its copy of a record, as long as it lives
procedure Lifetime;
var
  o: TOwner;
  h: THolder;
  cb, cb2: TNotify;
  all: array of TNotify;
  i: Int32;
begin
  o := MakeOwner('a');
  cb := @o.Say;
  cb2 := cb;
  o := nil;
  cb := nil;
  cb2(4);
  cb2 := nil;
  WriteLn('after nil');

  o := MakeOwner('b');
  cb := @o.Say;
  o := nil;
  cb := @Plain;
  cb(5);

  h.Name := 'record';
  h.Item := MakeOwner('c');
  cb := @h.Say;
  h.Item := nil;
  cb(6);
  cb := nil;

  SetLength(all, 3);
  for i := 0 to 2 do
  begin
    o := MakeOwner('d');
    o.Name += Chr(Ord('0') + i);
    all[i] := @o.Say;
    o := nil;
  end;
  all[1](7);
  SetLength(all, 1);
  WriteLn('one left');
  all := nil;

  o := MakeOwner('e');
  o.OnSay := @o.Say;
  o.OnSay(8);
  o.OnSay := nil;
  o.Free;
  WriteLn('end');
end;

var
  o: TObj;
  cb: TNotify;
  c: TCounter;
  g: function: Int32 of object;
begin
  o := TObj.Create;
  o.Name := 'first';
  cb := @o.Say;
  cb(1);
  Run(@o.Say, 2);
  cb := Bound('made in a function');
  cb(3);
  c.Total := 4;
  g := @c.Get;
  c.Total := 0;
  WriteLn(g());
  Lifetime;
end.
