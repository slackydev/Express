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
end.
