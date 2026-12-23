// Static arrays whose items are strings, arrays, objects or records of them:
// copied, passed, returned, released (live counts the objects)
type
  TNode = class
    id: Int32;
    kids: array[0..1] of TNode;
    names: array[1..3] of string;
    constructor Create(i: Int32);
    destructor Destroy; override;
  end;
  TStr3 = array[0..2] of string;
  TBig = array[0..99] of string;
  TNodes = array[0..2] of TNode;
  TRec = record a: Int32; s: TStr3; m: array[0..1] of array of Int32; end;
  TGrid = array[0..1, 0..2] of string;
var live: Int32;
constructor TNode.Create(i: Int32); begin id := i; Inc(live); end;
destructor TNode.Destroy; begin Dec(live); inherited; end;

function Mk(n: Int32): TStr3;
var i: Int32;
begin for i := 0 to 2 do Result[i] := 's' + IntToStr(n + i); end;
function Pass(a: TStr3): string;
begin a[1] := a[1] + '!'; Result := a[0] + a[1] + a[2]; end;
procedure Ref(var a: TStr3); begin a[2] := a[2] + '?'; end;
procedure Co(const a: TStr3); begin WriteLn(a[0], a[1], a[2]); end;
function Nodes(n: Int32): TNodes;
var i: Int32; begin for i := 0 to 2 do Result[i] := TNode.Create(n+i); end;
function Open(const a: array of string): string;
var i: Int32; begin Result := ''; for i := 0 to High(a) do Result := Result + a[i] + ','; end;
function RecOf(n: Int32): TRec;
begin Result.a := n; Result.s := Mk(n); Result.m[1] := [n, n+1]; end;

procedure Test;
var a, b: TStr3; g, h: TGrid; big, big2: TBig; ns: TNodes; r, q: TRec; i: Int32; s: string; n: TNode;
begin
  a := Mk(1); b := a; b[0] := 'zz'; WriteLn(a, b);
  a := a; WriteLn(a);
  WriteLn(Pass(a), Pass(Mk(5))); WriteLn(a);
  Ref(a); Co(a); Co(Mk(7));
  g[1, 2] := 'x' + IntToStr(3); h := g; g[1] := Mk(20) ; WriteLn(g, h);
  for i := 0 to 99 do big[i] := 'b' + IntToStr(i);
  big2 := big; big[5] := ''; WriteLn(big2[5], big2[99], Length(big[5]));
  ns := Nodes(1); WriteLn(live);
  ns[1] := nil; WriteLn(live);
  ns := Nodes(10); WriteLn(live);
  r := RecOf(3); q := r; q.s[1] := 'changed'; q.m[1][0] := 77; WriteLn(r.s, r.m[1], q.s, q.m[1]);
  WriteLn(Open(a), Open(Mk(3)), Open(r.s), Open(ns[0].names));
  for s in a do Write(s, ';'); WriteLn;
  for s in r.s do begin r.s[2] := 'new' + s; Write(s, ';'); end; WriteLn;
  n := TNode.Create(50); n.kids[0] := TNode.Create(51); n.kids[1] := TNode.Create(52);
  n.kids[0].kids[0] := TNode.Create(53); n.names[2] := 'nm' + IntToStr(4);
  WriteLn(live, n.names[2]);
  n.kids := n.kids[0].kids; WriteLn(live, ' ', n.kids[0].id, n.kids[1] = nil);
  n := nil; WriteLn(live);
  a := ['p', 'q', 'r' + IntToStr(1)]; WriteLn(a);
  b := default(TStr3); WriteLn(b, High(b));
end;
procedure Exc(k: Int32);
var a: TNodes; b: TStr3;
begin
  a := Nodes(k); b := Mk(k);
  if k > 0 then raise Exception.Create('e' + b[1]);
end;
var k: Int32; gl: TNodes; dyn: array of TStr3; 
begin
  Test; WriteLn('live ', live);
  for k := 0 to 2 do try Exc(k) except on e: Exception do WriteLn(e.Message, live) end;
  gl := Nodes(1); gl := Nodes(4); WriteLn(live);
  gl[0] := nil; gl[1] := nil; gl[2] := nil; WriteLn(live);
  SetLength(dyn, 3); dyn[1] := Mk(1); dyn[2][1] := 'k'+IntToStr(2); SetLength(dyn, 5); WriteLn(dyn);
  dyn[1] := dyn[2]; SetLength(dyn, 2); WriteLn(dyn);
end.
