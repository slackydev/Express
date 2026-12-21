program selfhost_features;
// What compiling Express's own source needed: unit cycles through the
// implementation, generic classes and records with methods outside the type,
// class properties, implicit conversions, WriteStr, 1-based strings.
{$mode objfpc}
{$zerobasedstrings off}
uses RegressCycA, RegressCycB;

type
  TBox<K, V> = class
  public type
    TElem = record key: K; val: V; end;
    TElems = array of TElem;
    THash = function(constref key: K): UInt32;
  private
    FItems: TElems;
    FHash: THash;
    function GetItem(i: Int32): V;
  public
    constructor Create(AHash: THash);
    procedure Put(k: K; v: V);
    function HashOf(constref k: K): UInt32;
    property Item[i: Int32]: V read GetItem; default;
    property Items: TElems read FItems write FItems;
  end;

  generic TStack<T> = record
  public type
    TItems = array of T;
  public
    Data: TItems;
    Top: Int32;
    procedure Init;
    procedure Push(x: T);
    function Pop: T;
  end;

  TTag = record
    Kind: Int32;
    Text: string;
  end;


const
  OddKinds = [kOne, kThree];

constructor TBox<K, V>.Create(AHash: THash);
begin
  FHash := AHash;
end;

function TBox<K, V>.GetItem(i: Int32): V;
begin
  Result := FItems[i].val;
end;

procedure TBox<K, V>.Put(k: K; v: V);
var e: TElem;
begin
  e.key := k;
  e.val := v;
  SetLength(FItems, Length(FItems) + 1);
  FItems[High(FItems)] := e;
end;

function TBox<K, V>.HashOf(constref k: K): UInt32;
begin
  Result := FHash(k);
end;

procedure TStack.Init;
begin
  Top := 0;
  SetLength(Data, 0);
end;

procedure TStack.Push(x: T);
begin
  SetLength(Data, Top + 1);
  Data[Top] := x;
  Inc(Top);
end;

function TStack.Pop: T;
begin
  Dec(Top);
  Result := Data[Top];
end;

operator := (x: Int64): TTag;
begin
  Result.Kind := 1;
  Result.Text := '';
end;

operator := (x: string): TTag;
begin
  Result.Kind := 2;
  Result.Text := x;
end;

function HashLen(constref k: string): UInt32;
begin
  Result := Length(k);
end;

function Show(constref s: string): string;
begin
  Result := '[' + s + ']';
end;

type
  TStrBox = specialize TBox<string, Int32>;
  TPairBox = specialize TBox<string, string>;
  TIntStack = specialize TStack<Int32>;

var
  a: TStrBox;
  b: TPairBox;
  st: TIntStack;
  t: TTag;
  s: string;
begin
  // a unit cycle: RegressCycB uses RegressCycA, whose implementation uses RegressCycB
  Sizes[kOne] := 1; Sizes[kTwo] := 2; Sizes[kThree] := 4;
  WriteLn(Twice, ' ', KindName(Pick), ' ', KindName(Pick(0)));
  WriteLn(Low(TKind) = kOne, ' ', High(TKind) = kThree, ' ', kThree in OddKinds, ' ', kTwo in OddKinds);

  // two specializations of one generic class keep their own inner types
  a := TStrBox.Create(@HashLen);
  b := TPairBox.Create(@HashLen);
  a.Put('x', 7);
  b.Put('y', 'z');
  WriteLn(a[0], ' ', b[0], ' ', Length(a.Items), ' ', a.HashOf('four'));

  st.Init;
  st.Push(3); st.Push(5);
  WriteLn(st.Pop, ' ', st.Pop);

  t := 5;  WriteLn(t.Kind);
  t := 'tag'; WriteLn(t.Kind, ' ', t.Text);

  WriteStr(s, 'n=', 42, ' ', kTwo);
  WriteLn(s, ' ', Show('lit'));

  s := 'hello';
  WriteLn(s[1], ' ', Copy(s, 2, 3), ' ', 'he' = Copy(s, 1, 2));

  try
    raise Exception.Create('boom') at nil;
  except
    on E: Exception do WriteLn(E.Message);
  end;
end.
