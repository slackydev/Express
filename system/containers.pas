{
  The containers of Simba, for scripts in {$mode lape}, which has them without
  asking. Elsewhere: import 'system/containers.pas' as *

    TMap<K, V>       a list of keys and values, looked up one by one
    TStringMap<V>    keys are strings, found by their hash. CaseSens is off
    THeap<V>         Push and Pop, the lowest value first
    TArrayBuffer<V>  an array that grows by more than it needs

  They are records: a variable of one is empty and ready, there is nothing to
  create. Its items are an array, which a copy of the record shares.
}
unit containers;
{$zerobasedstrings on}
{$rangechecks on}
interface

const
  LINE_SEP = #10;

type
  TMap<_K, _V> = record
  private
    FInvalidVal: _V;
    FCount: Int32;
    FItems: array of record Key: _K; Value: _V; end;
    procedure CheckIndex(Index: Int32);
    function  GetValue(const AKey: _K): _V;
    procedure SetValue(const AKey: _K; const AValue: _V);
    function  GetValueAt(Index: Int32): _V;
    procedure SetValueAt(Index: Int32; const AValue: _V);
    function  GetKeyAt(Index: Int32): _K;
    procedure SetKeyAt(Index: Int32; const AKey: _K);
    function  GetValues: array of _V;
    function  GetKeys: array of _K;
  public
    function  IndexOf(const AKey: _K): Int32;
    function  Exists(const AKey: _K): Boolean;
    procedure DeleteIndex(Index: Int32);
    procedure Delete(const AKey: _K);
    procedure Clear;
    function  ToString: String;
    property Value[const AKey: _K]: _V read GetValue write SetValue;
    property ValueFromIndex[Index: Int32]: _V read GetValueAt write SetValueAt;
    property KeyFromIndex[Index: Int32]: _K read GetKeyAt write SetKeyAt;
    property Values: array of _V read GetValues;
    property Keys: array of _K read GetKeys;
    property Count: Int32 read FCount;
    property InvalidVal: _V read FInvalidVal write FInvalidVal;
  end;

  TStringMap<_V> = record
  private
    FInvalidVal: _V;
    FCaseSens: Boolean;
    FCount: Int32;
    FItems: array of record Key: String; Hash: UInt64; Value: _V; end;
    procedure CheckIndex(Index: Int32);
    function  FirstAt(Hash: UInt64): Int32;
    function  GetValue(const AKey: String): _V;
    procedure SetValue(const AKey: String; const AValue: _V);
    function  GetValueAt(Index: Int32): _V;
    procedure SetValueAt(Index: Int32; const AValue: _V);
    function  GetKeyAt(Index: Int32): String;
    procedure SetKeyAt(Index: Int32; const AKey: String);
    function  GetValues: array of _V;
    function  GetKeys: array of String;
  public
    function  IndexOf(const AKey: String): Int32;
    function  Exists(const AKey: String): Boolean;
    procedure DeleteIndex(Index: Int32);
    procedure Delete(const AKey: String);
    procedure Clear;
    function  ToString: String;
    property Value[const AKey: String]: _V read GetValue write SetValue;
    property ValueFromIndex[Index: Int32]: _V read GetValueAt write SetValueAt;
    property KeyFromIndex[Index: Int32]: String read GetKeyAt write SetKeyAt;
    property Values: array of _V read GetValues;
    property Keys: array of String read GetKeys;
    property Count: Int32 read FCount;
    property CaseSens: Boolean read FCaseSens write FCaseSens;
    property InvalidVal: _V read FInvalidVal write FInvalidVal;
  end;

  THeap<_V> = record
  public type
    TItem = record Index: Int32; Value: _V; end;
    TItemArray = array of TItem;
  private
    FCount: Int32;
    FItems: TItemArray;
    procedure MoveDown(StartPos, Pos: Int32);
    procedure MoveUp(Pos: Int32);
  public
    procedure Push(const Value: _V; Index: Int32);
    function  Pop: TItem;
    function  Peek: TItem;
    procedure Clear;
    function  ToString: String;
    property Items: TItemArray read FItems;
    property Count: Int32 read FCount;
  end;

  TArrayBuffer<_V> = record
  public
    Count: Int32;
    Items: array of _V;
    procedure Add(const Value: _V); overload;
    procedure Add(const Values: array of _V); overload;
    function  First: _V;
    function  Last: _V;
    function  Pop: _V;
    function  ToArray: array of _V;
    procedure Clear;
    function  ToString: String;
  end;

function _StringMapHash(const Str: String): UInt64;

var
  __ExceptionMessage: String; // set as an except block without `on` starts

// Lape's: the text of the error that the last except block took
function GetExceptionMessage: String;

implementation

function GetExceptionMessage: String;
begin
  Result := __ExceptionMessage;
end;

procedure TMap<_K, _V>.CheckIndex(Index: Int32);
begin
  if (Index < 0) or (Index >= FCount) then
    raise Exception.Create(Format('Index %d out of range (Low:0, High:%d)', [Index, FCount - 1]));
end;

function TMap<_K, _V>.IndexOf(const AKey: _K): Int32;
begin
  for Result := 0 to FCount - 1 do
    if FItems[Result].Key = AKey then Exit(Result);
  Result := -1;
end;

function TMap<_K, _V>.Exists(const AKey: _K): Boolean;
begin
  Result := IndexOf(AKey) >= 0;
end;

function TMap<_K, _V>.GetValue(const AKey: _K): _V;
var i: Int32;
begin
  i := IndexOf(AKey);
  if i >= 0 then Result := FItems[i].Value
  else           Result := FInvalidVal;
end;

procedure TMap<_K, _V>.SetValue(const AKey: _K; const AValue: _V);
var i: Int32;
begin
  i := IndexOf(AKey);
  if i < 0 then
  begin
    i := FCount;
    if i >= FItems.Len then FItems.SetLen(4 + 2 * i);
    FItems[i].Key := AKey;
    FCount := i + 1;
  end;
  FItems[i].Value := AValue;
end;

function TMap<_K, _V>.GetValueAt(Index: Int32): _V;
begin
  CheckIndex(Index);
  Result := FItems[Index].Value;
end;

procedure TMap<_K, _V>.SetValueAt(Index: Int32; const AValue: _V);
begin
  CheckIndex(Index);
  FItems[Index].Value := AValue;
end;

function TMap<_K, _V>.GetKeyAt(Index: Int32): _K;
begin
  CheckIndex(Index);
  Result := FItems[Index].Key;
end;

procedure TMap<_K, _V>.SetKeyAt(Index: Int32; const AKey: _K);
begin
  CheckIndex(Index);
  FItems[Index].Key := AKey;
end;

function TMap<_K, _V>.GetValues: array of _V;
var i: Int32;
begin
  Result.SetLen(FCount);
  for i := 0 to FCount - 1 do Result[i] := FItems[i].Value;
end;

function TMap<_K, _V>.GetKeys: array of _K;
var i: Int32;
begin
  Result.SetLen(FCount);
  for i := 0 to FCount - 1 do Result[i] := FItems[i].Key;
end;

procedure TMap<_K, _V>.DeleteIndex(Index: Int32);
var i: Int32;
begin
  CheckIndex(Index);
  for i := Index to FCount - 2 do FItems[i] := FItems[i + 1];
  FCount -= 1;
  // lets go of what the last one held
  FItems[FCount].Key   := Default(_K);
  FItems[FCount].Value := Default(_V);
end;

procedure TMap<_K, _V>.Delete(const AKey: _K);
var i: Int32;
begin
  i := IndexOf(AKey);
  if i >= 0 then DeleteIndex(i);
end;

procedure TMap<_K, _V>.Clear;
begin
  FCount := 0;
end;

function TMap<_K, _V>.ToString: String;
var i: Int32;
begin
  Result := 'Count=' + FCount.__lapestr__();
  for i := 0 to FCount - 1 do
    Result += LINE_SEP + ' [Key=' + FItems[i].Key.__lapestr__() + ', Value=' + FItems[i].Value.__lapestr__() + ']';
end;

function _StringMapHash(const Str: String): UInt64;
var i: Int32;
begin
  Result := UInt64($CBF29CE484222325);
  for i := 0 to Str.High do
    Result := (Result xor UInt64(Ord(Str[i]))) * UInt64($0100000001B3);
end;

procedure TStringMap<_V>.CheckIndex(Index: Int32);
begin
  if (Index < 0) or (Index >= FCount) then
    raise Exception.Create(Format('Index %d out of range (Low:0, High:%d)', [Index, FCount - 1]));
end;

// The items are in the order of their hashes: the first one that is not below
function TStringMap<_V>.FirstAt(Hash: UInt64): Int32;
var Hi, Mid: Int32;
begin
  Result := 0;
  Hi := FCount;
  while Result < Hi do
  begin
    Mid := (Result + Hi) div 2;
    if FItems[Mid].Hash < Hash then Result := Mid + 1
    else                            Hi := Mid;
  end;
end;

function TStringMap<_V>.IndexOf(const AKey: String): Int32;
var
  Hash: UInt64;
  Key: String;
begin
  if FCaseSens then Key := AKey else Key := UpperCase(AKey);
  Hash := _StringMapHash(Key);
  Result := FirstAt(Hash);
  while (Result < FCount) and (FItems[Result].Hash = Hash) do
  begin
    if FItems[Result].Key = Key then Exit;
    Result += 1;
  end;
  Result := -1;
end;

function TStringMap<_V>.Exists(const AKey: String): Boolean;
begin
  Result := IndexOf(AKey) >= 0;
end;

function TStringMap<_V>.GetValue(const AKey: String): _V;
var i: Int32;
begin
  i := IndexOf(AKey);
  if i >= 0 then Result := FItems[i].Value
  else           Result := FInvalidVal;
end;

procedure TStringMap<_V>.SetValue(const AKey: String; const AValue: _V);
var
  i: Int32;
  Hash: UInt64;
  Key: String;
begin
  i := IndexOf(AKey);
  if i >= 0 then
  begin
    FItems[i].Value := AValue;
    Exit;
  end;

  if FCaseSens then Key := AKey else Key := UpperCase(AKey);
  if FCount >= FItems.Len then FItems.SetLen(4 + 2 * FCount);
  Hash := _StringMapHash(Key);
  i := FirstAt(Hash);
  if i < FCount then
  begin
    // the free one after the last makes the gap: its key and value are let go
    FItems[FCount].Key   := '';
    FItems[FCount].Value := Default(_V);
    Move(FItems[i], FItems[i + 1], (FCount - i) * SizeOf(FItems[0]));
    System.FillByte(@FItems[i], SizeOf(FItems[0]), 0);
  end;
  FItems[i].Key   := Key;
  FItems[i].Hash  := Hash;
  FItems[i].Value := AValue;
  FCount := FCount + 1;
end;

function TStringMap<_V>.GetValueAt(Index: Int32): _V;
begin
  CheckIndex(Index);
  Result := FItems[Index].Value;
end;

procedure TStringMap<_V>.SetValueAt(Index: Int32; const AValue: _V);
begin
  CheckIndex(Index);
  FItems[Index].Value := AValue;
end;

function TStringMap<_V>.GetKeyAt(Index: Int32): String;
begin
  CheckIndex(Index);
  Result := FItems[Index].Key;
end;

procedure TStringMap<_V>.SetKeyAt(Index: Int32; const AKey: String);
var Kept: _V;
begin
  CheckIndex(Index);
  Kept := FItems[Index].Value;
  DeleteIndex(Index);
  SetValue(AKey, Kept);
end;

function TStringMap<_V>.GetValues: array of _V;
var i: Int32;
begin
  Result.SetLen(FCount);
  for i := 0 to FCount - 1 do Result[i] := FItems[i].Value;
end;

function TStringMap<_V>.GetKeys: array of String;
var i: Int32;
begin
  Result.SetLen(FCount);
  for i := 0 to FCount - 1 do Result[i] := FItems[i].Key;
end;

procedure TStringMap<_V>.DeleteIndex(Index: Int32);
begin
  CheckIndex(Index);
  FItems[Index].Key   := '';
  FItems[Index].Value := Default(_V);
  FCount -= 1;
  if Index < FCount then
  begin
    Move(FItems[Index + 1], FItems[Index], (FCount - Index) * SizeOf(FItems[0]));
    System.FillByte(@FItems[FCount], SizeOf(FItems[0]), 0);
  end;
end;

procedure TStringMap<_V>.Delete(const AKey: String);
var i: Int32;
begin
  i := IndexOf(AKey);
  if i >= 0 then DeleteIndex(i);
end;

procedure TStringMap<_V>.Clear;
begin
  FCount := 0;
end;

function TStringMap<_V>.ToString: String;
var i: Int32;
begin
  Result := 'Count=' + FCount.__lapestr__();
  for i := 0 to FCount - 1 do
    Result += LINE_SEP + ' [Key=' + FItems[i].Key + ', Value=' + FItems[i].Value.__lapestr__() + ']';
end;

procedure THeap<_V>.MoveDown(StartPos, Pos: Int32);
var
  Item: TItem;
  Parent: Int32;
begin
  Item := FItems[Pos];
  while Pos > StartPos do
  begin
    Parent := (Pos - 1) div 2;
    if not (Item.Value < FItems[Parent].Value) then Break;
    FItems[Pos] := FItems[Parent];
    Pos := Parent;
  end;
  FItems[Pos] := Item;
end;

procedure THeap<_V>.MoveUp(Pos: Int32);
var
  Item: TItem;
  StartPos, Child: Int32;
begin
  StartPos := Pos;
  Item  := FItems[Pos];
  Child := 2 * Pos + 1;
  while Child < FCount do
  begin
    if (Child + 1 < FCount) and not (FItems[Child].Value < FItems[Child + 1].Value) then
      Child += 1;
    FItems[Pos] := FItems[Child];
    Pos   := Child;
    Child := 2 * Pos + 1;
  end;
  FItems[Pos] := Item;
  MoveDown(StartPos, Pos);
end;

procedure THeap<_V>.Push(const Value: _V; Index: Int32);
begin
  if FCount >= FItems.Len then FItems.SetLen(4 + 2 * FCount);
  FItems[FCount].Value := Value;
  FItems[FCount].Index := Index;
  MoveDown(0, FCount);
  FCount := FCount + 1;
end;

function THeap<_V>.Peek: TItem;
begin
  if FCount = 0 then raise Exception.Create('Index 0 out of range (Low:0, High:-1)');
  Result := FItems[0];
end;

function THeap<_V>.Pop: TItem;
begin
  Result := Peek();
  FCount -= 1;
  FItems[0] := FItems[FCount];
  if FCount > 0 then MoveUp(0);
end;

procedure THeap<_V>.Clear;
begin
  FCount := 0;
end;

function THeap<_V>.ToString: String;
var i: Int32;
begin
  Result := 'Count=' + FCount.__lapestr__();
  for i := 0 to FCount - 1 do
    Result += LINE_SEP + ' [Index=' + FItems[i].Index.__lapestr__() + ', Value=' + FItems[i].Value.__lapestr__() + ']';
end;

procedure TArrayBuffer<_V>.Add(const Value: _V);
begin
  if Count >= Items.Len then Items.SetLen(4 + 2 * Items.Len);
  Items[Count] := Value;
  Count += 1;
end;

procedure TArrayBuffer<_V>.Add(const Values: array of _V);
var i: Int32;
begin
  if Count + Values.Len > Items.Len then
    Items.SetLen(4 + Values.Len + 2 * Items.Len);
  for i := 0 to Values.High do
  begin
    Items[Count] := Values[i];
    Count += 1;
  end;
end;

function TArrayBuffer<_V>.First: _V;
begin
  Result := Items[0];
end;

function TArrayBuffer<_V>.Last: _V;
begin
  Result := Items[Count - 1];
end;

function TArrayBuffer<_V>.Pop: _V;
begin
  Result := Items[Count - 1];
  Count -= 1;
  Items.SetLen(Count);
end;

function TArrayBuffer<_V>.ToArray: array of _V;
var i: Int32;
begin
  Result.SetLen(Count);
  for i := 0 to Count - 1 do Result[i] := Items[i];
end;

procedure TArrayBuffer<_V>.Clear;
begin
  Count := 0;
end;

function TArrayBuffer<_V>.ToString: String;
begin
  Result := 'Count=' + Count.__lapestr__() + LINE_SEP + 'Items=' + ToArray().__lapestr__();
end;

end.
