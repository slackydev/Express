program stored_kinds_mixed;
// short strings and sized booleans next to the other kinds of values: Variants,
// Format's list, sets, open arrays, properties, class fields, Pascal's file records
{$mode objfpc}{$H+}{$zerobasedstrings off}
uses SysUtils, Variants;
type
  TTag = string[4];
  TBox = class
  private
    FTag: TTag;
    FOn: LongBool;
    procedure SetTag(const S: TTag);
  public
    procedure Put(var s: TTag);
    procedure Twice(s: string);
    property Tag: TTag read FTag write SetTag;
    property IsOn: LongBool read FOn write FOn;
  end;
  TTags = array of TTag;
  TRow  = array[1..3] of string[2];

procedure TBox.SetTag(const S: TTag);
begin
  FTag := S;
end;

procedure TBox.Put(var s: TTag);
begin
  s := FTag;
end;

procedure TBox.Twice(s: string);
var t: TTag;
begin
  Put(t);
  FTag := s + t;
end;

function Join(const Items: array of TTag): string;
var i: LongInt;
begin
  Result := '';
  for i := 0 to High(Items) do Result := Result + Items[i] + ';';
end;

function CountOn(a, b: Boolean): LongInt;
begin
  Result := Ord(a) + Ord(b);
end;

procedure Test;
var
  v: Variant;
  l: LongBool;
  w: WordBool;
  t, u: TTag;
  s: string;
  b: TBox;
  tags: TTags;
  row, row2: TRow;
  i: LongInt;
  c: Char;
begin
  l := 2 > 1;
  t := 'text of more';
  v := l; WriteLn(v);
  v := t; WriteLn(v, ' ', Length(string(v)));
  v := 'a variant'; t := v; WriteLn(t);
  v := True; w := v; WriteLn(w, Ord(w));
  WriteLn(Format('%s|%5s|%d', [t, t, Length(t)]));
  WriteLn(BoolToStr(l, True), ' ', UpperCase(t), ' ', Trim(t), ' ', CountOn(l, w), ' ', IntToStr(LongInt(l)));

  b := TBox.Create;
  b.Tag := 'boxed up';
  b.IsOn := l;
  s := b.Tag;
  u := b.Tag;
  WriteLn(s, ' ', u, ' ', b.Tag = 'boxe', ' ', b.IsOn, ' ', not b.IsOn);
  b.Twice(t[1] + t[2]);
  b.Put(t);
  WriteLn(b.Tag, ' ', t, ' ', Length(b.Tag), ' ', b.Tag[2]);
  if b.IsOn and (b.Tag <> '') then WriteLn('on');
  b.Free;

  SetLength(tags, 3);
  tags[0] := 'one'; tags[1] := 'two!!!'; tags[2] := tags[0] + tags[1];
  WriteLn(Join(tags), ' ', Join(['x', 'yyyyyyy']), ' ', Length(tags));
  for i := 1 to 3 do row[i] := IntToStr(i * 1000);
  row2 := row;
  row[2] := 'z';
  WriteLn(row2[1], row2[2], row2[3], ' ', row[2], ' ', SizeOf(row));

  c := t[1];
  if t[2] in ['a'..'z'] then WriteLn('letter ', c);
  case t[1] of
    'a': WriteLn('a');
  else
    WriteLn('other');
  end;
  t := '42';
  WriteLn(StrToInt(t) + 1, ' ', t = '42', ' ', '42' = t, ' ', t + '!' + c, ' ', t > '3');
  Str(12345678, s);
  t := s;
  Val(t, i);
  WriteLn(t, ' ', i, ' ', t[0] = #4);
  l := LongBool(0); w := WordBool(7);
  WriteLn(l or w, ' ', l xor w, ' ', l = w, ' ', Ord(w));
  while not l do l := True;
  WriteLn(l, ' ', (l and (t <> 'x')) = True);
end;

begin
  Test;
end.
