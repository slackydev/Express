program short_strings;
{$mode objfpc}{$H+}{$zerobasedstrings off}
// string[N] and ShortString: a byte with the length, then room for N characters.
// What does not fit is cut off.
const
  ROOM = 4;
  Three: string[3] = 'haihai';
  Names: array[0..2] of string[5] = ('one', 'two', 'thirteen');

type
  TName = string[8];
  TKey  = string[ROOM * 2 - 1];
  TItem = packed record
    Id: Byte;
    Name: TName;
    Id2: Byte;
  end;
  PShort = ^ShortString;

function Twice(const s: string): string;
begin
  Result := s + s;
end;

function Cut(s: TName): TName;
begin
  s[1] := '<';
  Result := s + '>';
end;

procedure Add(var s: ShortString; c: Char);
begin
  s := s + c;
end;

function Kind(const s: ShortString): string; overload; begin Result := 'short ' + s; end;
function Kind(n: LongInt): string; overload; begin Result := 'number'; end;

procedure Test;
var
  a: string[3];
  b: TName;
  k: TKey;
  s: ShortString;
  t: string;
  c: Char;
  r, q: TItem;
  p: PShort;
  i: LongInt;
begin
  WriteLn(SizeOf(a), ' ', SizeOf(TName), ' ', SizeOf(k), ' ', SizeOf(ShortString), ' ', SizeOf(TItem));
  a := 'abcdef';
  b := 'abcdef';
  k := '123456789';
  WriteLn(a, ' ', b, ' ', k, ' ', Three, ' ', Names[2], ' ', Length(a), ' ', Length(b), ' ', Ord(a[0]));
  WriteLn(High(a), ' ', Low(a), ' ', High(TName), ' ', a[1], a[3]);

  t := a;
  WriteLn(t, ' ', Length(t), ' ', Twice(a), ' ', Twice(b + a));
  s := t + '-' + b;
  WriteLn(s, ' ', Length(s));
  a := s;
  b := a;
  WriteLn(a = b, ' ', a = 'abc', ' ', a < 'abd', ' ', a <> s, ' ', a + b = 'abcabc', ' ', a = '');
  a := 'x';
  a := a + 'y';
  a := a + 'zw';
  WriteLn(a, ' ', Length(a));
  a := '';
  WriteLn('[', a, '] ', Length(a), ' ', a = '');
  c := 'q';
  a := c;
  WriteLn(a, Length(a));

  for c in b do Write(c, '.');
  for c in Twice(b) do Write(c, '.');
  WriteLn;
  for i := 1 to Length(k) do Write(k[i], ',');
  WriteLn;

  b := 'abcdefgh';
  b[2] := 'B';
  Delete(b, 4, 2);
  WriteLn(b, ' ', Length(b));
  Insert('123', b, 2);
  WriteLn(b, ' ', Length(b));
  SetLength(b, 4);
  WriteLn(b, ' ', Copy(b, 2, 2), ' ', Pos('3', b), ' ', UpCase(b[1]));
  WriteLn(Cut(b), ' ', Cut(b) + 'x', ' ', Length(Cut(b)), ' ', Twice(Cut(b)), ' ', b);

  FillChar(r, SizeOf(r), 0);
  r.Id := 7;
  r.Id2 := 9;
  r.Name := 'a name that is long';
  q := r;
  r.Name := 'other';
  WriteLn(q.Id, ' ', q.Name, ' ', q.Id2, ' ', r.Name);

  s := 'hello';
  Add(s, '!');
  p := @s;
  WriteLn(p^, ' ', Length(p^), ' ', Kind(s), ' ', Kind(a), ' ', Kind(4));
  p^ := 'by pointer';
  WriteLn(s, ' ', ShortString(t), ' ', string(s) + '.', ' ', TName(k + t));
  s := '';
  for i := 1 to 300 do s := s + Chr(Ord('0') + i mod 10);
  WriteLn(Length(s), ' ', s[255]);
end;

begin
  Test;
end.
