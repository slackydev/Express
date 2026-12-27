program sized_booleans;
{$mode objfpc}{$H+}{$zerobasedstrings off}
// ByteBool, WordBool and LongBool: 1, 2 and 4 bytes, where all but 0 is True and
// True is -1 when it comes from a Boolean
type
  TFlags = packed record
    A: ByteBool;
    B: WordBool;
    C: LongBool;
    D: Boolean;
  end;
  PLong = ^LongInt;
  TBools = array[0..2] of LongBool;

const
  Yes: LongBool = True;
  Few: TBools = (True, False, True);

var
  Calls: LongInt;

function Which(b: Boolean): string; overload;  begin Result := 'Boolean'; end;
function Which(b: ByteBool): string; overload; begin Result := 'ByteBool'; end;
function Which(b: WordBool): string; overload; begin Result := 'WordBool'; end;
function Which(b: LongBool): string; overload; begin Result := 'LongBool'; end;
function Which(b: LongInt): string; overload;  begin Result := 'LongInt'; end;

function Next(b: LongBool): LongBool;
begin
  Inc(Calls);
  Result := not b;
end;

function Plain(b: Boolean): Boolean;
begin
  Result := b;
end;

procedure Flip(var b: LongBool);
begin
  b := not b;
end;

procedure Test;
var
  f: TFlags;
  e: Boolean;
  b: ByteBool;
  w: WordBool;
  l, m: LongBool;
  n: LongInt;
  p: ^LongBool;
begin
  WriteLn(SizeOf(ByteBool), ' ', SizeOf(WordBool), ' ', SizeOf(LongBool), ' ', SizeOf(TFlags), ' ', SizeOf(TBools));
  e := True; b := e; w := e; l := e;
  WriteLn(Ord(e), ' ', Ord(b), ' ', Ord(w), ' ', Ord(l), ' ', LongInt(l), ' ', PLong(@l)^);
  WriteLn(e, ' ', b, ' ', w, ' ', l);
  WriteLn(Which(e), ' ', Which(b), ' ', Which(w), ' ', Which(l), ' ', Which(5));

  // any number but 0
  n := 256;
  l := LongBool(n);
  e := l;
  WriteLn(LongInt(l), ' ', e, ' ', Ord(e), ' ', l = True, ' ', Boolean(l), ' ', WordBool(l), ' ', Ord(Boolean(l)));
  if l then WriteLn('if') else WriteLn('else');
  if not l then WriteLn('if') else WriteLn('else');
  m := 1 = 1;
  WriteLn(l = m, ' ', l <> m, ' ', l and m, ' ', l or m, ' ', not l, ' ', not not l);
  WriteLn(b = w, ' ', w = l, ' ', (e and b) or (w and not l));

  n := 0;
  repeat
    Inc(n);
    l := n > 3;
  until l;
  WriteLn(n);
  while l do
  begin
    Dec(n);
    l := n > 0;
  end;
  WriteLn(n);

  // the right side does not run
  Calls := 0;
  if l and Next(l) then WriteLn('no');
  if Next(l) or Next(l) then WriteLn('once ', Calls);

  Flip(l);
  WriteLn(l, ' ', Plain(l), ' ', Next(Plain(l)), ' ', Next(b));
  p := @l;
  p^ := False;
  WriteLn(l, ' ', Yes, ' ', Few[0], Few[1], Few[2], ' ', LongInt(Few[2]));
  FillChar(f, SizeOf(f), 0);
  f.B := True;
  f.C := f.B;
  f.D := f.C;
  WriteLn(f.A, ' ', f.B, ' ', f.C, ' ', f.D, ' ', Ord(f.D));
  WriteLn(High(LongBool), ' ', High(l));
  case Boolean(f.C) of
    True:  WriteLn('case True');
    False: WriteLn('case False');
  end;
end;

begin
  Test;
end.
