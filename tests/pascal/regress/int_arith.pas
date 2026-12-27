program int_arith;
// Every integer operator on every pair of integer types, as FPC has it on a
// 64-bit system: the value, and what an Int64, a LongWord and a SmallInt keep of it
{$mode objfpc}{$Q-}{$R-}
type
  generic TPair<A, B> = class
    procedure Test(x: A; y: B);
    procedure Run(const Name: string; x1, x2: A; y1, y2: B);
  end;

var
  Sum: QWord;

procedure Add(v: Int64);
begin
  Sum := (Sum xor QWord(v)) * 1099511628211;
end;

procedure Truth(v: Boolean);  begin Add(Ord(v)); end;

procedure TPair.Test(x: A; y: B);
var
  r: Int64;
  w: LongWord;
  s: SmallInt;
begin
  Add(x + y); r := x + y; w := x + y; s := x + y; Add(r); Add(w); Add(s);
  Add(x - y); r := x - y; w := x - y; s := x - y; Add(r); Add(w); Add(s);
  Add(x * y); r := x * y; w := x * y; s := x * y; Add(r); Add(w); Add(s);
  Add(x div y); r := x div y; w := x div y; s := x div y; Add(r); Add(w); Add(s);
  Add(x mod y); r := x mod y; w := x mod y; s := x mod y; Add(r); Add(w); Add(s);
  Add(x and y); r := x and y; w := x and y; s := x and y; Add(r); Add(w); Add(s);
  Add(x or y); r := x or y; w := x or y; s := x or y; Add(r); Add(w); Add(s);
  Add(x xor y); r := x xor y; w := x xor y; s := x xor y; Add(r); Add(w); Add(s);
  Add(x shl (y and 15)); r := x shl (y and 15); w := x shl (y and 15); s := x shl (y and 15); Add(r); Add(w); Add(s);
  Add(x shr (y and 15)); r := x shr (y and 15); w := x shr (y and 15); s := x shr (y and 15); Add(r); Add(w); Add(s);
  r := (x + y) * 3 - x; w := (x + y) * 3 - x; Add(r); Add(w);
  Add(not x); Add(-x);
  Truth(x = y); Truth(x < y); Truth(x >= y);
end;

procedure TPair.Run(const Name: string; x1, x2: A; y1, y2: B);
begin
  Sum := 0;
  Test(x1, y1);
  Test(x1, y2);
  Test(x2, y1);
  Test(x2, y2);
  WriteLn(Name, ' ', Sum);
end;

type
  T1 = specialize TPair<ShortInt, ShortInt>;
  T2 = specialize TPair<ShortInt, Byte>;
  T3 = specialize TPair<ShortInt, SmallInt>;
  T4 = specialize TPair<ShortInt, Word>;
  T5 = specialize TPair<ShortInt, LongInt>;
  T6 = specialize TPair<ShortInt, LongWord>;
  T7 = specialize TPair<ShortInt, Int64>;
  T8 = specialize TPair<ShortInt, QWord>;
  T9 = specialize TPair<Byte, ShortInt>;
  T10 = specialize TPair<Byte, Byte>;
  T11 = specialize TPair<Byte, SmallInt>;
  T12 = specialize TPair<Byte, Word>;
  T13 = specialize TPair<Byte, LongInt>;
  T14 = specialize TPair<Byte, LongWord>;
  T15 = specialize TPair<Byte, Int64>;
  T16 = specialize TPair<Byte, QWord>;
  T17 = specialize TPair<SmallInt, ShortInt>;
  T18 = specialize TPair<SmallInt, Byte>;
  T19 = specialize TPair<SmallInt, SmallInt>;
  T20 = specialize TPair<SmallInt, Word>;
  T21 = specialize TPair<SmallInt, LongInt>;
  T22 = specialize TPair<SmallInt, LongWord>;
  T23 = specialize TPair<SmallInt, Int64>;
  T24 = specialize TPair<SmallInt, QWord>;
  T25 = specialize TPair<Word, ShortInt>;
  T26 = specialize TPair<Word, Byte>;
  T27 = specialize TPair<Word, SmallInt>;
  T28 = specialize TPair<Word, Word>;
  T29 = specialize TPair<Word, LongInt>;
  T30 = specialize TPair<Word, LongWord>;
  T31 = specialize TPair<Word, Int64>;
  T32 = specialize TPair<Word, QWord>;
  T33 = specialize TPair<LongInt, ShortInt>;
  T34 = specialize TPair<LongInt, Byte>;
  T35 = specialize TPair<LongInt, SmallInt>;
  T36 = specialize TPair<LongInt, Word>;
  T37 = specialize TPair<LongInt, LongInt>;
  T38 = specialize TPair<LongInt, LongWord>;
  T39 = specialize TPair<LongInt, Int64>;
  T40 = specialize TPair<LongInt, QWord>;
  T41 = specialize TPair<LongWord, ShortInt>;
  T42 = specialize TPair<LongWord, Byte>;
  T43 = specialize TPair<LongWord, SmallInt>;
  T44 = specialize TPair<LongWord, Word>;
  T45 = specialize TPair<LongWord, LongInt>;
  T46 = specialize TPair<LongWord, LongWord>;
  T47 = specialize TPair<LongWord, Int64>;
  T48 = specialize TPair<LongWord, QWord>;
  T49 = specialize TPair<Int64, ShortInt>;
  T50 = specialize TPair<Int64, Byte>;
  T51 = specialize TPair<Int64, SmallInt>;
  T52 = specialize TPair<Int64, Word>;
  T53 = specialize TPair<Int64, LongInt>;
  T54 = specialize TPair<Int64, LongWord>;
  T55 = specialize TPair<Int64, Int64>;
  T56 = specialize TPair<Int64, QWord>;
  T57 = specialize TPair<QWord, ShortInt>;
  T58 = specialize TPair<QWord, Byte>;
  T59 = specialize TPair<QWord, SmallInt>;
  T60 = specialize TPair<QWord, Word>;
  T61 = specialize TPair<QWord, LongInt>;
  T62 = specialize TPair<QWord, LongWord>;
  T63 = specialize TPair<QWord, Int64>;
  T64 = specialize TPair<QWord, QWord>;

begin
  with T1.Create do begin Run('ShortInt ShortInt', -128, -3, -128, -3); Free; end;
  with T2.Create do begin Run('ShortInt Byte', -128, -3, 200, 7); Free; end;
  with T3.Create do begin Run('ShortInt SmallInt', -128, -3, -30000, 9); Free; end;
  with T4.Create do begin Run('ShortInt Word', -128, -3, 65000, 3); Free; end;
  with T5.Create do begin Run('ShortInt LongInt', -128, -3, -2147483648, -5); Free; end;
  with T6.Create do begin Run('ShortInt LongWord', -128, -3, 4294967295, 2147483648); Free; end;
  with T7.Create do begin Run('ShortInt Int64', -128, -3, -9000000000, 12); Free; end;
  with T8.Create do begin Run('ShortInt QWord', -128, -3, 9000000000, 17); Free; end;
  with T9.Create do begin Run('Byte ShortInt', 200, 7, -128, -3); Free; end;
  with T10.Create do begin Run('Byte Byte', 200, 7, 200, 7); Free; end;
  with T11.Create do begin Run('Byte SmallInt', 200, 7, -30000, 9); Free; end;
  with T12.Create do begin Run('Byte Word', 200, 7, 65000, 3); Free; end;
  with T13.Create do begin Run('Byte LongInt', 200, 7, -2147483648, -5); Free; end;
  with T14.Create do begin Run('Byte LongWord', 200, 7, 4294967295, 2147483648); Free; end;
  with T15.Create do begin Run('Byte Int64', 200, 7, -9000000000, 12); Free; end;
  with T16.Create do begin Run('Byte QWord', 200, 7, 9000000000, 17); Free; end;
  with T17.Create do begin Run('SmallInt ShortInt', -30000, 9, -128, -3); Free; end;
  with T18.Create do begin Run('SmallInt Byte', -30000, 9, 200, 7); Free; end;
  with T19.Create do begin Run('SmallInt SmallInt', -30000, 9, -30000, 9); Free; end;
  with T20.Create do begin Run('SmallInt Word', -30000, 9, 65000, 3); Free; end;
  with T21.Create do begin Run('SmallInt LongInt', -30000, 9, -2147483648, -5); Free; end;
  with T22.Create do begin Run('SmallInt LongWord', -30000, 9, 4294967295, 2147483648); Free; end;
  with T23.Create do begin Run('SmallInt Int64', -30000, 9, -9000000000, 12); Free; end;
  with T24.Create do begin Run('SmallInt QWord', -30000, 9, 9000000000, 17); Free; end;
  with T25.Create do begin Run('Word ShortInt', 65000, 3, -128, -3); Free; end;
  with T26.Create do begin Run('Word Byte', 65000, 3, 200, 7); Free; end;
  with T27.Create do begin Run('Word SmallInt', 65000, 3, -30000, 9); Free; end;
  with T28.Create do begin Run('Word Word', 65000, 3, 65000, 3); Free; end;
  with T29.Create do begin Run('Word LongInt', 65000, 3, -2147483648, -5); Free; end;
  with T30.Create do begin Run('Word LongWord', 65000, 3, 4294967295, 2147483648); Free; end;
  with T31.Create do begin Run('Word Int64', 65000, 3, -9000000000, 12); Free; end;
  with T32.Create do begin Run('Word QWord', 65000, 3, 9000000000, 17); Free; end;
  with T33.Create do begin Run('LongInt ShortInt', -2147483648, -5, -128, -3); Free; end;
  with T34.Create do begin Run('LongInt Byte', -2147483648, -5, 200, 7); Free; end;
  with T35.Create do begin Run('LongInt SmallInt', -2147483648, -5, -30000, 9); Free; end;
  with T36.Create do begin Run('LongInt Word', -2147483648, -5, 65000, 3); Free; end;
  with T37.Create do begin Run('LongInt LongInt', -2147483648, -5, -2147483648, -5); Free; end;
  with T38.Create do begin Run('LongInt LongWord', -2147483648, -5, 4294967295, 2147483648); Free; end;
  with T39.Create do begin Run('LongInt Int64', -2147483648, -5, -9000000000, 12); Free; end;
  with T40.Create do begin Run('LongInt QWord', -2147483648, -5, 9000000000, 17); Free; end;
  with T41.Create do begin Run('LongWord ShortInt', 4294967295, 2147483648, -128, -3); Free; end;
  with T42.Create do begin Run('LongWord Byte', 4294967295, 2147483648, 200, 7); Free; end;
  with T43.Create do begin Run('LongWord SmallInt', 4294967295, 2147483648, -30000, 9); Free; end;
  with T44.Create do begin Run('LongWord Word', 4294967295, 2147483648, 65000, 3); Free; end;
  with T45.Create do begin Run('LongWord LongInt', 4294967295, 2147483648, -2147483648, -5); Free; end;
  with T46.Create do begin Run('LongWord LongWord', 4294967295, 2147483648, 4294967295, 2147483648); Free; end;
  with T47.Create do begin Run('LongWord Int64', 4294967295, 2147483648, -9000000000, 12); Free; end;
  with T48.Create do begin Run('LongWord QWord', 4294967295, 2147483648, 9000000000, 17); Free; end;
  with T49.Create do begin Run('Int64 ShortInt', -9000000000, 12, -128, -3); Free; end;
  with T50.Create do begin Run('Int64 Byte', -9000000000, 12, 200, 7); Free; end;
  with T51.Create do begin Run('Int64 SmallInt', -9000000000, 12, -30000, 9); Free; end;
  with T52.Create do begin Run('Int64 Word', -9000000000, 12, 65000, 3); Free; end;
  with T53.Create do begin Run('Int64 LongInt', -9000000000, 12, -2147483648, -5); Free; end;
  with T54.Create do begin Run('Int64 LongWord', -9000000000, 12, 4294967295, 2147483648); Free; end;
  with T55.Create do begin Run('Int64 Int64', -9000000000, 12, -9000000000, 12); Free; end;
  with T56.Create do begin Run('Int64 QWord', -9000000000, 12, 9000000000, 17); Free; end;
  with T57.Create do begin Run('QWord ShortInt', 9000000000, 17, -128, -3); Free; end;
  with T58.Create do begin Run('QWord Byte', 9000000000, 17, 200, 7); Free; end;
  with T59.Create do begin Run('QWord SmallInt', 9000000000, 17, -30000, 9); Free; end;
  with T60.Create do begin Run('QWord Word', 9000000000, 17, 65000, 3); Free; end;
  with T61.Create do begin Run('QWord LongInt', 9000000000, 17, -2147483648, -5); Free; end;
  with T62.Create do begin Run('QWord LongWord', 9000000000, 17, 4294967295, 2147483648); Free; end;
  with T63.Create do begin Run('QWord Int64', 9000000000, 17, -9000000000, 12); Free; end;
  with T64.Create do begin Run('QWord QWord', 9000000000, 17, 9000000000, 17); Free; end;
end.
