// StrUtils, the string side of SysUtils, and Types
{$mode objfpc}{$H+}
uses {$ifdef FPC}cwstring,{$endif} SysUtils, StrUtils, Types;
var s: string; i: Integer; n: SizeInt; a: TStringDynArray; m: SizeIntArray; b: array[0..9] of Char; h: array[0..20] of Char;
  p: PChar; r, q: TRect; pt: TPoint; o: TStringSearchOptions; pf: TPointF; rs: TRomanConversionStrictness;
const words = '  the quick, brown fox;jumps  ';
begin
  writeln(AnsiContainsText('Hello World','WORLD'), AnsiContainsText('a',''), AnsiStartsText('hE','Hello'), AnsiStartsText('','x'), AnsiEndsText('LD','World'), AnsiEndsText('longer','er'));
  writeln(AnsiReplaceText('abcABCabc','b','_'), AnsiReplaceStr('abcABCabc','b','_'), AnsiIndexText('B',['a','b']), AnsiIndexStr('B',['a','b']), AnsiMatchText('B',['a','b']), AnsiMatchStr('B',['a','b']));
  writeln(LeftStr('hello',2),'|',RightStr('hello',2),'|',RightStr('he',5),'|',MidStr('hello',2,3),'|',MidStr('hello',9,3),'|',LeftStr('abc',-1),'|');
  writeln(DupeString('ab',3), ReverseString('abc'), StuffString('hello',2,3,'XX'), StuffString('hello',9,3,'XX'), StuffString('hello',1,99,'XX'), IfThen(true,'a','b'), IfThen(false,'a'),'|');
  a := SplitString('a,b;;c', ',;'); for s in a do write('[',s,']'); writeln(Length(a), ' ', Length(SplitString('',',')), Length(SplitString(',',',')));
  writeln(NaturalCompareText('a2','a10'), NaturalCompareText('a10','a2'), NaturalCompareText('01','001'), NaturalCompareText('abc','ABC'), NaturalCompareText('a','ab'), NaturalCompareText('x 5','x 5'));
  writeln(PosEx('l','hello',4), PosEx('ll','hello'), PosEx('ll','hello',4), PosEx('l','hello',0), PosEx('','hello',1), PosEx('o','hello',99));
  writeln(RPos('l','hello'), RPos('ll','hello'), RPosEx('l','hello',3), RPosEx('ll','hello',3), RPosEx('ll','hello',4), RPos('x','hello'), NPos('l','hellol',3), NPos('l','hellol',4), NPos('aa','aaaa',2));
  writeln(PosSet(['l','o'],'hello'), PosSetEx(['h'],'hello',2), PosSet('eo','hello'));
  p := 'find The word, then the end';
  writeln(SearchBuf(p,27,0,0,'the',[soDown])-p, ' ', SearchBuf(p,27,0,0,'the',[soDown,soMatchCase])-p, ' ', SearchBuf(p,27,0,0,'the',[soDown,soMatchCase,soWholeWord])-p, ' ', SearchBuf(p,27,26,0,'the',[])-p, ' ', SearchBuf(p,27,6,3,'the')-p, ' ', SearchBuf(p,27,0,0,'zz',[soDown])=nil);
  writeln(FindMatchesBoyerMooreCaseSensitive('abcabcab','ab',m,true), Length(m), m[0], m[1], m[2]);
  writeln(StringReplace('aXbxc','x','--',[rfReplaceAll,rfIgnoreCase],i), i);
  writeln(StringsReplace('one two one',['one','two'],['1','2'],[rfReplaceAll]), '|', StringsReplace('one two one',['ONE','two'],['1','2'],[rfIgnoreCase]));
  writeln(IsEmptyStr('  ',[' ']), DelSpace(' a b '), '|', DelSpace1('a   b  c '), '|', DelChars('banana','a'), '|', Tab2Space('a'#9'b',3), '|', AddChar('*','ab',5), AddCharR('*','ab',5), PadLeft('ab',4), PadRight('ab',4), '|', PadCenter('abc',8), '|', PadCenter('ab',5), '|');
  s := '  xx  '; RemovePadChars(s,[' ']); writeln(s, '|');
  writeln(TrimLeftSet('--a-',['-']), TrimRightSet('--a-',['-']), TrimSet('--a-',['-']));
  s := 'key=value=2'; writeln(Copy2Symb(s,'='), Copy2SymbDel(s,'='), '|', s, '|', Copy2Space('ab cd'), Copy2Space('abcd'));
  writeln(AnsiProperCase('hello wORLD, it''s',StdWordDelims), WordCount(words,StdWordDelims), WordPosition(3,words,StdWordDelims), ExtractWord(4,words,StdWordDelims), '|', ExtractWord(9,words,StdWordDelims), '|');
  writeln(ExtractDelimited(2,'a,b,,d',[',']), '|', ExtractDelimited(3,'a,b,,d',[',']), '|', ExtractDelimited(4,'a,b,,d',[',']), IsWordPresent('fox',words,StdWordDelims), IsWordPresent('fo',words,StdWordDelims));
  n := 1; s := 'aa, bb,cc'; write(ExtractSubstr(s,n,[',',' ']), n); write(ExtractSubstr(s,n,[',',' ']), n); writeln(ExtractSubstr(s,n,[',',' ']), n);
  ExtractWordPos(2,words,StdWordDelims,i); writeln(i);
  writeln(FindPart('b?d','abcbod'), FindPart('zz','abc'), FindPart('bc','abc'), IsWild('hello.pas','*.pas',false), IsWild('hello.PAS','h?llo.*',true), IsWild('hello','h*z',false), IsWild('hello','H*',false), IsWild('ab','ab?',false), IsWild('abcabd','*ab?',false), IsWild('','*',false));
  writeln(XorString('k','abc')=XorString('k','abc'), XorEncode('key','Hello'), XorDecode('key',XorEncode('key','Hello')));
  b := 'Az09'; FillChar(h,SizeOf(h),0); BinToHex(b,h,4); writeln(PChar(@h[0]), HexToBin(h,b,5), HexToBin('4G',b,2));
  writeln(Numb2USA('1234567'), ' ', Numb2USA('123'), ' ', Hex2Dec('FF'), ' ', Hex2Dec('$10'), ' ', Hex2Dec64('FFFFFFFFFF'), ' ', Dec2Numb(255,4,16), Dec2Numb(0,3,2), Dec2Numb(5,1,2), ' ', Numb2Dec('ff',16), ' ', Numb2Dec('101',2));
  writeln(IntToBin(10,8), ' ', IntToBin(10,8,4), ' ', IntToBin(-1,40,8), ' ', IntToBin(Int64(-2),64), ' ', IntToBin(5,3,1));
  for i := 1 to 60 do write(IntToRoman(i), ' '); writeln(IntToRoman(1994), ' ', IntToRoman(3999));
  for rs := Low(rs) to High(rs) do begin
    for s in TStringDynArray.Create('MCMXCIV','IIII','MMMM','IC','VX','XLIX','ABC','','iv','IXI','XCX','CDC','CMC','XLX') do begin i := -7; write(TryRomanToInt(s,i,rs)); if TryRomanToInt(s,i,rs) then write(i); write(' '); end; writeln; end;
  try writeln(RomanToInt('Q')); except on e: Exception do writeln(e.ClassName, ' ', e.Message); end;
  writeln(RomanToIntDef('Q',5));
  for s in TStringDynArray.Create('Robert','Rupert','Ashcraft','Tymczak','Pfister','Honeyman','a','o''Hara','Jackson') do write(Soundex(s), ' ', Soundex(s,6), ' ', SoundexInt(s), ' ', DecodeSoundexInt(SoundexInt(s)), '; '); writeln;
  writeln(SoundexWord('Robert'), DecodeSoundexWord(SoundexWord('Robert')), SoundexSimilar('Robert','Rupert'), SoundexCompare('Robert','Alan'), SoundexProc('a','b'), AnsiResemblesText('Robert','Rupert'));
  try StringsReplace('a',['a'],[],[]); except on e: Exception do writeln(e.Message); end;
  r := Rect(1,2,11,22); writeln(r.Width, r.Height, r.CenterPoint.X, r.IsEmpty, PtInRect(r,Point(1,2)), PtInRect(r,Point(11,2)), r.Contains(Point(5,5)));
  q := Bounds(5,5,100,3); writeln(IntersectRect(r,r,q), r.Left,' ',r.Top,' ',r.Right,' ',r.Bottom); writeln(UnionRect(r,r,Rect(-1,-1,0,0)), r.Left,' ',r.Top,' ',r.Right,' ',r.Bottom);
  r.Offset(1,2); r.Inflate(1,1); r.Width := 7; writeln(r.Left,' ',r.Top,' ',r.Right,' ',r.Bottom, r.TopLeft = Point(-1,0), r <> q);
  r := TRect.Create(5,6,1,2); r.NormalizeRect; writeln(r.Left,r.Top,r.Right,r.Bottom); q := r.SplitRect(srRight, 1); writeln(q.Left,q.Top,q.Right,q.Bottom);
  pt := Point(3,4); writeln(pt.Distance(Point(0,0)):0:3, ' ', pt.Add(Point(1,1)).X, (pt - Point(1,1)).Y, (pt + pt).X, pt.IsZero, pt = Point(3,4)); pt.Offset(1,1); writeln(pt.x, pt.y, TPoint.PointInCircle(pt, Point(0,0), 6));
  pf := TPointF.Create(1.5,2.5); pf := pf + pf; writeln(pf.x:0:2, pf.Length:0:3, pf.Round.X, pf.Truncate.Y, (-pf).y:0:1);
  pt := TPoint.Create(7,8); writeln(pt.Subtract(TPoint.Zero).Y, Size(3,4).cx, Size(r).cy);
end.
