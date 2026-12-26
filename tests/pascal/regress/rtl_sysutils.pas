// SysUtils: numbers, dates and strings as text and back, Format, FormatFloat
program s1;
{$mode objfpc}{$H+}
uses SysUtils;
var i: Integer; f: Double; q: Int64; b: Boolean; s: string; c: Currency; e: Extended;
procedure T(const n, v: string); begin WriteLn(n, ' [', v, ']'); end;
procedure T(const n: string; v: Integer); begin WriteLn(n, ' ', v); end;
procedure T(const n: string; v: Boolean); begin WriteLn(n, ' ', v); end;
begin
  T('upper', UpperCase('aBc é1')); T('lower', LowerCase('ABc 1')); T('ansiup', AnsiUpperCase('abC')); T('ansilo', AnsiLowerCase('ABC'));
  T('trim', Trim('  a b '#9#10)); T('triml', TrimLeft('  a ')); T('trimr', TrimRight('  a '));
  T('cs', CompareStr('a','b')); T('cs2', CompareStr('abc','ab')); T('ct', CompareText('ABC','abd')); T('same', SameText('AbC','aBc'));
  T('samestr', SameStr('AbC','aBc')); T('acs', AnsiCompareStr('a','B') > 0); T('act', AnsiCompareText('a','B') < 0);
  T('its', IntToStr(-12)); T('its64', IntToStr(Low(Int64))); T('itsu', IntToStr(High(QWord))); T('uits', UIntToStr(High(QWord)));
  T('hex', IntToHex(255, 4)); T('hexn', IntToHex(-1, 4)); T('hex64', IntToHex(Int64(-1), 4)); T('hexd', IntToHex(255));
  T('sti', StrToInt('$ff')); T('sti2', StrToInt(' 12')); T('stib', StrToInt('%101')); T('stio', StrToInt('&17')); T('stix', StrToInt('0x1F'));
  T('stid', StrToIntDef('abc', 7)); T('try', TryStrToInt('99999999999', i)); T('try64', TryStrToInt64('99999999999', q)); WriteLn(q);
  try StrToInt('12a'); except on ex: Exception do T(ex.ClassName, ex.Message); end;
  try StrToFloat('x1'); except on ex: Exception do T(ex.ClassName, ex.Message); end;
  try StrToBool('x1'); except on ex: Exception do T(ex.ClassName, ex.Message); end;
  try StrToInt64(''); except on ex: Exception do T(ex.ClassName, ex.Message); end;
  T('fts', FloatToStr(1.5)); T('fts2', FloatToStr(0.1)); T('fts3', FloatToStr(1e20)); T('fts4', FloatToStr(1e-7)); T('fts5', FloatToStr(123456789012345678.0)); T('fts6', FloatToStr(-0.0)); T('fts7', FloatToStr(1/3.0)); T('fts8', FloatToStr(100000));
  T('ftsf1', FloatToStrF(1234.5678, ffFixed, 15, 2)); T('ftsf2', FloatToStrF(1234.5678, ffNumber, 15, 2)); T('ftsf3', FloatToStrF(1234.5678, ffExponent, 5, 2)); T('ftsf4', FloatToStrF(1234.5678, ffGeneral, 5, 2)); T('ftsf5', FloatToStrF(1234.5678, ffCurrency, 15, 2)); T('ftsf6', FloatToStrF(-0.004, ffFixed, 15, 2));
  T('ftsf7', FloatToStrF(1234567.891, ffNumber, 15, 0));
  T('stf', FloatToStr(StrToFloat('1.25e2'))); T('stfd', FloatToStr(StrToFloatDef('zz', 2.5))); T('tsf', TryStrToFloat('1,5', f)); T('tsf2', TryStrToFloat('  -1.5', f)); WriteLn(f:0:3);
  T('bts', BoolToStr(True)); T('bts2', BoolToStr(False)); T('btsT', BoolToStr(True, True)); T('btsF', BoolToStr(False, 'y', 'n')); T('stb', StrToBool('true')); T('stb2', StrToBool('0')); T('stbd', StrToBoolDef('q', True));
  T('ff1', FormatFloat('0.00', 1.005)); T('ff2', FormatFloat('#,##0.00', 1234567.891)); T('ff3', FormatFloat('0.###', 1.5)); T('ff4', FormatFloat('#.##', 0)); T('ff5', FormatFloat('0.00E+00', 12345.678)); T('ff6', FormatFloat('0;(0);zero', -5)); T('ff7', FormatFloat('0;(0);zero', 0)); T('ff8', FormatFloat('000.0', 1.25)); T('ff9', FormatFloat('0.0"x"', 2)); T('ff10', FormatFloat('$0', 7.6));T('ff11', FormatFloat('', 7.6));
  T('sr', StringReplace('aAbbA','a','x',[rfReplaceAll])); T('sr2', StringReplace('aAbbA','a','xy',[rfReplaceAll,rfIgnoreCase])); T('sr3', StringReplace('aAbbA','A','',[]));
  T('qs', QuotedStr('it''s')); T('aqs', AnsiQuotedStr('a"b','"')); T('adq', AnsiDequotedStr('"a""b"','"'));
  T('isd', IsDelimiter(',;', 'a,b', 2)); T('ld', LastDelimiter('\/', 'a/b\c')); T('wrap', WrapText('the quick brown fox jumps', #10, [' '], 10));
  T('soc', StringOfChar('x', 3)); T('adj', AdjustLineBreaks('a'#13#10'b'#13'c'#10'd'));
  T('valid', IsValidIdent('a1_')); T('valid2', IsValidIdent('1a')); T('valid3', IsValidIdent('a.b', True)); 
  T('efn', ExtractFileName('/a/b.c/d.txt')); T('efp', ExtractFilePath('/a/b/d.txt')); T('efd', ExtractFileDir('/a/b/d.txt')); T('efd2', ExtractFileDir('/d')); T('efe', ExtractFileExt('/a.b/d')); T('efe2', ExtractFileExt('d.tar.gz')); T('cfe', ChangeFileExt('/a/d.txt','.x')); T('cfe2', ChangeFileExt('/a.b/d','.x'));
  T('efdr', ExtractFileDrive('/a/b')); T('erp', ExtractRelativePath('/a/b/c/','/a/d/e.txt')); T('efn2', ExpandFileName('/a/./b/../c')); T('incl', IncludeTrailingPathDelimiter('/a')); T('incl2', IncludeTrailingPathDelimiter('')); T('excl', ExcludeTrailingPathDelimiter('/a/')); T('excl2', ExcludeTrailingPathDelimiter('/')); T('ilp', IncludeLeadingPathDelimiter('a')); T('setd', SetDirSeparators('a\b/c')); T('concat', ConcatPaths(['a','/b/','c']));
  T('bp', ByteType('abc', 1) = mbSingleByte);
  T('c2s', CurrToStr(12.3456)); T('cf', CurrToStrF(1234.5, ffCurrency, 2)); c := StrToCurr('1.2345'); WriteLn(c:0:4);
  T('fmtset', DefaultFormatSettings.DecimalSeparator + DefaultFormatSettings.ThousandSeparator + DefaultFormatSettings.ShortDateFormat);
  T('uid', Length(GUIDToString(StringToGUID('{00000000-0000-0000-C000-000000000046}')))); T('gs', GUIDToString(StringToGUID('{00000000-0000-0000-C000-000000000046}')));
  T('sle', StrLen('abc')); T('spas', StrPas(PChar('abc'))); T('sc', StrComp('a','b')); T('sic', StrIComp('A','a')); T('spos', string(StrPos('hello','l'))); T('sscan', string(StrScan('hello','l'))); T('srscan', string(StrRScan('hello','l'))); T('sl', StrLIComp('ABx','aby',2));
  T('hlp', 'a,b;c'.Replace(',', '-')); T('hlp2', 'Hello'.Substring(1, 3)); T('hlp3', 'Hello'.IndexOf('l')); T('hlp4', 'Hello'.StartsWith('He')); T('hlp5', 'Hello'.PadLeft(8)+'|'); T('hlp6', ' x '.Trim); T('hlp7', 'Hello'.Contains('ell')); T('hlp8', Length('a,b,c'.Split([',']))); T('h9', string.Join('-', ['a','b'])); T('h10','Hello'.ToUpper); T('h11','Hello'.EndsWith('LO', True)); T('h12', 'Hello'.Insert(1,'zz')); T('h13','Hello'.Remove(2)); T('h14','Hello'.LastIndexOf('l')); T('h15','12'.ToInteger); T('h16', string.IsNullOrEmpty('')); T('h17','abc'.CompareTo('abd'));T('h18','ab'.Length);T('h19','abc'.Chars[1]);
  T('i1', (12).ToString); i := 255; T('i2', i.ToHexString); T('i3', i.ToHexString(6)); f := 1.5; T('d1', f.ToString);
end.
