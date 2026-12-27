// SysUtils and DateUtils: dates and times
{$mode objfpc}{$H+}
uses {$ifdef FPC}cwstring,{$endif} SysUtils, DateUtils;
var d, e, n: TDateTime; y, m, x, h, mi, s, z, w, dw: Word; i, j: Integer; fmt: TFormatSettings; L: Int64;
function T(d: TDateTime): string; begin Result := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', d); end;
procedure P(const pat, s: string); begin try writeln(T(ScanDateTime(pat, s))); except on e: Exception do writeln(e.ClassName, ' ', e.Message); end; end;
procedure Iso(const s: string); var d: TDateTime; b: Boolean; begin d := 0; b := TryISO8601ToDate(s, d); write(s, ' ', b); if b then write(' ', T(d)); writeln; end;
begin
  d := EncodeDateTime(2024, 2, 29, 13, 45, 30, 123); e := EncodeDateTime(2021, 12, 31, 23, 59, 59, 999); n := EncodeDate(1890, 5, 4) - 0.25;
  for i := 1 to 3 do begin
    writeln(T(d), ' ', YearOf(d), MonthOf(d), DayOf(d), ' ', HourOf(d), MinuteOf(d), SecondOf(d), MilliSecondOf(d), IsPM(d), IsInLeapYear(d));
    writeln(WeekOf(d), ' ', WeeksInYear(d), DaysInYear(d), DaysInMonth(d), ' ', DayOfTheWeek(d), DayOfTheYear(d), ' ', WeekOfTheMonth(d), NthDayOfWeek(d));
    writeln(T(StartOfTheYear(d)), T(EndOfTheYear(d)), T(StartOfTheMonth(d)), T(EndOfTheMonth(d)), T(StartOfTheWeek(d)), T(EndOfTheWeek(d)), T(StartOfTheDay(d)), T(EndOfTheDay(d)));
    writeln(HourOfTheYear(d), ' ', MinuteOfTheYear(d), ' ', SecondOfTheYear(d), ' ', MilliSecondOfTheYear(d), ' ', HourOfTheMonth(d), ' ', MinuteOfTheMonth(d), ' ', SecondOfTheMonth(d), ' ', MilliSecondOfTheMonth(d));
    writeln(HourOfTheWeek(d), ' ', MinuteOfTheWeek(d), ' ', SecondOfTheWeek(d), ' ', MilliSecondOfTheWeek(d), ' ', MinuteOfTheDay(d), ' ', SecondOfTheDay(d), ' ', MilliSecondOfTheDay(d), ' ', SecondOfTheHour(d), ' ', MilliSecondOfTheHour(d), ' ', MilliSecondOfTheMinute(d));
    writeln(T(IncYear(d)), T(IncYear(d,-3)), T(IncMonth(d,13)), T(IncWeek(d,2)), T(IncDay(d,-60)), T(IncHour(d,30)), T(IncMinute(d,-1000)), T(IncSecond(d,86400)), T(IncMilliSecond(d,-124)));
    DecodeDateWeek(d,y,w,dw); write(y,' ',w,' ',dw,' ',T(EncodeDateWeek(y,w,dw)),' '); DecodeDateMonthWeek(d,y,m,w,dw); write(y,' ',m,' ',w,' ',dw,' ',T(EncodeDateMonthWeek(y,m,w,dw)),' ');
    DecodeDateDay(d,y,w); write(y,' ',w,' ',T(EncodeDateDay(y,w)),' '); DecodeDayOfWeekInMonth(d,y,m,w,dw); writeln(y,' ',m,' ',w,' ',dw,' ',T(EncodeDayOfWeekInMonth(y,m,w,dw)));
    writeln(T(RecodeYear(d,2028)), T(RecodeMonth(d,1)), T(RecodeDay(d,5)), T(RecodeHour(d,0)), T(RecodeMinute(d,7)), T(RecodeSecond(d,8)), T(RecodeMilliSecond(d,9)), T(RecodeDate(d,2000,1,1)), T(RecodeTime(d,1,2,3,4)));
    writeln(DateTimeToUnix(d), ' ', T(UnixToDateTime(DateTimeToUnix(d))), ' ', DateTimeToMac(d), ' ', T(MacToDateTime(DateTimeToMac(d))), ' ', DateTimeToJulianDate(d):0:6, ' ', T(JulianDateToDateTime(DateTimeToJulianDate(d))), ' ', DateTimeToModifiedJulianDate(d):0:5);
    writeln(DateToISO8601(d), ' ', T(ISO8601ToDate(DateToISO8601(d))));
    if i < 3 then writeln(DateTimeToDosDateTime(d), ' ', T(DosDateTimeToDateTime(DateTimeToDosDateTime(d))));
    if i = 1 then d := e else d := n;
  end;
  d := EncodeDateTime(2024, 2, 29, 13, 45, 30, 123); e := EncodeDateTime(2021, 12, 31, 23, 59, 59, 999);
  writeln(YearsBetween(d,e), MonthsBetween(d,e), ' ', WeeksBetween(d,e), ' ', DaysBetween(d,e), ' ', HoursBetween(d,e), ' ', MinutesBetween(d,e), ' ', SecondsBetween(d,e), ' ', MilliSecondsBetween(d,e));
  writeln(YearSpan(d,e):0:6, ' ', MonthSpan(d,e):0:6, ' ', WeekSpan(d,e):0:6, ' ', DaySpan(d,e):0:6, ' ', HourSpan(d,e):0:4, ' ', MinuteSpan(d,e):0:3, ' ', SecondSpan(d,e):0:3, ' ', MilliSecondSpan(d,e):0:0);
  for i := 0 to 3 do begin PeriodBetween(EncodeDate(2020,1,31), IncDay(EncodeDate(2022,2,27), i*17), y, m, x); write(y,' ',m,' ',x,'; '); end;
  writeln(YearsBetween(EncodeDate(2020,3,1),EncodeDate(2022,3,1),True), MonthsBetween(EncodeDate(2020,3,31),EncodeDate(2022,3,1),True));
  writeln(WithinPastDays(d,e,700), WithinPastDays(d,e,800), WithinPastYears(d,e,2), WithinPastHours(d,d+0.1,2), WithinPastMilliseconds(d,d,0));
  writeln(CompareDateTime(d,e), CompareDate(d,d+0.1), CompareTime(d,e), SameDateTime(d,d), SameDate(d,d+0.1), SameTime(d,d+1), DateTimeInRange(d,e,d), DateTimeInRange(d,e,d,False), DateInRange(d,e,d), TimeInRange(d,0.5,0.7));
  writeln(IsValidDate(2023,2,29), IsValidTime(24,0,0,0), IsValidTime(23,60,0,0), IsValidDateTime(2024,2,29,1,1,1,1), IsValidDateDay(2023,366), IsValidDateWeek(2020,53,7), IsValidDateWeek(2021,53,1), IsValidDateMonthWeek(2020,1,6,1));
  for i := 1998 to 2032 do write(WeeksInAYear(i), DayOfTheWeek(EncodeDate(i,1,1)), ' '); writeln;
  for i := 1 to 5 do for j := 1 to 7 do if TryEncodeDateMonthWeek(2024,9,i,j,d) then write(T(d), ' '); writeln;
  for i := 1 to 5 do if TryEncodeDayOfWeekInMonth(2024,2,i,4,d) then write(T(d), ' '); writeln(PreviousDayOfWeek(1), PreviousDayOfWeek(5));
  writeln(T(StartOfAWeek(2024,1)), T(EndOfAWeek(2024,1)), T(StartOfAMonth(2024,2)), T(EndOfAMonth(2024,2)), T(StartOfADay(2024,60)), T(EndOfADay(2024,2,3)));
  try EncodeDateTime(2023,2,29,1,2,3,4); except on x: Exception do writeln(x.ClassName, x.Message); end;
  try RecodeMonth(d,13); except on x: Exception do writeln(x.Message); end;
  try EncodeDateWeek(2021,53,1); except on x: Exception do writeln(x.Message); end;
  try EncodeDateDay(2021,366); except on x: Exception do writeln(x.Message); end;
  try EncodeDateMonthWeek(2021,13,1,1); except on x: Exception do writeln(x.Message); end;
  try EncodeDayOfWeekInMonth(2021,2,5,1); except on x: Exception do writeln(x.Message); end;
  try EncodeTimeInterval(1,60,1,1); except on x: Exception do writeln(x.Message); end;
  try ISO8601ToDate('x'); except on x: Exception do writeln(x.Message); end;
  try PreviousDayOfWeek(9); except on x: Exception do writeln(x.Message); end;
  writeln(EncodeTimeInterval(100,2,3,4):0:8);
  Iso('2024-02-29T12:30:05Z'); Iso('2024-02-29T12:30:05.123+01:00'); Iso('20240229T123005'); Iso('2024-02-29 12:30-0530'); Iso('2024-02-30T12:30:05Z'); Iso('2024-02-29T12:30:05+02'); Iso('2024-02-29'); Iso(''); Iso('2024-02-29T25:30:05Z'); Iso('2024/02/29T12');
  P('yyyy-mm-dd hh:nn:ss','2024-02-29 12:30:05'); P('dd/mm/yy','29-02-24'); P('d mmm yyyy h:n am/pm','5 Mar 2021 3:07 PM'); P('hh:mm:ss.zzz','01:02:03.456'); P('dddd, d mmmm yyyy','Friday, 5 March 2021'); P('yyyy"T"mm?dd','2024T02x03'); P('yyyy-mm-dd','2024x'); P('yyyy-mm-dd','2024-1'); P('yyyy-mm-dd','abc'); P('mmm','Foo'); P('hhmm','0102'); P('a/p h','p 3'); P('c','29-2-24 01:02:03');P('ddddd t','29-2-24 01:02');P('hh:nn'#9'ss','01:02    03');P('h ampm','3 PM');
  writeln(T(UniversalTimeToLocal(d,60)), T(LocalTimeToUniversal(d,-90)), DaysPerYear[True], OneHour:0:6, Trunc(Today)=Trunc(Now), IsToday(Now), IsSameMonth(d,d+40), Tomorrow-Yesterday:0:1);
end.
