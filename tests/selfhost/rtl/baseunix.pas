unit BaseUnix;
{$zerobasedstrings off}
// Stand-in for FPC's BaseUnix: what Express's own source uses.
interface

type
  TTimeVal = record
    tv_sec, tv_usec: Int64;
  end;
  PTimeVal = ^TTimeVal;
  TTimeZone = record
    tz_minuteswest, tz_dsttime: Int32;
  end;
  PTimeZone = ^TTimeZone;

function fpGetTimeOfDay(tp: PTimeVal; tzp: PTimeZone): Int32;

implementation

function fpGetTimeOfDay(tp: PTimeVal; tzp: PTimeZone): Int32;
begin
  tp^.tv_sec := 0;
  tp^.tv_usec := 0;
  Result := 0;
end;

end.
