unit btimer;
{$mode objfpc}{$H+}
interface
function MarkTime: Double;
implementation
uses unix, baseunix, linux;
function MarkTime: Double;
var ts: timespec;
begin
  clock_gettime(CLOCK_MONOTONIC, @ts);
  Result := ts.tv_sec*1000.0 + ts.tv_nsec/1000000.0;
end;
end.
