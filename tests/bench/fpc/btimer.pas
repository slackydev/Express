unit btimer;
{$mode objfpc}{$H+}
interface
function MarkTime: Double;
implementation
uses {$IFDEF WINDOWS}windows{$ELSE}unix, baseunix, linux{$ENDIF};
{$IFDEF WINDOWS}
function MarkTime: Double;
var c, f: Int64;
begin
  QueryPerformanceCounter(c);
  QueryPerformanceFrequency(f);
  Result := c / f * 1000.0;
end;
{$ELSE}
function MarkTime: Double;
var ts: timespec;
begin
  clock_gettime(CLOCK_MONOTONIC, @ts);
  Result := ts.tv_sec*1000.0 + ts.tv_nsec/1000000.0;
end;
{$ENDIF}
end.
