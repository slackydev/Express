program hashmap; {$mode objfpc}{$H+}
uses SysUtils, btimer;
procedure main;
var cap,mask,n,i,key,h,found: Int64; keys,vals: array of Int64; t: Double;
begin
  cap := 1 shl 21; mask := cap-1; SetLength(keys,cap); SetLength(vals,cap);
  for i := 0 to cap-1 do keys[i] := -1;
  t := MarkTime; n := 1000000;
  for i := 0 to n-1 do begin
    key := (i*2654435761) and 268435455; h := ((key*40503) xor (key shr 7)) and mask;
    while (keys[h] <> -1) and (keys[h] <> key) do h := (h+1) and mask;
    keys[h] := key; vals[h] := vals[h] + i;
  end;
  found := 0;
  for i := 0 to 2*n-1 do begin
    key := (i*2654435761) and 268435455; h := ((key*40503) xor (key shr 7)) and mask;
    while (keys[h] <> -1) and (keys[h] <> key) do h := (h+1) and mask;
    if keys[h] = key then found += vals[h] and 7;
  end;
  WriteLn('ms ', MarkTime-t:0:3); WriteLn('chk ', found);
end;
begin main; end.
