// Directives inside statements; Lape-only switches are accepted
{$assertions on}
{$autoinvoke off}
{$scopedenums on}
var i: Int32;
begin
  i := 1;
  {$R-}
  if i = 1 then
    WriteLn({$hints off} i);
  Assert(i = 1);
end.
