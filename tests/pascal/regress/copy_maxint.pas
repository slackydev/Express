program copy_maxint;
{$zerobasedstrings off}
// MaxInt as a count: the end of it does not fit an Int where that is 32 bits
var
  s: string;
  a: array of Int32;
begin
  s := 'hello world';
  WriteLn(Copy(s, 3, MaxInt), '|', Copy(s, 1, MaxInt), '|', Copy(s, 50, MaxInt), '|', Copy(s, 3, 2));
  Delete(s, 3, MaxInt);
  WriteLn(s);
  SetLength(a, 5);
  Delete(a, 2, MaxInt);
  WriteLn(Length(a), ' ', Length(Copy(a, 1, MaxInt)));
end.
