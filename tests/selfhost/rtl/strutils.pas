unit StrUtils;
{$zerobasedstrings off}
interface
uses SysUtils;

function AnsiProperCase(const S: string; const WordDelims: TSysCharSet): string;

implementation

function AnsiProperCase(const S: string; const WordDelims: TSysCharSet): string;
begin
  // Express's Capitalize splits on spaces only
  Result := Capitalize(S);
end;

end.
