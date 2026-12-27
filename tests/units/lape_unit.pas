unit lape_unit;
{$mode lape}
interface
type
  TLapeNums = array of Int32;
  PLapeNum  = ^Int32;

function LapeThird(p: PLapeNum): Int32;
function LapeSecond(const a: array of PLapeNum): Int32;

implementation

// Lape: p[2]^ is the item two after p^
function LapeThird(p: PLapeNum): Int32;
begin
  Result := p[2]^;
end;

// but of an array, it is what the pointer in it points at
function LapeSecond(const a: array of PLapeNum): Int32;
begin
  Result := a[1]^;
end;

end.
