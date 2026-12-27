program inherited_over_global;
// a method that a class inherits goes before a routine outside the class, also
// without parentheses: Hi is a routine of the System unit too
{$mode objfpc}{$H+}{$zerobasedstrings off}
uses SysUtils;
type
  TBase = class
    Count: Int64;
    function Hi: Int64;
    function Now: string;
    function Outer(k: LongInt): LongInt;
  end;
  TMiddle = class(TBase)
  end;
  TLast = class(TMiddle)
    procedure Show;
  end;

function Outer(k: LongInt): LongInt; begin Result := -k; end;

function TBase.Hi: Int64;   begin Result := Count - 1; end;
function TBase.Now: string; begin Result := 'now'; end;
function TBase.Outer(k: LongInt): LongInt; begin Result := k * 2; end;

procedure TLast.Show;
var x: Int64;
begin
  x := Hi + 1;
  WriteLn(x, ' ', Hi, ' ', Hi(), ' ', IntToStr(Hi), ' ', Now, ' ', Length(Now), ' ', Outer(4), ' ', Self.Hi);
  if Hi > 3 then WriteLn('more');
end;


var
  b: TLast;
begin
  b := TLast.Create;
  b.Count := 5;
  b.Show;
  WriteLn(Hi(Word($0102)), ' ', Outer(4));
  b.Free;
end.
