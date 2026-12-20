// uses: a used unit's names are both `Unit.Name` and `Name`; the program's
// own names hide them, a later unit hides an earlier one, and the qualified
// name always reaches the unit's own
program QualifiedUses;
uses RegressQualA, RegressQualB;

function Who: string;
begin
  Result := 'main';
end;

var
  P: RegressQualA.TPoint;
  Q: TPoint;
begin
  WriteLn(Who, ' ', RegressQualA.Who, ' ', RegressQualB.Who);
  WriteLn(Tag, ' / ', RegressQualA.Tag, ' / ', RegressQualB.Tag);
  RegressQualA.Tag := 'changed';
  WriteLn(RegressQualA.Tag);
  P := RegressQualA.Origin();
  Q := Origin();
  WriteLn(P.X + Q.Y);
  WriteLn(Both());
end.
