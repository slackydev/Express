// TypInfo: enums and sets by name
{$mode objfpc}{$H+}
uses SysUtils, TypInfo;
type TE = (eA, eB, eCee); TS = set of TE; TF = (fA, fB, fC); TFS = set of TF;
var p: PTypeInfo; s: TFS; i: Integer;
begin
  p := TypeInfo(TE); WriteLn(p^.Kind = tkEnumeration, ' ', p^.Name, ' ', GetEnumName(TypeInfo(TF), 1), GetEnumName(TypeInfo(TF), Ord(fC)));
  WriteLn(GetEnumValue(TypeInfo(TF), 'FB'), GetEnumValue(TypeInfo(TF), 'zz'), GetTypeData(TypeInfo(TF))^.MaxValue, GetTypeData(TypeInfo(TF))^.MinValue);
  s := [fA, fC]; WriteLn(SetToString(PTypeInfo(TypeInfo(TFS)), 5, True), SetToString(PTypeInfo(TypeInfo(TFS)), 2, False), StringToSet(PTypeInfo(TypeInfo(TFS)), '[fA,fC]'));
  WriteLn(GetEnumName(TypeInfo(Boolean), 1), PTypeInfo(TypeInfo(Integer))^.Kind = tkInteger, PTypeInfo(TypeInfo(string))^.Kind = tkAString, PTypeInfo(TypeInfo(TObject))^.Name, PTypeInfo(TypeInfo(Double))^.Kind = tkFloat, PTypeInfo(TypeInfo(TFS))^.Kind = tkSet);
  WriteLn(GetTypeData(TypeInfo(Byte))^.MaxValue, ' ', GetTypeData(TypeInfo(SmallInt))^.MinValue, ' ', GetTypeData(TypeInfo(Word))^.OrdType = otUWord, GetEnumNameCount(TypeInfo(TF)));
  try StringToSet(PTypeInfo(TypeInfo(TFS)), '[fA,oops]'); except on E: Exception do WriteLn(E.ClassName, ' ', E.Message); end;
  for i := 0 to 2 do Write(GetEnumName(TypeInfo(TF), i), ' '); WriteLn;
end.
