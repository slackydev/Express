// Classes: file and memory streams
{$mode objfpc}{$H+}
uses SysUtils, Classes;
var F: TFileStream; i, k: Integer; M: TMemoryStream;
begin
 M := TMemoryStream.Create;
 for k := 1 to 4 do begin
{1} M.WriteDWord(9); 
{2} M.WriteAnsiString('hey');
{3} M.Position := 0; WriteLn(M.Read(i, 4));
{4}  M.WriteByte(7);
{5} M.SaveToFile('/tmp/xpr_regress_c3.bin');
{6} M.LoadFromFile('/tmp/xpr_regress_c3.bin');
{7}  WriteLn(M.Size, ' ', M.Position);
  F := TFileStream.Create('/tmp/xpr_regress_c5.bin', fmCreate); F.Write(i, 4); F.Seek(6, soBeginning); WriteLn(F.Size, ' ', F.Position, ' ', F.FileName);
  F.Free;
  F := TFileStream.Create('/tmp/xpr_regress_c5.bin', fmOpenRead or fmShareDenyNone); F.Free;
 end;
end.
