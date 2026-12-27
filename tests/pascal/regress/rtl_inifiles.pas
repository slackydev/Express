// IniFiles: TIniFile and TMemIniFile
program k2;
{$mode objfpc}{$H+}
uses SysUtils, Classes, IniFiles;
var F: TIniFile; M: TMemIniFile; L: TStringList; MS: TMemoryStream; i: Integer;
procedure Show; var i: Integer; begin for i := 0 to L.Count-1 do Write('{', L[i], '}'); WriteLn; end;
begin
  DeleteFile('/tmp/xpr_regress_k2.ini'); L := TStringList.Create;
  F := TIniFile.Create('/tmp/xpr_regress_k2.ini');
  F.WriteString('main', 'name', 'Express'); F.WriteInteger('main', 'n', -12); F.WriteBool('main', 'on', True); F.WriteFloat('nums', 'pi', 3.25); F.WriteInt64('nums', 'big', 9876543210); F.WriteString('main', 'q', '"quoted"');
  F.WriteDate('nums', 'd', EncodeDate(2020, 2, 3));
  F.Free;
  L.LoadFromFile('/tmp/xpr_regress_k2.ini'); Show; L.Insert(0, '; top'); L.Insert(3, '# x'); L.Insert(3, ';note'); L.Insert(4, 'junk line'); L.Add('hex=0x1F'); L.Add('hex2=$ff'); L.SaveToFile('/tmp/xpr_regress_k2.ini');
  F := TIniFile.Create('/tmp/xpr_regress_k2.ini');
  WriteLn(F.ReadString('MAIN', 'NAME', '?'), F.ReadInteger('main', 'n', 0), F.ReadBool('main', 'on', False), F.ReadFloat('nums', 'pi', 0):0:2, F.ReadInt64('nums', 'big', 0), F.ReadString('x', 'y', 'def'), F.ReadInteger('nums', 'hex', 0), F.ReadInteger('nums', 'hex2', 0), F.ReadString('main', 'q', ''));
  WriteLn(DateToStr(F.ReadDate('nums', 'd', 0)), F.SectionExists('nums'), F.SectionExists('no'), F.ValueExists('main', 'n'), F.ReadInteger('main', 'name', 7));
  F.ReadSections(L); Show; F.ReadSection('main', L); Show; F.ReadSectionValues('main', L); Show; F.ReadSectionRaw('main', L); Show;
  F.StripQuotes := True; WriteLn(F.ReadString('main', 'q', ''));
  F.DeleteKey('main', 'n'); F.EraseSection('nums'); F.Free;
  L.LoadFromFile('/tmp/xpr_regress_k2.ini'); Show;
  M := TMemIniFile.Create('/tmp/xpr_regress_k2.ini'); M.WriteString('new', 'k', 'v'); L.Clear; M.GetStrings(L); Show; M.Free; L.LoadFromFile('/tmp/xpr_regress_k2.ini'); WriteLn(L.Count);
  M := TMemIniFile.Create('/tmp/xpr_regress_k2.ini', [ifoCaseSensitive]); WriteLn(M.ReadString('MAIN', 'name', 'no')); M.WriteString('a', 'b', 'c'); M.UpdateFile; M.Free; L.LoadFromFile('/tmp/xpr_regress_k2.ini'); Show;
  F := TIniFile.Create('/tmp/xpr_regress_k2.ini'); MS := TMemoryStream.Create; for i := 0 to 20 do MS.WriteByte(i * 9); MS.Position := 0; F.WriteBinaryStream('bin', 's', MS); WriteLn(F.ReadString('bin', 's', '')); MS.Clear; WriteLn(F.ReadBinaryStream('bin', 's', MS), MS.Size, PByte(MS.Memory)[20]); F.Free;
end.
