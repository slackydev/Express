unit RegressMethods;{$mode objfpc} interface
type TM = procedure of object;
 TB = class procedure Sync(m: TM); overload; class procedure Sync(t: TB; m: TM); overload; end;
implementation
procedure TB.Sync(m: TM); begin m() end;
class procedure TB.Sync(t: TB; m: TM); begin m() end;
end.
