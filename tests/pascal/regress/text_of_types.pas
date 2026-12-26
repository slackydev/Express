// type names the RTL has too
{$mode lape}
type TB = type Pointer; THandle = type UInt64; function TB.N: String; begin Result := 'B'; end; var p: TB; h: THandle; function THandle.K: string; begin Result := 'k'; end; begin writeln(p.N); writeln(h.K); end.
