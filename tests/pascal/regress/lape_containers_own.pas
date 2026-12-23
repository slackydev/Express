// The names of the containers can be the script's own
{$mode lape}
type TMap = record x: Int32; end; THeap<T> = record q: T; end; 
var m: TMap; h: THeap<Int32>; b: TArrayBuffer<Int32>;
procedure TStringMap(a: Int32); begin WriteLn('mine ', a); end;
begin m.x := 1; h.q := 2; b.Add(3); WriteLn(m, h, b); TStringMap(4); end.
