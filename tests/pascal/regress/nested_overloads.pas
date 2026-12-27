// nested routines with overloads that use outer variables
program n; {$mode objfpc}
procedure D(code: PByte);
 var B: PByte; procedure W(const s: string); overload; begin writeln(code - B, s); end;
 procedure W(const s: string; const a: array of const); overload; begin W(s); end;
 procedure X; begin W('q'); W('z', [1]); end;
begin b := code; X; end; begin D(nil); end.
