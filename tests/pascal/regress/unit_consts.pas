// constants of another unit as bounds of arrays, subranges and sets
program cuv;{$mode objfpc} uses RegressConsts;
const A: array[0..N-1] of Integer = (1,2,3,4,5); B: array[1..2,0..N-4] of string=(('a','b'),('c','d'));
type R=record x: array[0..SizeOf(Pointer)-1] of Byte; y: Byte end; S=1..N; Q=set of 0..N; Z=string[N];
  E2=RegressConsts.b..High(TE); QE=set of E2; T3=array[S] of Char; P3=^T3; T4=array[0..Ord(RegressConsts.c)] of string; T5=array[1..N] of T4; TF=function(x: S): T3;
var s1: S; qq: Q; e: E2; zz: qe; t: T3; k: P3; f: T5; i,j: Integer; bs: array[0..N div 2, 1..M] of Boolean;
procedure P; const L=N+1; var v: array[0..L] of Word; begin writeln(sizeof(v),high(v)) end;
begin writeln(sizeof(a),' ', a[4], b[2,1],' ', sizeof(r),' ', high(s)); P;
for s1:=low(s) to high(S) do write(s1);
qq := [1..N]; Exclude(qq, 3); for s1 in qq do Write(s1); 
for e in E2 do Write(Ord(e)); zz:=[RegressConsts.c]; Writeln(RegressConsts.c in zz, sizeof(t), low(t), high(t));
k:=@t; t[5]:='x'; Writeln(k^[5]); for i:=1 to N do for j:=0 to 2 do f[i][j]:=Chr(65+i+j); for i:=1 to N do Write(f[i][2]);
Writeln(SizeOf(bs),' ',high(bs),' ',low(bs[0]),' ', High(f[1]));
end.
