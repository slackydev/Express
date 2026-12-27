// array bounds worked out from constants
program fq;{$mode objfpc}{$H+}
const K = 10;
type A = array[0..MaxInt-1] of Byte; B = array[0..K-1] of Byte; C = array[0..2147483646] of Byte; E=array[0..2147483647 div 4 -1] of LongInt;
begin WriteLn(SizeOf(A),' ',SizeOf(B),' ',SizeOf(C),' ', SizeOf(E), ' ', MaxInt);
WriteLn(High(A),' ',High(E)); end.
