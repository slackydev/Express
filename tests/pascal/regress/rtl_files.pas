// System: text and typed files, Reset, Eof, ReadLn, IOResult
{$mode objfpc}{$H+}{$zerobasedstrings off}
uses SysUtils;
type TR = record a: Integer; b: Double; end;
procedure Dump(var f: Text; n: Integer);
begin writeln(f, 'n=', n:4, ' ', 1.5:0:2); end;
var f: Text; tf: TextFile; g: file of TR; u: file; r: TR; s, t: string; i, j: Integer; d: Double; c: Char; buf: array[0..9] of Byte; n: Integer; b: file of Byte; q: Byte;
begin
  Assign(f, '/tmp/xpr_regress_f1.txt'); Rewrite(f); writeln(f, 'hello ', 42); write(f, 1, ' ', 2.5:0:1, ' x'); writeln(f); writeln(f, '7 8 9'); writeln(f, 'last'); Dump(f, 3); Close(f);
  Dump(Output, 9);
  AssignFile(tf, '/tmp/xpr_regress_f1.txt'); Reset(tf);
  readln(tf, s); writeln('[', s, ']'); read(tf, i, d, c); writeln(i, ' ', d:0:2, ' [', c, ']'); read(tf, c); writeln(c, EOLn(tf)); readln(tf);
  readln(tf, i, j); writeln(i, j, EOF(tf));
  while not EOF(tf) do begin readln(tf, t); writeln('<', t, '>'); end;
  CloseFile(tf);
  Append(f); writeln(f, 'more'); Close(f); Reset(f); i := 0; while not eof(f) do begin readln(f); Inc(i); end; Close(f); writeln(i);
  Assign(g, '/tmp/xpr_regress_f1.dat'); Rewrite(g); for i := 1 to 4 do begin r.a := i; r.b := i / 2; write(g, r); end; writeln(FileSize(g), ' ', FilePos(g));
  Seek(g, 2); read(g, r); writeln(r.a, ' ', r.b:0:2, ' ', EOF(g)); read(g, r); writeln(EOF(g)); Close(g);
  Assign(u, '/tmp/xpr_regress_f1.dat'); Reset(u, 1); writeln(FileSize(u) = 4 * SizeOf(TR)); BlockRead(u, buf, 4, n); writeln(n, ' ', buf[0]); Close(u);
  Assign(b, '/tmp/xpr_regress_f1.b'); Rewrite(b); q := 5; write(b, q); q := 6; write(b, q); Close(b); Reset(b); while not eof(b) do begin read(b, q); write(q, ' '); end; writeln; Close(b);
  Erase(f); Erase(b);
  {$I-} Reset(f); {$I+} writeln(IOResult, ' ', IOResult);
  try Reset(f); writeln('no'); except on e: EInOutError do writeln('E ', e.ErrorCode); end;
  try {$I-} s := ''; write(f, 'x'); {$I+} i := IOResult; writeln(i); except writeln('bad'); end;
  {$I-} MkDir('/tmp/xpr_regress_f1d'); writeln(IOResult); RmDir('/tmp/xpr_regress_f1d'); writeln(IOResult); RmDir('/tmp/xpr_regress_f1d'); writeln(IOResult <> 0); {$I+}
  writeln(HexStr(48879, 6), ' ', OctStr(8, 3), ' ', BinStr(5, 4), ' ', Odd(3), Odd(4), ' ', Lo($1234), ' ', Hi(Word($1234)));
  writeln(PopCnt(Byte(7)), ' ', BsfDWord(8), ' ', BsrDWord(9), ' ', BsrDWord(0), ' ', RolDWord($80000001), ' ', RorByte(1), ' ', SwapEndian(Integer(1)), ' ', BEtoN(Word(1)), ' ', RolQWord(1, 63));
  buf[0] := 1; buf[1] := 9; writeln(IndexByte(buf, 10, 9), ' ', IndexByte(buf, 10, 77), ' ', CompareByte(buf, buf, 5));
  SetString(s, PChar('abcdef'), 3); writeln(s); FillWord(buf, 2, 258); writeln(buf[0], buf[1]); writeln(ParamCount);
end.
