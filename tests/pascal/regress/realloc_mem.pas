// GetMem, ReallocMem, FreeMem
var p: PByte; q: Pointer; begin GetMem(p, 5); p[0] := 3; ReallocMem(p, 50); writeln(p[0]); FreeMem(p, 50); q := nil; ReAllocMem(q, 5); ReAllocMem(q, 0); writeln(q = nil); p := AllocMem(3); p := ReAllocMem(p, 9); writeln(p[1]); FreeMem(p); end.
