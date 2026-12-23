{$mode lape}
{$scopedenums on}
// What Simba's own declarations and its test scripts need of {$mode lape}.
type
  TScoped = (A, B);
{$scopedenums off}
  TPlain  = (ea, eb, ec);
  TColor  = Int32;
  TP      = record X, Y: Int32; end;
  TPA     = array of TP;
  TQuad   = record A, B: record X, Y: Int32; end; end;
  TEvent  = record P: procedure; M: procedure of object; end;
  TOne    = function(A: Int32): Int32;
  TTwo    = function(A: Int32; var B: Int32): Int32;
var
  Events: array of TEvent;
  Reads: Int32;

operator * (L: String; R: Int32): String;
begin
  while R > 0 do begin Result += L; Dec(R); end;
end;

procedure Hi; begin WriteLn('hi'); end;

// a list with fewer items than the record has fields; nil for a method
procedure Add(Proc: procedure); overload; begin Events += [Proc]; end;
procedure AddM(Proc: procedure of object); begin Events += [nil, Proc]; end;
procedure Pass(Proc: procedure of object); begin AddM(@Proc); end;
procedure IsSet(Proc: procedure of object); begin WriteLn(Assigned(Proc)); end;

// @Match is the overload that the parameter takes
function Match(A: Int32): Int32; overload; begin Result := 1; end;
function Match(A: Int32; var B: Int32): Int32; overload; begin Result := 2; end;
procedure Bench(F: TOne; G: TTwo); var z: Int32; begin WriteLn(F(1), ' ', G(1, z)); end;
procedure Bench2(F: TTwo; G: TOne); var z: Int32; begin WriteLn(F(1, z), ' ', G(1)); end;

// a routine of the program with the name of a method of arrays
function Difference(N: Int32): TPA; begin Result := [[N, N]]; end;

// read for what the getter does
property TPA.First: TP; begin Inc(Reads); Result := Self[0]; end;

var
  Colors: array of TColor = [1, High(TColor), Low(TColor)];
  Plain: TPlain;
  Items: TPA;
  Quad: TQuad;
  Texts: array of String;
  Nums: array of Int32 = [1, 1, 2];
  Bytes, Same: array of Byte;
  p: ^Int32;
begin
  Add(@Hi); AddM(@Hi); Pass(@Hi);
  Events[0].P(); Events[1].M(); Events[2].M();
  WriteLn(Assigned(Events[0].M), ' ', Assigned(Events[1].P));
  IsSet(nil); IsSet(@Hi);
  Bench(@Match, @Match); Bench2(@Match, @Match);

  WriteLn(Colors);
  for Plain in TPlain do Write(Plain, ' ');
  WriteLn(SizeOf(TPlain));
  WriteLn(TScoped.B, ' ', ToStr(TScoped.A), ' ', ToStr(TScoped(7)), ' ', ToStr(eb));

  WriteLn('x' + ('a' * 5) + ('ab' * 2));

  Items := [[1, 1], [1, 1], [2, 2]];
  Items.First;
  WriteLn(Reads);
  WriteLn(Items.Difference([[2, 2]]), ' ', Items.SymDifference([[2, 2], [5, 5]]));
  WriteLn(Items.Equals([]), ' ', Items.Equals([[1, 1], [1, 1], [2, 2]]), ' ', Items.IndexOf([2, 2]));
  WriteLn(Nums.Difference([2]));
  WriteLn(Difference(3), ' ', Difference(3).Equals([[3, 3]]));

  Quad := [[1, 2], [3, 4]];
  WriteLn(Quad = [[1, 2], [3, 4]], ' ', Quad = [[1, 2], [3, 5]]);
  Texts := ['1', 'x']; WriteLn(Texts.Equals(['1', 'x']), ' ', Texts = []);

  p := @Nums[0]; WriteLn(p[2]^); p[2]^ := 9; WriteLn(Nums, ' ', p[2]);

  Bytes := [1, 2, 3]; Same := [1, 2, 4];
  WriteLn(CompareMem(Bytes[0], Same[0], 2), ' ', CompareMem(Bytes[0], Same[0], 3));

  try
    raise 'oops';
  except
    WriteLn(GetExceptionMessage());
  end;
  WriteLn(9223372036854775807, ' ', -9223372036854775808);
end.
