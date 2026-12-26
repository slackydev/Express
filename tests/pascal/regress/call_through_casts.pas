// calls through casts, with addresses and text as arguments
{$mode objfpc}{$H+}
type TArr = array[0..9] of Pointer; PArr = ^TArr; TP = procedure(p: PArr); TQ = procedure(p: PInteger; s: PChar);
  TR = record F: TQ; end; TM = class M: TQ; procedure Go; end;
var B: array of Byte; P: Pointer; r: TR; x: LongWord; m: TM;
procedure W(p: PArr); begin writeln(PByte(p)^); end;
procedure Q(p: PInteger; s: PChar); begin writeln(p^, s); end;
procedure TM.Go; begin M(@x, 'field'); Self.M(@x, 'c'); end;
begin SetLength(B, 80); B[3] := 9; P := @W; TP(P)(@B[3]); x := 5; r.F := @Q; r.F(@x, 'hey'); TQ(@Q)(@x, 'y'); m := TM.Create; m.M := @Q; m.Go; m.M(@x, 'zz'); end.
