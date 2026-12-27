// inherited with list and set arguments
{$mode objfpc}
type TF = (fa, fb); TFs = set of TF; TA = class function E(N: Integer; F: TFs; M: Integer): Integer; virtual; end;
 TB = class(TA) function E(N: Integer; F: TFs; M: Integer): Integer; override; function Q(const A: array of Integer): Integer; virtual; end; TC = class(TB) function Q(const A: array of Integer): Integer; override; end;
function TA.E(N: Integer; F: TFs; M: Integer): Integer; begin Result := N + M; if fa in F then Result := -1; end;
function TB.E(N: Integer; F: TFs; M: Integer): Integer; begin Result := inherited E(1, [], 5); writeln(Result); Result := inherited E(1, [fa], 5); writeln(Result); end;
function TB.Q(const A: array of Integer): Integer; begin Result := Length(A); end;
function TC.Q(const A: array of Integer): Integer; begin Result := inherited Q([]) + inherited Q([1, 2]); end;
begin TB.Create.E(1, [], 2); writeln(TC.Create.Q([1])); end.
