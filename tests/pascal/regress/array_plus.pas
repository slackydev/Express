// arr + arr, arr + item and arr + [..], with items that are numbers, texts and
// arrays, and += of them
var
  E, F: array of Int32;
  S, S2: array of string;
  AA, A2: array of array of Int32;
  D: array of Double;
begin F := [1,2];
  E := F + F;
  WriteLn(E);
  E := E + 5;
  WriteLn(E);
  E := E + [1,2];
  WriteLn(E);
  S := ['a','bc'];
  S2 := S + S;
  WriteLn(S2);
S2 := S2 + 'q';
  WriteLn(S2);
  S2 := S2 + ['zz'];
  WriteLn(S2);
  S2 := S2 + ['z'];
  WriteLn(S2);
AA := [[1],[2]];
  A2 := AA + AA;
  WriteLn(A2);
  A2 := A2 + F;
  WriteLn(A2);
E += F + F;
  WriteLn(E);
  D := D + [1, 2.5];
  WriteLn(D);
  end.
