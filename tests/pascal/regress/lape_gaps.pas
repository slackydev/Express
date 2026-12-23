{$mode lape}
// What {$mode lape} adds: operator +=, raise with a text, var parameters
// without a type. And in all Pascal: methods named Write, sets of an enum
// written in place, small sets of 4 bytes.
type
  TP = record X, Y: Integer; end;
  TStream = class
    Total: Integer;
    procedure Write(const S: String); overload;
    procedure Write(N: Integer); overload;
    procedure WriteLn(const S: String);
  end;
  TSwitch = enum(Off, On);
  TAlign = set of enum(Left, Center, Right);
  TBig = set of enum(One, Two, Far = 40);
  TState = packed record A: Byte; S: TAlign; B: Byte; end;

operator + (const L, R: TP): TP;
begin
  Result := [L.X + R.X, L.Y + R.Y];
end;

operator += (var L: TP; R: TP): TP;
begin
  L.X += R.X * 100; L.Y += R.Y * 100;
  Result := L;
end;

operator *= (var L: TP; R: Double): TP;
begin
  L.X := Round(L.X * R); L.Y := Round(L.Y * R);
  Result := L;
end;

procedure TStream.Write(const S: String); begin Self.Total += Length(S); end;
procedure TStream.Write(N: Integer);      begin Self.Total += N; end;
procedure TStream.WriteLn(const S: String); begin Self.Write(S); Self.Write(1); end;

procedure Fill(var Buffer; Count: Integer; Value: Byte);
var P: ^Byte; i: Integer;
begin
  P := @Buffer;
  for i := 0 to Count - 1 do P[i] := Value;
end;

function Sum(constref Buffer; Count: Integer): Integer;
var P: ^Byte; i: Integer;
begin
  Result := 0;
  P := @Buffer;
  for i := 0 to Count - 1 do Result += P[i];
end;

procedure Fail(N: Integer);
begin
  if N = 1 then raise 'one'
  else raise "number " + ToString(N);
end;

function Next(var N: Integer): Integer;
begin
  Inc(N); Result := N - 1;
end;

var
  p, q: TP;
  ps: array of TP;
  s: TStream;
  a: TAlign;
  b: TBig;
  st: TState;
  i: Integer;
  arr: array of Byte;
  text: String;
begin
  p := [1, 2]; q := p + p; WriteLn(q.X, ' ', q.Y);
  p += q; WriteLn(p.X, ' ', p.Y);
  p += [1, 1]; WriteLn(p.X, ' ', p.Y);
  p *= 2; WriteLn(p.X, ' ', p.Y);
  // no `operator -=` here, and other types
  i := 5; i += 2; i -= 1; i *= 3; text := 'a'; text += 'b'; WriteLn(i, ' ', text);
  ps := [p, q]; i := 0; ps[Next(i)] += q; WriteLn(ps[0].X, ' ', ps[1].X, ' ', i);

  s := new TStream(); s.Write('abc'); s.Write(10); s.WriteLn('xy'); WriteLn(s.Total);

  a := [TAlign.Left, TAlign.Right]; a += TAlign.Center; a -= TAlign.Left;
  WriteLn(a, ' ', TAlign.Left in a, ' ', SizeOf(a), ' ', SizeOf(TState));
  b := [TBig.Far]; WriteLn(b, ' ', SizeOf(b));
  st.A := 1; st.B := 2; st.S := a; WriteLn(st.A, st.S, st.B);
  WriteLn(TSwitch.On);

  Fill(i, 2, 1); WriteLn(i);
  SetLength(arr, 4); Fill(arr[1], 2, 9); WriteLn(arr, ' ', Sum(arr[0], 4), ' ', Sum(i, 4));
  Fill(q, SizeOf(q), 0); WriteLn(q.X, q.Y);

  for i := 1 to 2 do
    try
      Fail(i);
    except
      on E: Exception do WriteLn(E.Message);
    end;
end.
