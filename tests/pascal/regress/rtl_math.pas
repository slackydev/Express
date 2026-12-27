// the Math unit
program mm1;
{$mode objfpc}{$H+}
uses SysUtils, Math;
var a: array of Double; b: array of Integer; s1, s2, m1, m2, m3, m4, sk, ku: Float; q, r: LongInt; e: Integer; fs: array[0..3] of Single;
procedure P(x: Double); begin WriteLn(FloatToStrF(x, ffGeneral, 12, 0)); end;
begin
  P(Min(1.5, 2)); P(Max(1, 2)); WriteLn(Min(3, 5), Max(3, 5), Min(Int64(5), 2), InRange(5, 1, 5), InRange(0.5, 1, 2), EnsureRange(9, 1, 5), EnsureRange(1.5, 2.0, 3.0):0:1);
  WriteLn(Sign(-3), Sign(2.5), Sign(0), CompareValue(1, 2), CompareValue(2.0, 2.05, 0.1), CompareValue(3.0, 2.0));
  WriteLn(IfThen(True, 1, 2), IfThen(False, 1, 2), IfThen(False, 7)); 
  DivMod(17, 5, q, r); WriteLn(q, r); WriteLn(Ceil(1.2), Ceil(-1.2), Floor(1.2), Floor(-1.2)); P(FMod(7.5, 2)); P(FMod(-7.5, 2));
  WriteLn(IsNan(NaN), IsNan(1.0), IsInfinite(Infinity), IsInfinite(NegInfinity), IsInfinite(3.0), IsZero(1e-13), IsZero(0.1), IsZero(0.1, 0.2), SameValue(1.0, 1.0 + 1e-13), SameValue(1.0, 1.1), SameValue(1.0, 1.1, 0.2));
  P(RoundTo(1234.5678, -2)); P(RoundTo(1234.5678, 2)); P(SimpleRoundTo(1.235)); P(SimpleRoundTo(-1.235, -1));
  P(DegToRad(90)); P(RadToDeg(1)); P(GradToRad(100)); P(RadToGrad(1)); P(DegToGrad(90)); P(GradToDeg(50)); P(CycleToRad(0.5)); P(RadToCycle(1));
  P(Tan(1)); P(Cotan(1)); P(Sec(1)); P(Csc(1)); P(ArcCos(0.5)); P(ArcSin(0.5)); P(ArcTan2(1, -1)); P(CosH(1)); P(SinH(1)); P(TanH(1)); P(ArCosH(2)); P(ArSinH(1)); P(ArTanH(0.5)); P(Hypot(3, 4));
  SinCos(1.0, s1, s2); P(s1); P(s2);
  P(Log10(1000)); P(Log2(8)); P(LogN(3, 81)); P(LnXP1(0.001)); P(Power(2, 0.5)); P(Power(-2, 3)); P(IntPower(3, 4)); P(IntPower(2, -2));
  Frexp(10, s1, e); P(s1); WriteLn(e); P(Ldexp(0.5, 4));
  SetLength(a, 5); a[0] := 1; a[1] := 5; a[2] := 2.5; a[3] := 8; a[4] := -3; SetLength(b, 3); b[0] := 4; b[1] := -2; b[2] := 9;
  P(Sum(a)); P(Mean(a)); P(MinValue(a)); P(MaxValue(a)); WriteLn(MinIntValue(b), MaxIntValue(b), SumInt(b), MinValue(b)); P(Mean(b));
  P(SumOfSquares(a)); SumsAndSquares(a, s1, s2); P(s1); P(s2); P(StdDev(a)); P(Variance(a)); P(TotalVariance(a)); P(PopnStdDev(a)); P(PopnVariance(a)); P(Norm(a));
  MeanAndStdDev(a, s1, s2); P(s1); P(s2); MomentSkewKurtosis(a, m1, m2, m3, m4, sk, ku); P(m1); P(m2); P(m3); P(m4); P(sk); P(ku);
  fs[0] := 1; fs[1] := 2; fs[2] := 3; fs[3] := 5; P(Sum(fs)); P(StdDev(fs)); P(MaxValue(fs)); P(Sum([1.5, 2.5])); P(Sum(PDouble(@a[1]), 2)); WriteLn(MaxIntValue([3, 9, 2]));
  P(FutureValue(0.05, 10, -100, -1000, ptEndOfPeriod)); P(PresentValue(0.05, 10, -100, 1000, ptStartOfPeriod)); P(Payment(0.05, 10, 1000, 0, ptEndOfPeriod)); P(NumberOfPeriods(0.05, -100, 500, 0, ptEndOfPeriod)); P(InterestRate(10, -100, 700, 0, ptEndOfPeriod));
  WriteLn(exZeroDivide in SetExceptionMask([exZeroDivide]), exOverflow in GetExceptionMask); e := RandomRange(3, 5); WriteLn(e in [3, 4]);
end.
