// nil prefers the class overload
{$mode objfpc}{$H+}
type TA = class end; TB = class procedure G(const s: string; b: Boolean = True); overload; procedure G(const a: TA; b: Boolean = True); overload; end;
procedure TB.G(const a: TA; b: Boolean); begin writeln('a'); end;
procedure TB.G(const s: string; b: Boolean); begin writeln('s'); end;
procedure F(const s: string; b: Boolean = True); overload; begin writeln('s'); end;
procedure F(const a: TA; b: Boolean = True); overload; begin writeln('a'); end;
procedure H(const s: string); overload; begin writeln('s'); end;
procedure H(p: Pointer); overload; begin writeln('p'); end;
procedure K(const s: array of Integer); overload; begin writeln('arr'); end;
procedure K(p: TA); overload; begin writeln('a'); end;
type PR = ^TR; TR = record s: string; n: Integer; end;
function M: Pointer; begin New(PR(Result)); with PR(Result)^ do begin s := 'x'; n := 5; end; end;
var b: TB; p: Pointer;
begin F(nil); H(nil); K(nil); b := TB.Create; b.G(nil); p := M; writeln(PR(p)^.s, PR(p)^.n); Dispose(PR(p)); end.
