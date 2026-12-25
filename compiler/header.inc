(* basedefines *)
{$mode objfpc}{$H+}
{$zerobasedstrings off} // s[1] is the first char, also where Express compiles this source
{$IFDEF EXPRESS}
  // `cdecl` routines of this source are for C where FPC compiles it. Here they
  // are called as Express functions
  {$callbacks off}
{$ENDIF}
{$modeswitch advancedrecords}
{$macro on}
{$inline on}

// The size of an enum, in the records that unit files and hosts share
{$packenum 1}

// other
{$DEFINE colorize} // for debug outputs like tree
{$DEFINE xinline}  // inline internally where reasonable
