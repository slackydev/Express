(* basedefines *)
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}
{$macro on}
{$inline on}

// The size of an enum, in the records that unit files and hosts share
{$packenum 1}

// other
{$DEFINE colorize} // for debug outputs like tree
{$DEFINE xinline}  // inline internally where reasonable
