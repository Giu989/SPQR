(* Use the source checkout, even if an older SPQR paclet is installed. *)
Needs["FiniteFlow32`"];
If[!IntegerQ[FiniteFlow32`FFPrimeNo[0]], Print["FiniteFlow32 is unavailable."]; Exit[1]];
Get[FileNameJoin[{DirectoryName[$InputFileName, 2], "Kernel", "SPQR.wl"}]];
If[!MemberQ[$Packages, "SPQR`"], Print["Failed to load SPQR."]; Exit[1]];
