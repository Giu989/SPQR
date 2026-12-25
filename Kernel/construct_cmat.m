(* ::Package:: *)

BuildCompanionMatrices::basis = "Expected a finite, nonempty list of standard monomials containing 1, consistent with the ideal and variable order.";
Options[BuildCompanionMatrices] = {"MonomialOrder" -> Lexicographic, "PrintDebugInfo" -> 0, "ExtraParams" -> {}};
BuildCompanionMatrices[ideal_List, vars_List, basis_, opts : OptionsPattern[]] := Module[
    {targets, contents, system, graph, learned, nodes, n, columns, basisRows, checks, rows, patterns},
    If[!validOptionsQ[BuildCompanionMatrices, {opts}], Return[$Failed]];
    If[!ListQ[basis] || !MemberQ[basis, 1] || !DuplicateFreeQ[basis],
        Message[BuildCompanionMatrices::basis]; Return[$Failed]];
    (* Every nonconstant standard monomial occurs as a variable times a
       standard monomial. Include 1 explicitly for ideals such as <x^2,y^2>. *)
    targets = Append[Flatten[Outer[Times, vars, basis]], 1];
    (* If a parameter factor kills a whole generator, msolve can stall
       before returning normal forms. Extra constant targets make the
       coefficient node reject those points before calling msolve. *)
    contents = DeleteDuplicates[FactorTermsList[Numerator[Together[#]], vars][[2]] & /@ ideal];
    targets = Join[targets, 1 / Select[contents, !NumberQ[#] &]];
    system = BuildPolynomialSystem[targets, ideal, vars, "MonomialOrder" -> DegreeReverseLexicographic,
        "ExtraParams" -> OptionValue["ExtraParams"], "PrintDebugInfo" -> OptionValue["PrintDebugInfo"]];
    If[system === $Failed, Return[$Failed]];
    graph = First[system];
    learned = divisionBasis[system];
    If[Sort[learned] =!= Sort[basis],
        FFDeleteGraph[graph]; Message[BuildCompanionMatrices::basis]; Return[$Failed]];
    n = Length[basis];
    columns = Lookup[AssociationThread[learned -> Range[n]], basis];
    (* Each basis monomial b is already a target. Its coefficient in NF(b)
       is 1 if it is still standard, 0 otherwise. Inverting just these slots
       rejects dimension drops without rejecting zero matrix entries.
       Any new standard monomial on the border is rejected by PolyDiv. *)
    basisRows = Lookup[AssociationThread[targets -> Range[Length[targets]]], basis];
    checks = {#, -1} & /@ ((basisRows - 1) n + columns);
    If[FFAlgNodePowerMod[graph, "basisCheck", "division", checks] =!= True,
        FFDeleteGraph[graph]; Return[$Failed]];
    rows = Partition[Range[Length[vars] n^2], n][[All, columns]];
    patterns = Partition[{1, #}& /@ Flatten[rows], n^2];
    nodes = Table[ToString[Unique["companion$"]], Length[vars]];
    If[!And @@ MapThread[FFAlgTake[graph, #1, {"division", "basisCheck"}, #2] === True &, {nodes, patterns}] ||
       FFGraphOutput[graph, Last[nodes]] === $Failed, FFDeleteGraph[graph]; Return[$Failed]];
    {graph, system[[2]], basis, nodes, vars}
];
