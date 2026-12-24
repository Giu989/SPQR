(* ::Package:: *)

BuildCompanionMatrices::basis = "Expected a finite, nonempty list of standard monomials containing 1, consistent with the ideal and variable order.";
Options[BuildCompanionMatrices] = {"MonomialOrder" -> Lexicographic, "PrintDebugInfo" -> 0, "ExtraParams" -> {}};
BuildCompanionMatrices[ideal_List, vars_List, basis_, opts : OptionsPattern[]] := Module[
    {targets, system, graph, learned, nodes, n, columns, rows, patterns},
    If[!validOptionsQ[BuildCompanionMatrices, {opts}], Return[$Failed]];
    If[!ListQ[basis] || !MemberQ[basis, 1] || !DuplicateFreeQ[basis],
        Message[BuildCompanionMatrices::basis]; Return[$Failed]];
    (* Every nonconstant standard monomial occurs as a variable times a
       standard monomial. Include 1 explicitly for ideals such as <x^2,y^2>. *)
    targets = Append[Flatten[Outer[Times, vars, basis]], 1];
    system = BuildPolynomialSystem[targets, ideal, vars, "MonomialOrder" -> DegreeReverseLexicographic,
        "ExtraParams" -> OptionValue["ExtraParams"], "PrintDebugInfo" -> OptionValue["PrintDebugInfo"]];
    If[system === $Failed, Return[$Failed]];
    graph = First[system];
    learned = divisionBasis[system];
    If[Sort[learned] =!= Sort[basis],
        FFDeleteGraph[graph]; Message[BuildCompanionMatrices::basis]; Return[$Failed]];
    n = Length[basis];
    columns = Lookup[AssociationThread[learned -> Range[n]], basis];
    rows = Partition[Range[Length[vars] n^2], n][[All, columns]];
    patterns = Partition[{1, #}& /@ Flatten[rows], n^2];
    nodes = Table[ToString[Unique["companion$"]], Length[vars]];
    If[!And @@ MapThread[FFAlgTake[graph, #1, {"division"}, #2] === True &, {nodes, patterns}] ||
       FFGraphOutput[graph, Last[nodes]] === $Failed, FFDeleteGraph[graph]; Return[$Failed]];
    {graph, system[[2]], basis, nodes, vars}
];
