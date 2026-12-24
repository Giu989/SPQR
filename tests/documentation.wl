(* Run with WolframKernel -noprompt -script tests/documentation.wl [page names...].
   By default, evaluate every Input and ExampleInitialization cell in Documentation.
   No front end, installed SPQR paclet or network access is needed. *)
Get[FileNameJoin[{DirectoryName[$InputFileName], "load.wl"}]];
Begin["SPQRDocumentationTests`"];

root = FileNameJoin[{DirectoryName[$InputFileName, 2], "Documentation"}];
pages = FileNames["*.nb", root, Infinity];
requested = Replace[$CommandLine, {___, "-script", _, names___} :> {names}];
If[requested =!= {},
  If[Complement[requested, FileBaseName /@ pages] =!= {}, Print["Unknown documentation page"]; Exit[1]];
  pages = Select[pages, MemberQ[requested, FileBaseName[#]] &]
];

failures = {};
calls = <||>;
counts = <|"Input" -> 0, "ExampleInitialization" -> 0|>;
expect[condition_, reason_] := If[!TrueQ[condition], Throw[reason, failure]];

(* Notebook execution in a private context. Retain the output from suppressed
   statements for % and %% just as a notebook kernel would. *)
parse[boxes_] := Module[{input = boxes, expressions},
  (* The resultant example nests three blocks below a leading comment. *)
  If[cell === 223021568, input = input[[1, -1]] /. "\[IndentingNewLine]" -> "\n"];
  expressions = ToExpression[input, StandardForm, HoldComplete];
  expressions = Flatten[{expressions}];
  expect[MatchQ[expressions, {__HoldComplete}], "cannot parse boxes"];
  expressions = Join @@ (List @@ Map[HoldComplete, #] & /@ expressions);
  DeleteCases[expressions, HoldComplete[Null]] /. {
    HoldComplete[CompoundExpression[statement_, Null]] :> HoldComplete[statement],
    HoldComplete[AbsoluteTiming[CompoundExpression[statement_, Null]]] :>
      HoldComplete[AbsoluteTiming[statement]]
  }
];

(* Adapt v1 signatures at the call boundary. Keep explicit unsupported orders so
   the order examples test the new diagnostics. No weight or trim is passed. *)
invoke[fn_][args___] := Module[{name = SymbolName[fn], result = fn[args]},
  expect[Head[result] =!= fn, "unevaluated " <> name];
  If[MemberQ[expectedFailure, cell],
    expect[result === $Failed, "expected rejection in " <> name],
    expect[FreeQ[result, $Failed | $Aborted | Indeterminate], "failed " <> name];
    If[StringStartsQ[name, "Build"],
      expect[ListQ[result] && IntegerQ[FFGraphCId[First[result]]], "missing graph from " <> name]
    ];
    calls[name] = Lookup[calls, name, 0] + 1
  ];
  result
];

order = DegreeReverseLexicographic;
options[rules___Rule] := Sequence @@ (Normal[Join[
  <|"MonomialOrder" -> order|>, KeyDrop[Association[rules], "IrreducibleMonomials"]
]] /. HoldPattern["EliminateVariables" -> {eliminated_List, _Integer}] :>
    ("EliminateVariables" -> eliminated));
buildPolynomial[targets_, ideal_, variables_, weight_, rules___Rule] :=
  invoke[BuildPolynomialSystem][targets, ideal, variables, options[rules]];
buildCompanions[ideal_, variables_, weight_, basis_, rules___Rule] :=
  invoke[BuildCompanionMatrices][ideal, variables, basis, options[rules]];
ordered[fn_][ideal_, variables_, rules___Rule] := invoke[fn][ideal, variables, options[rules]];
findElimination[ideal_, eliminate_, keep_] := (
  eliminationArgs = {ideal, eliminate, keep};
  invoke[FindEliminationMonomials][ideal, eliminate, keep, options[]]
);
buildElimination[_, supports_] := Module[{system},
  system = invoke[BuildEliminationSystems][Sequence @@ eliminationArgs, options[]];
  expect[ListQ[system] && Last[system] === supports, "elimination supports differ"];
  system
];

(* Match Mathematica's order for independent comparisons. Its three-argument
   elimination form requires an elimination order, so leave that call intact. *)
referenceGB[ideal_, keep_, drop_List, opts___Rule] :=
  GroebnerBasis[ideal, keep, drop, opts];
referenceGB[ideal_, vars_, opts___Rule] :=
  GroebnerBasis[ideal, vars, MonomialOrder -> order, opts];
referenceReduce[targets_, basis_, vars_, opts___Rule] :=
  PolynomialReduce[targets, basis, vars, MonomialOrder -> order, opts];

(* Offline equivalent of ResourceFunction["PolynomialHomogenize"] in the final
   tutorial cell. Compare its result with all five saved Landau factors. *)
homogenize[p_, vars_, t_] := Module[{degree = Max[Total /@ Keys[CoefficientRules[p, vars]]]},
  Expand[t^degree (p /. Thread[vars -> vars/t])]
];

direct = {BuildTargetCompanionMatrices, BuildCharacteristicPolynomials, SPQRDet,
  ReconstructTargetCompanionMatrices, ReconstructCharacteristicPolynomials,
  ReconstructPolynomialRemainder, ReconstructEliminationSystems};
adapt = Join[(# -> invoke[#]) & /@ direct, {
  HoldPattern[Get["SPQR`"]] :> Unevaluated[Needs["SPQR`"]],
  BuildPolynomialSystem -> buildPolynomial, BuildCompanionMatrices -> buildCompanions,
  FindIrreducibleMonomials -> ordered[FindIrreducibleMonomials],
  SortVariables -> ordered[SortVariables],
  FindEliminationMonomials -> findElimination, BuildEliminationSystems -> buildElimination,
  GroebnerBasis -> referenceGB, PolynomialReduce -> referenceReduce,
  HoldPattern[ResourceFunction["PolynomialHomogenize"]] -> homogenize,
  (* Three surviving generators in degree reverse lexicographic order. *)
  HoldPattern["TakeTerms" -> {{2, 3}, {4}}] -> ("TakeTerms" -> {{2, 3}, {4}, {1, 3}})
}];

(* Compare generated ideals independently of the ordering and normalization of
   generators. Use exact specializations for the large parametric example. *)
sameIdeal[left_, right_, vars_] := Module[{canonical},
  canonical[polys_] := Sort[Expand[Cancel[# / First[Values[CoefficientRules[#, vars]]]] & /@
    GroebnerBasis[polys, vars, CoefficientDomain -> RationalFunctions]]];
  canonical[left] === canonical[right]
];
selected[coeffs_] := MapThread[Part, {coeffs, {{2, 3}, {4}, {1, 3}}}];

(* A few notebook checks explicitly depend on the lex basis or its shape.
   Substitute their order-independent counterparts by stable notebook cell ID. *)
adaptCheck[statement_] := Switch[cell,
  1108904265, Replace[statement, HoldComplete[Factor[_]] :>
    HoldComplete[sameIdeal[%, %%, {SPQRExamples`x, SPQRExamples`y}]]],
  571085637, Replace[statement, HoldComplete[_List] :>
    HoldComplete[selected[SPQRExamples`elimSystemRecVector]]],
  1731419120, HoldComplete[And @@ Table[
    With[{rules = Thread[{SPQRExamples`a, SPQRExamples`b, SPQRExamples`c} -> values]},
      sameIdeal[SPQRExamples`elimRec2 /. rules, SPQRExamples`elim2 /. rules,
        {SPQRExamples`y, SPQRExamples`z}]],
    {values, {{7, 11, 17}, {31, 37, 43}}}]],
  _, statement
];

(* These cells illustrate unsupported orders, undeclared parameters, attempts
   to draw deleted graphs, and division by a non-GB generating set. *)
expectedFailure = {318431776, 1446484576, 865051241, 826616683, 230798827,
                   1196199978, 475438224, 1209757896, 1868549185, 1527394229};
expectedFalse = {731639031, 1386786308};

checkCell[values_] := Module[{last = Last[values]},
  Which[
    MemberQ[expectedFailure, cell], expect[last === $Failed, "expected rejection"],
    MemberQ[expectedFalse, cell], expect[last === False, "expected different remainder"],
    True, expect[FreeQ[values, $Failed | $Aborted | Indeterminate] && !MemberQ[values, False], "unexpected result"]
  ];
  Switch[cell,
    1108904265 | 1731419120, expect[last, "eliminated ideal differs"],
    1710653305, expect[sameIdeal[SPQRExamples`elimIdeal,
      ReconstructEliminationSystems[BuildEliminationSystems[Sequence @@ eliminationArgs, options[]]],
      {SPQRExamples`x, SPQRExamples`y}], "elimination failed"],
    1820554267, expect[AllTrue[Flatten[Together[
      last - SPQRExamples`mtpTerm selected[SPQRExamples`elimSystemRecVector]]], # === 0 &],
      "scaled term selection"],
    1448057286, expect[Together[(-1)^(Length[SPQRExamples`irreds] + 1) First[values] -
      (Tr /@ SPQRExamples`cmatsRec)] === {0, 0}, "trace coefficients"],
    1809709654, expect[last === {1, 1}, "traces differ"],
    860492743, expect[last === ConstantArray[0, {4, 4}], "rational matrix inverse"],
    2053732305 | 595577609 | 452788752, expect[FreeQ[last, SPQRExamples`z] && last =!= 0,
      "univariate elimination differs"],
    223021568, expect[values[[4 ;; ;; 4]] === {{}, {}, {}}, "resultant checks"],
    238815540 | 2003671666, expect[last === Infinity, "positive-dimensional ideal"],
    100932393, expect[last === 48, "Landau quotient dimension"],
    587391226, expect[Sort[Expand[SPQRExamples`landau]] === Sort[Expand[landauReference]],
      "Landau factors differ"]
  ]
];

evaluate[expr_] := Module[{statement, value},
  statement = adaptCheck[expr] /. adapt /. {
    HoldPattern[Out[]] :> history[[-1]], HoldPattern[Out[-2]] :> history[[-2]]};
  value = ReleaseHold[statement];
  expect[FreeQ[value, _GroebnerBasis | _PolynomialReduce | _FFGraphDraw], "unevaluated reference"];
  If[!FreeQ[statement, _Equal | _TrueQ | ContainsOnly] && FreeQ[statement, _Solve],
    expect[value === !MemberQ[expectedFalse, cell], "comparison did not give expected Boolean"]
  ];
  AppendTo[history, value];
  value
];

run[style_, id_, boxes_] := Block[{cell = id, history = {}, outcome, elapsed, $MessageList = {}},
  counts[style]++;
  WriteString[$Output, page, "  ", id, "  "];
  {elapsed, outcome} = AbsoluteTiming[CheckAbort[Catch[
    checkCell[evaluate /@ parse[boxes]];
    If[!MemberQ[expectedFailure, cell] && cell =!= 1922510585,
      expect[$MessageList === {}, "unexpected message"]
    ];
    True, failure], "aborted"]];
  If[outcome =!= True, AppendTo[failures, {page, id, outcome}]];
  WriteString[$Output, If[outcome === True, "PASS", "FAIL " <> ToString[outcome]],
    "  ", Round[elapsed, .01], "s\n"]
];

runPage[path_] := Block[{$Context = "SPQRExamples`", page = FileBaseName[path],
    notebook, cells, eliminationArgs, landauReference, graphs},
  ClearAll["SPQRExamples`*"];
  SeedRandom[1243];
  notebook = Get[path];
  cells = Cases[notebook, Cell[BoxData[boxes_], style : ("Input" | "ExampleInitialization"),
      opts___] :> {style, CellID /. {opts}, boxes}, Infinity];
  If[page === "IntroductiontoSPQR",
    landauReference = ToExpression[First[#], StandardForm] & /@ Last[Cases[notebook,
      Cell[BoxData[TagBox[TagBox[GridBox[rows_, ___], ___], ___]], "Output", ___] :> rows, Infinity]]
  ];
  graphs = Keys[FiniteFlow32`Private`FFGraphId];
  Scan[Apply[run], cells];
  Scan[FFDeleteGraph, Complement[Keys[FiniteFlow32`Private`FFGraphId], graphs]]
];

Scan[runPage, pages];
If[requested === {},
  symbols = FileBaseName /@ Select[pages, FileNameTake[DirectoryName[#]] === "Symbols" &];
  If[counts =!= <|"Input" -> 271, "ExampleInitialization" -> 13|>,
    AppendTo[failures, "unexpected documentation cell count"]];
  If[Sort[Keys[calls]] =!= Sort[symbols] || Length[symbols] =!= 13,
    AppendTo[failures, {"missing calls", Complement[symbols, Keys[calls]]}]]
];
Print["Successful SPQR calls ", calls];
Print["Cells ", counts, "   Failures ", failures];
Exit[If[failures === {} && counts["Input"] > 0, 0, 1]];
