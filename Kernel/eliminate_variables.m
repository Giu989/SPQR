(* ::Package:: *)

(* ::Title:: *)
(*Characteristic Polynomial and Variable Elimination Routines*)


(* Faddeev-LeVerrier, with leading coefficient (-1)^n so that the
   constant term of det(A - t I) is det(A) for both odd and even n. *)
characteristicNode[graph_, source_, n_] := Module[
	{diagonal = Flatten[IdentityMatrix[n]], traceIndices, coefficient, matrix,
	 product, trace, factor, shift, scalar},
	traceIndices = {1, #} & /@ Range[1, n^2, n + 1];
	coefficient[n] = matrixNode[graph, FFAlgRatNumEval, {(-1)^n}];
	matrix = matrixNode[graph, FFAlgRatNumEval, (-1)^n diagonal];
	Do[
		product = matrixNode[graph, FFAlgMatMul, {source, matrix}, n, n, n];
		trace = matrixNode[graph, FFAlgTakeAndAdd, {product}, {traceIndices}];
		factor = matrixNode[graph, FFAlgRatNumEval, {-1/k}];
		coefficient[n - k] = matrixNode[graph, FFAlgMul, {factor, trace}];
		If[k < n,
			shift = matrixNode[graph, FFAlgRatExprEval, {coefficient[n - k]}, {scalar}, scalar diagonal];
			matrix = matrixNode[graph, FFAlgAdd, {product, shift}]
		],
		{k, n}
	];
	matrixNode[graph, FFAlgChain, Array[coefficient, n + 1, 0]]
];


BuildCharacteristicPolynomials::index = "The matrix indices `1` are out of range.";
BuildCharacteristicPolynomials[$Failed, ___] := $Failed;
BuildCharacteristicPolynomials[data_List] := BuildCharacteristicPolynomials[data, Range[Length[data[[4]]]]];
BuildCharacteristicPolynomials[data_List, index_Integer] := BuildCharacteristicPolynomials[data, {index}];
BuildCharacteristicPolynomials[{graph_, params_List, basis_List, nodes_List, _List}, indices_List] := Module[
	{n = Length[basis], outputs},
	If[!AllTrue[indices, IntegerQ[#] && 1 <= Abs[#] <= Length[nodes] &],
		Message[BuildCharacteristicPolynomials::index, indices]; Return[$Failed]
	];
	Catch[
		outputs = characteristicNode[graph, #, n] & /@ nodes[[indices]];
		If[outputs =!= {}, matrixOutput[graph, Last[outputs]]];
		{graph, params, basis, outputs},
		matrixFailure
	]
];


Options[ReconstructCharacteristicPolynomials] = {
	"PrintDebugInfo" -> 1, "DeleteGraph" -> True, "Mod" -> False, "FFPrimeNo" -> 0, "NThreads" -> FFNThreads, "Tracing" -> Automatic
};
ReconstructCharacteristicPolynomials::index = "The coefficient indices `1` are out of range.";
ReconstructCharacteristicPolynomials[$Failed, ___] := $Failed;
ReconstructCharacteristicPolynomials[data_List, opts : OptionsPattern[]] :=
	ReconstructCharacteristicPolynomials[data, Range[Length[data[[3]]] + 1], opts];
ReconstructCharacteristicPolynomials[{graph_, params_List, basis_List, nodes_List}, indices_List, OptionsPattern[]] := Module[
	{n = Length[basis], count = Length[nodes], elements, output, result, options},
	If[!AllTrue[indices, IntegerQ[#] && 1 <= Abs[#] <= n + 1 &],
		Message[ReconstructCharacteristicPolynomials::index, indices]; Return[$Failed]
	];
	(* As with Part, negative indices count from the highest power. *)
	elements = Range[n + 1][[indices]];
	options = {"Tracing" -> OptionValue["Tracing"], "MaxDegree" -> 1000, "MaxPrimes" -> 200, "PrintDebugInfo" -> OptionValue["PrintDebugInfo"],
		"NThreads" -> OptionValue["NThreads"]};
	result = Catch[
		If[count == 0 || elements === {}, Throw[{}, matrixFailure]];
		output = matrixNode[graph, FFAlgTake, nodes, Tuples[{Range[count], elements}]];
		matrixOutput[graph, output];
		If[OptionValue["Mod"],
			reconstructCoefficients[graph, output, params, FFReconstructFunctionMod, "StartingPrimeNo" -> OptionValue["FFPrimeNo"], Sequence @@ options],
			reconstructCoefficients[graph, output, params, FFReconstructFunction, Sequence @@ options]
		],
		matrixFailure
	];
	If[OptionValue["DeleteGraph"], FFDeleteGraph[graph]];
	If[!ListQ[result] || Length[result] =!= count Length[elements], Return[$Failed]];
	If[elements === {}, ConstantArray[{}, count], Partition[result, Length[elements]]]
];


Options[SPQRDet] = {"PrintDebugInfo" -> 1, "Mod" -> False, "FFPrimeNo" -> 0, "NThreads" -> FFNThreads,
	"Tracing" -> Automatic};
SPQRDet::square = "Expected a square matrix.";
SPQRDet[matrix_, OptionsPattern[]] := Module[
	{graph, params, entries, input, data, result},
	If[!SquareMatrixQ[matrix], Message[SPQRDet::square]; Return[$Failed]];
	entries = Flatten[Normal[matrix]];
	params = systemParameters[entries, {}];
	graph = newGraph[params];
	If[graph === $Failed, Return[$Failed]];
	result = Catch[
		input = matrixNode[graph, FFAlgRatExprEval, {"in"}, params, entries];
		data = BuildCharacteristicPolynomials[{graph, params, Range[Length[matrix]], {input}, {}}, 1];
		ReconstructCharacteristicPolynomials[data, {1}, "DeleteGraph" -> False,
			"Tracing" -> OptionValue["Tracing"],
			"Mod" -> OptionValue["Mod"], "FFPrimeNo" -> OptionValue["FFPrimeNo"],
			"PrintDebugInfo" -> OptionValue["PrintDebugInfo"], "NThreads" -> OptionValue["NThreads"]],
		matrixFailure
	];
	FFDeleteGraph[graph];
	If[ListQ[result], result[[1, 1]], $Failed]
];


(* The GB node emits all coefficients in polynomial order, including leading ones. *)
eliminationData[graph_, params_, node_, support_] := Module[{lengths = Length /@ support},
	{graph, params, TakeList[Range[Total[lengths]], lengths], {node}, support}
];

BuildEliminationSystems::vars = "Supply disjoint lists of distinct variable symbols and a list of extra parameters distinct from the variables.";
BuildEliminationSystems::learn = "FiniteFlow32 could not learn a Gröbner basis for the elimination ideal.";
FindEliminationMonomials::prime = "Modulus must be Automatic or a FiniteFlow32 prime, such as FFPrimeNo[0].";

eliminationGraph[ideal_List, elim_List, keep_List, extra_, prime_, tracing_] := Module[
	{vars = Join[elim, keep], params, graph, generators, support, learn, aux, node = "groebner"},
	If[!DuplicateFreeQ[vars] || !MatchQ[vars, {___Symbol}] ||
		!MatchQ[extra, {___Symbol}] || !DisjointQ[vars, extra],
		Message[BuildEliminationSystems::vars]; Return[$Failed]
	];
	generators = DeleteCases[Together /@ ideal, 0];
	params = systemParameters[generators, vars, extra];
	If[!ListQ[params], Return[$Failed]];
	graph = newGraph[params];
	If[graph === $Failed, Return[$Failed]];

	learn[polys_, variables_] := Module[{},
		If[FFAlgGroebner[graph, node, polys, variables, params,
				MonomialOrder -> "DegreeReverseLexicographic", EliminateVariables -> elim, "Tracing" -> tracing] =!= True ||
			FFGraphOutput[graph, node] === $Failed ||
			(prime =!= Automatic && FFSetLearningOptions[graph, node, "PrimeNo" -> prime] === $Failed),
			Return[Missing["InvalidGraph"]]
		];
		FFGroebnerLearn[graph]
	];

	support = Which[
		generators === {}, {},
		keep === {}, $Failed,
		elim === {}, learn[generators, vars],
		True, Quiet[learn[generators, vars], FF::logerr]
	];
	(* FiniteFlow32 reports failure for a zero elimination ideal and requires a
	   surviving variable. Adjoining a fresh variable set to zero distinguishes
	   an empty basis from a backend error without changing any other relation. *)
	If[support === $Failed && (elim =!= {} || keep === {}),
		node = "groebnerAux";
		support = learn[Append[generators, aux], Append[vars, aux]];
		If[support === {{aux}}, support = {}]
	];
	If[support === {},
		node = "empty";
		If[FFAlgRatNumEval[graph, node, {}] =!= True || FFGraphOutput[graph, node] === $Failed,
			support = $Failed
		]
	];
	If[!ListQ[support] || !FreeQ[support, aux],
		FFDeleteGraph[graph]; Message[BuildEliminationSystems::learn]; Return[$Failed]
	];
	If[generators =!= {}, rememberTracing[graph, tracing, elim === {} && support =!= {}]];
	eliminationData[graph, params, node, support]
];

Options[FindEliminationMonomials] = {"MonomialOrder" -> Lexicographic, "Modulus" -> Automatic, "Tracing" -> True};
FindEliminationMonomials[ideal_List, elim_List, keep_List, opts : OptionsPattern[]] := Module[
	{prime, data},
	If[!validOptionsQ[FindEliminationMonomials, {opts}], Return[$Failed]];
	prime = OptionValue["Modulus"];
	If[prime =!= Automatic,
		prime = SelectFirst[Range[0, FFNAvailablePrimes[] - 1], FFPrimeNo[#] === prime&, $Failed];
		If[prime === $Failed, Message[FindEliminationMonomials::prime]; Return[$Failed]]
	];
	data = eliminationGraph[ideal, elim, keep, {}, prime, OptionValue["Tracing"]];
	If[data === $Failed, Return[$Failed]];
	FFDeleteGraph[First[data]];
	Last[data]
];

Options[BuildEliminationSystems] = {"MonomialOrder" -> Lexicographic, "ExtraParams" -> {}, "Tracing" -> True};
BuildEliminationSystems[ideal_List, elim_List, keep_List, opts : OptionsPattern[]] := Module[{},
	If[!validOptionsQ[BuildEliminationSystems, {opts}], Return[$Failed]];
	eliminationGraph[ideal, elim, keep, OptionValue["ExtraParams"], Automatic, OptionValue["Tracing"]]
];

ReconstructEliminationSystems::terms = "TakeTerms must be All or one list of valid positive coefficient indices per polynomial. The support lengths are `1`.";
ReconstructEliminationSystems::factor = "MultiplyOutputBy must be a rational function of the graph parameters `1`.";
ReconstructEliminationSystems::prime = "FFPrimeNo must be an integer from 0 to `1`.";
Options[ReconstructEliminationSystems] = {
	"DeleteGraph" -> True, "PrintDebugInfo" -> 1, "Vector" -> False,
	"Mod" -> False, "FFPrimeNo" -> 0, "TakeTerms" -> All, "MultiplyOutputBy" -> 1,
	"NThreads" -> FFNThreads, "Reconstruct" -> True, "Tracing" -> Automatic
};
ReconstructEliminationSystems[$Failed, ___] := $Failed;
ReconstructEliminationSystems[{graph_, params_List, indices_List, {node_}, support_List}, OptionsPattern[]] := Module[
	{terms = OptionValue["TakeTerms"], factor = Together[OptionValue["MultiplyOutputBy"]],
	 selected = support, positions, count, output = node, take, scale, product, values, rows, rec,
	 prime = If[OptionValue["Mod"], OptionValue["FFPrimeNo"], 0]},
	If[!FFAlgQ[graph, node], Message[FF::noalg, graph -> node]; Return[$Failed]];
	If[!IntegerQ[prime] || !(0 <= prime < FFNAvailablePrimes[]),
		Message[ReconstructEliminationSystems::prime, FFNAvailablePrimes[] - 1]; Return[$Failed]
	];
	If[!SubsetQ[params, Variables[{Numerator[factor], Denominator[factor]}]] ||
		!PolynomialQ[Numerator[factor], params] || !PolynomialQ[Denominator[factor], params],
		Message[ReconstructEliminationSystems::factor, params]; Return[$Failed]
	];
	If[terms =!= All,
		If[!ListQ[terms] || Length[terms] =!= Length[support] ||
			!And @@ MapThread[Function[{row, n}, ListQ[row] && AllTrue[row, IntegerQ[#] && 1 <= # <= n&]],
				{terms, Length /@ support}],
			Message[ReconstructEliminationSystems::terms, Length /@ support]; Return[$Failed]
		];
		selected = MapThread[Part, {support, terms}];
		positions = Flatten[MapThread[Part, {indices, terms}]];
		If[FFAlgTake[graph, take, {node}, {1, #}& /@ positions] =!= True, Return[$Failed]];
		output = take
	];
	count = Total[Length /@ selected];
	If[factor =!= 1 && count > 0,
		If[FFAlgRatFunEval[graph, scale, {"in"}, params, ConstantArray[factor, count]] =!= True ||
			FFAlgMul[graph, product, {output, scale}] =!= True, Return[$Failed]];
		output = product
	];
	If[FFGraphOutput[graph, output] === $Failed, Return[$Failed]];
	If[!OptionValue["Reconstruct"], Return[eliminationData[graph, params, output, selected]]];

	rec = If[OptionValue["Mod"], FFReconstructFunctionMod, FFReconstructFunction];
	values = If[count == 0, {}, reconstructCoefficients[graph, output, params, rec,
		"MaxDegree" -> 1000, "MaxPrimes" -> 200, "PrintDebugInfo" -> OptionValue["PrintDebugInfo"],
		"StartingPrimeNo" -> prime, "Tracing" -> OptionValue["Tracing"],
		"NThreads" -> OptionValue["NThreads"]]];
	If[OptionValue["DeleteGraph"], FFDeleteGraph[graph]];
	If[!ListQ[values] || Length[values] =!= count, Return[$Failed]];
	rows = TakeList[values, Length /@ selected];
	If[terms =!= All || OptionValue["Vector"], rows, MapThread[Dot, {rows, selected}]]
];
