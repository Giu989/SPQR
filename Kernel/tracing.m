SPQRGraph::tracing = "Tracing must be True or False.";
validTracingQ[value_] := If[BooleanQ[value], True, Message[SPQRGraph::tracing]; False];

(* FF32 validates traces during learning. This compatibility helper only
   evaluates points explicitly requested by the caller. *)
SPQRTraceProbes::points = "Supply {prime index, parameter vector} pairs with distinct positive prime indices.";
SPQRTraceProbes[$Failed, ___] := $Failed;
SPQRTraceProbes[{graph_, params_List, __}, points_:Automatic] := Module[
    {count = Length[params], width, available, sample},
    If[!FFAlgQ[graph, "in"], Message[FF::nograph, graph]; Return[$Failed]];
    If[points === Automatic, Return[{}]];
    available = FFNAvailablePrimes[];
    If[!(ListQ[points] && AllTrue[points, Function[pt,
        MatchQ[pt, {_Integer, _List}] && 0 < First[pt] < available &&
        Length[Last[pt]] == count && VectorQ[Last[pt], IntegerQ]]] &&
        DuplicateFreeQ[First /@ points]),
        Message[SPQRTraceProbes::points]; Return[$Failed]];
    width = FFNParsOut[graph];
    sample[{idx_, point_}] := Module[{x = Mod[point, FFPrimeNo[idx]], value},
        value = Quiet[FFGraphEvaluate[graph, x, "PrimeNo" -> idx], FF::logerr];
        If[ListQ[value] && Length[value] === width && VectorQ[value, IntegerQ],
            {idx, x, value}, Nothing]
    ];
    sample /@ points
];
