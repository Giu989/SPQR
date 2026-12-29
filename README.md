# SP$`\mathbb{Q}`$R
A package for polynomial reduction and elimination theory over finite fields. It is based on the publication
- Vsevolod Chestnov and Giulio Crisanti, [Sampling Polynomial Rational Remainders with SPQR: A new Package for Polynomial Division and Elimination](https://arxiv.org/abs/2511.14875).

## Reusing Gröbner basis computations

Use the [Tracer branch of FiniteFlow32](https://github.com/Giu989/finiteflow32/tree/Tracer) with this branch of SPQR. After installing FiniteFlow32, start a fresh kernel and load this source checkout as shown below. Run `WolframKernel -noprompt -script scripts/test_tracing.wl` from the checkout root to test trace reuse and fallback with the installed worker.

The graph builders `BuildPolynomialSystem`, `BuildEliminationSystems`, `BuildCompanionMatrices` and `BuildTargetCompanionMatrices` default to `"Tracing" -> True`. `FindEliminationMonomials` accepts the same setting. Use `"Tracing" -> False` when building a graph to request a fresh msolve calculation at every sample, including the initial learning evaluations. Block elimination and other unsupported modes use fresh solves. The persistent worker needs one msolve thread per process for replay.

Both companion builders use the existing independent `FindIrreducibleMonomials` call to obtain the complete ordered basis. They pass its exponent vectors to the division node as `"StandardMonomials"`. They still check the basis and border at each sample. Direct polynomial division can also take `"StandardMonomials" -> {{e1, e2, ...}, ...}` in the input variable order. Without a supplied staircase the worker can derive one from its first basis.

`ReconstructPolynomialRemainder`, `ReconstructEliminationSystems`, `ReconstructTargetCompanionMatrices` and `ReconstructCharacteristicPolynomials` inherit the graph's setting by default (`"Tracing" -> Automatic`). An explicit Boolean overrides the graph for that reconstruction and clears previously sampled values when switching modes. A retained graph reverts to its original node settings afterwards.

`SPQRDet` forwards the same option to characteristic polynomial reconstruction. Its determinant graph contains no Gröbner or division node, so neither setting requires msolve calls or probes.

```wolfram
order = "MonomialOrder" -> DegreeReverseLexicographic;
ideal = {x^2 + a y, x y + b};
sys = BuildTargetCompanionMatrices[{x^3}, ideal, {x, y}, order];
fresh = ReconstructTargetCompanionMatrices[sys, "Tracing" -> False,
    "DeleteGraph" -> False];
traced = ReconstructTargetCompanionMatrices[sys];
fresh === traced === {a b}
(* True *)
```

### Using probe samples

Before traced reconstruction SPQR evaluates the current output at independent random points in three additional prime fields. To use these results in a custom calculation, select the desired graph output and call `SPQRTraceProbes` yourself. Each returned triple contains the FiniteFlow32 prime index, the point in `sys[[2]]` parameter order and the full output vector. These samples are available to your code. They are separate from FiniteFlow32's internal reconstruction cache.

```wolfram
sys = BuildTargetCompanionMatrices[{x}, ideal, {x, y}, order];
probes = SPQRTraceProbes[sys, {{1, {7, 11}}, {2, {13, 17}}, {3, {19, 23}}}];
First /@ probes
(* {1, 2, 3} *)
SPQRTraceProbes[sys]
(* {} *)
FFDeleteGraph[First[sys]];
```

Omit the second argument for automatic sampling. Explicit points must use distinct positive prime indices. Extra fields may be supplied in case of rejected samples. Failed evaluations do not count. Automatic sampling retries with new points and fields, then falls back to fresh solves if it cannot collect enough valid probes. Untraced graphs and systems already probed by this helper return `{}`. Direct `FFGraphEvaluate` calls outside the helper are invisible to its bookkeeping.

The helper records successful evaluations per graph. Worker-local traces have their own lifetime and may need to be learned again after eviction, worker replacement or parallel dispatch. The checks are safeguards for generic sampling. They do not prove that every possible specialization has the same Gröbner basis structure. For an independent check, compare with a fresh reconstruction using `"Tracing" -> False`.

## Setting up SP$`\mathbb{Q}`$R
### Dependencies
The `msolve` branch uses [FiniteFlow32](https://github.com/Giu989/finiteflow32/tree/Tracer) and the `msolve` executable. Follow the [FiniteFlow32 setup instructions](https://github.com/Giu989/finiteflow32/blob/Tracer/INSTALL.md) to make both available to the Wolfram kernel.
Mathematica 13.1+ is required for SP$`\mathbb{Q}`$R to function correctly.

### Companion matrices on the msolve branch

To try the current source, start a fresh kernel in the checkout root. The msolve backend requires an explicit degree reverse lexicographic order.

```wolfram
Get[FileNameJoin[{Directory[], "Kernel", "SPQR.wl"}]];
order = "MonomialOrder" -> DegreeReverseLexicographic;
ideal = {x^2 - a};
vars = {x};

system = BuildTargetCompanionMatrices[{x, x^3 + b}, ideal, vars, order];
system[[3]]  (* {x, 1} *)
ReconstructTargetCompanionMatrices[system, "cmat" -> True]
(* {{{0, a}, {1, 0}}, {{b, a^2}, {a, b}}} *)
```

The direct form reduces all polynomial targets times the basis monomials in one division. A denominator involving a ring variable requires an invertible multiplication matrix. Parameters that occur only in the targets are included automatically.

To reuse the variable matrices for further calculations, declare any additional parameters when building the graph.

```wolfram
cmats = BuildCompanionMatrices[ideal, vars, order, "ExtraParams" -> {b}];
system = BuildTargetCompanionMatrices[{x, x^3 + b}, cmats];
ReconstructTargetCompanionMatrices[system]  (* {x, a x + b} *)
```

Both builders return `{graph, params, basis, nodes, vars}`. Row `i` gives the coefficients of the product with `basis[[i]]`, reduced modulo the ideal. msolve determines the basis. A positional `irreds` argument is ignored with a warning, so read the order from the returned basis. The graph rejects samples that change the basis or cancel a common parameter factor of a generator. Reconstruction deletes the graph by default. Use `"DeleteGraph" -> False` to keep it for another calculation.

### Automatic Installation of the released package
To install, open a Mathematica window and run the command
```wolfram
ResourceFunction["GitHubInstall"]["giu989","SPQR"];
```
The package should now be loadable with
```wolfram
<<SPQR`
```
If required, the installation directory can be found with
```wolfram
"Location" /. PacletFind["SPQR"][[1]][[1]]
```
### Installation from source
To install from source, clone the git repository to your directory of choice. Then open a Mathematica window and run the command
```wolfram
PacletInstall["/path-to-spqr/build/SPQR-x.x.x.paclet"];
``` 
where ``x-x-x`` is changed to the desired version. The install location directory can be found as above.
### Updating
To update to the latest version, simply rerun the automatic install command above. The package should now be updated to the latest available version.
### Documentation
Upon loading the package, extensive documentation can be accessed via the "Open documentation" button (if running via a GUI). Furthermore, all publicly available functions have documentation pages that can be accessed in an identical manner to standard built in functions. Documentation will also be provided in the accompanying manuscript upon release.
### Uninstallation
To uninstall, open a Mathematica window and run the command
```wolfram
PacletUninstall["SPQR"];
```
