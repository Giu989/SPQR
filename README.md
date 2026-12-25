# SP$`\mathbb{Q}`$R
A package for polynomial reduction and elimination theory over finite fields. It is based on the publication
- Vsevolod Chestnov and Giulio Crisanti, [Sampling Polynomial Rational Remainders with SPQR: A new Package for Polynomial Division and Elimination](https://arxiv.org/abs/2511.14875).

## Setting up SP$`\mathbb{Q}`$R
### Dependencies
The `msolve` branch uses [FiniteFlow32](https://github.com/Giu989/finiteflow32) and the `msolve` executable. Follow the [FiniteFlow32 setup instructions](https://github.com/Giu989/finiteflow32/blob/main/INSTALL.md) to make both available to the Wolfram kernel.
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

### Automatic Installation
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
