# Upgrading to v2

GTPSA.jl v2 uses the GTPSA C library of MAD-NG of December 2026 (`GTPSA_jll` v2), and cleans up the interface. This page lists what changes for code written for v1.

## Descriptor

In v1, `mo` was the truncation order of the whole monomial, and the parameters part was truncated at `po`. In v2, as in MAD-NG, the variables part is truncated at `vo` (the second argument, called `mo` in MAD-NG), and the whole monomial at `to`, which is `vo+po` by default. `GTPSA.varsord`, `GTPSA.prmsord` and `GTPSA.totalord` return them. In the table, `mo` is the argument of v1. Monomials with two or more parameters are truncated at `ko`, which is 1 by default: there are no cross terms between parameters unless `ko` is set. See [`Descriptor`](@ref descriptor).

| v1                                      | v2                                                                   |
| :--------------------                   | :--------------------                                                |
| `Descriptor(nv, mo)`                    | `Descriptor(nv, mo)`                                                 |
| `Descriptor(nv, mo, np, po)`            | `Descriptor(nv, mo; np=np, po=po, ko=po, to=mo)`                     |
| `Descriptor(vos, mo)`                   | `Descriptor(length(vos), mo; no=vos)`                                |
| `Descriptor(vos, mo, pos, po)`          | `Descriptor(length(vos), mo2; np=length(pos), po=po2, ko=po2, to=mo2, no=[vos; pos])`, with `mo2 = max(mo, maximum(vos), maximum(pos))` and `po2 = max(po, maximum(pos))` |

The v2 calls in the right column give exactly the same monomials as the v1 calls.

## Types and constructors

`TPS64` and `ComplexTPS64` are now two types, so that `TPS64` can be a subtype of `Real`. `TPS{D}` is either of them. See [`TPS64`, `ComplexTPS64`](@ref tps).

| v1                                      | v2                                                                   |
| :--------------------                   | :--------------------                                                |
| `TPS{Float64,D}`, `TPS64{D}`            | `TPS64{D}`                                                           |
| `TPS{ComplexF64,D}`, `ComplexTPS64{D}`  | `ComplexTPS64{D}`                                                    |
| `TPS{T,D}` in generic code              | `TPS{D}` in signatures, `GTPSA.tpstype(T, D)` for the type of a number type `T` |
| `TPS(x)`, `TPS{Float64}(x)`             | `TPS64(x)`, or `ComplexTPS64(x)` for a complex `x`                   |
| `TPS64(use=d)`, `TPS64(x, use=d)`       | `TPS64(d)`, `TPS64(x, d)`                                            |
| `TPS64(t, use=d)`                       | `TPS64(t, d)`                                                        |
| `use=t` (the `Descriptor` of a `TPS` `t`) | `GTPSA.getdesc(t)`                                                 |
| `TPS{d}(x)`                             | `TPS64{d}(x)`                                                        |
| `TPS64 <: Number`                       | `TPS64 <: Real`                                                      |

`TPS64` and `ComplexTPS64` are immutable structs holding the memory of the C struct (the coefficients are still mutable: `t[1] = 2` and the in-place functions work as before). A `TPS` is one allocation (was two; two for large `TPS`s) and has no finalizer.

`Array{TPS64}(undef, n)` and `TPS64[a, b]` now give arrays with the abstract element type `TPS64`, as for any parametric type. `zeros(TPS64, n)` and `ones(TPS64, n)` still give `Vector{TPS64{GTPSA.Dynamic}}`, and `TPS64{GTPSA.Dynamic}[a, b]` gives a concrete element type.

## Variables, parameters and monomials

`params` is renamed to `prms` (MAD-NG's abbreviation), because `params` is exported by other packages (`BenchmarkTools.jl`, `Distributions.jl`, `Flux.jl`). The macros `@vars` and `@params` are replaced by functions. `vars`, `prms` and `mono` take the `Descriptor` first (`d` for dynamic, `Val(d)` for static resolution) and return `TPS64`s. See [`vars`, `prms`](@ref varsparams).

| v1                                      | v2                                                                   |
| :--------------------                   | :--------------------                                                |
| `vars(d)`, `params(d)`                  | `vars(d)`, `prms(d)`                                                 |
| `complexvars(d)`, `complexparams(d)`    | `complex.(vars(d))`, `complex.(prms(d))`                             |
| `@vars(d)`, `@params(d)`                | `vars(Val(d))`, `prms(Val(d))`                                       |
| `@vars(d, complex=true)`                | `complex.(vars(Val(d)))`                                             |
| `@vars(d, dynamic=true)`                | `vars(d)`                                                            |
| `mono(i, use=d)`                        | `mono(d, i)`                                                         |
| `mono(TPS64{d}, i)`                     | `mono(Val(d), i)`                                                    |
| `complexmono(i)`, `mono(ComplexTPS64, i)` | `complex(mono(i))`                                                   |

## Monomial indexing

An index means the same in `t[...]`, `par`, `deriv` and `mono`: an integer is the monomial index (in `par` and `deriv` a variable), a tuple or vector is the orders, and pairs (no longer in a tuple or vector) are variable => order. `param` and `params` are replaced by `prms`. See [Monomial Indexing](@ref monoindex) and [Slicing and `par`](@ref slice).

| v1                                      | v2                                                                   |
| :--------------------                   | :--------------------                                                |
| `t[[1=>2, 3=>1]]`, `t[(1=>2, 3=>1)]`    | `t[1=>2, 3=>1]`                                                      |
| `t[[1=>2], params=[1=>1]]`              | `t[1=>2, prms=1=>1]` (several as `prms=(1=>1, 2=>1)`)                |
| `t[param=1]`, `t[:, param=1]`           | `t[prms=1=>1]`, `t[:, prms=1=>1]`                                    |
| `t[[1=>2, :]]`                          | `t[1=>2, :]`                                                         |
| `par(t, [1=>2])`, `par(t, param=1)`     | `par(t, 1=>2)`, `par(t, prms=1=>1)`                                  |
| `deriv(t, [1=>2])`, `deriv(t, param=1)` | `deriv(t, 1=>2)`, `deriv(t, prms=1=>1)`                              |
| `t[1:3]`                                | `[t[i] for i in 1:3]`                                                |
| `include_params=true`                   | `include_prms=true` (the default, see below)                         |

**`t[v]` for a vector `v` that is not a `Vector` (e.g. an `SVector` or a view) was the coefficients with the monomial indices `v`. It is now the coefficient of the monomial with the orders `v`, as for a `Vector`.** `par` with a tuple of orders, `par(t, (2,0,1))`, now includes all orders of the variables and parameters not specified, as with a vector. `t[i] = v` with vectors `i` and `v` is removed.

## Comparisons

The comparison operators now work as for the `Dual` numbers of `ForwardDiff.jl`:

| Operator                  | v1                         | v2                                                      |
| :--------------------     | :--------------------      | :--------------------                                   |
| `==`                      | scalar parts               | all coefficients                                        |
| `isequal`                 | all coefficients           | all coefficients                                        |
| `<`, `<=`, `isless`       | scalar parts               | all coefficients, in order of the monomial index (the scalar part first) |
| `≈`                       | scalar parts               | not overloaded: the scalar parts, and the other coefficients if both scalar parts are zero |
| `hash`                    | not defined                | that of the scalar part                                 |

To compare only the scalar parts, use `scalar(a) == scalar(b)`. Comparing `TPS`s with different `Descriptor`s is an error. `<` and `isless` are not defined for `ComplexTPS64`, as for `Complex`.

## `@FastGTPSA` is `@FastTPSA`

- The macros are `@FastTPSA`/`@FastTPSA!` of TPSAInterface.jl (a dependency of GTPSA, which exports them; `@FastGTPSA`/`@FastGTPSA!` are aliases). They work for the TPSs of any package implementing TPSAInterface.
- For any other type the expression is evaluated exactly as written: the leaves (variables, indexing, calls of other functions) are evaluated first, from left to right, and the type decides at compile time whether the operations use the temporaries. (Before, every operation went through a wrapper function, also for numbers.)
- The temporaries are owned by each task, so the macros can be used in any number of tasks and threads. The first evaluation in a task allocates the temporaries it needs. After an error, the temporaries are given back.
- Broadcasted expressions (with `f.(x)`, `.+`, `.=` or `@.`) are no longer rewritten: they are evaluated as usual.
- `TPS64 <: TPSAInterface.AbstractRealTPS` and `ComplexTPS64 <: TPSAInterface.AbstractComplexTPS`.

## Other changes

- `one` of a matrix of `TPS`s is the identity matrix, and `inv` of a matrix of `TPS`s is the matrix inverse. On a vector of `TPS`s (a map), `one` and `inv` are unchanged.
- `GTPSA.gradient`, `GTPSA.jacobian`, `GTPSA.jacobiant`, `GTPSA.hessian` (and their in-place versions) include the derivatives with respect to the parameters by default (`include_prms=true`; was `include_params=false`).
- `inv` of a map with parameters includes their effect (it was wrong unless the result passed to `inv!` had the parameters in its last components), and returns the parameters in these components.
- `translate` takes one value per variable (parameters are not translated; with parameters it always was an error).
- The result of any in-place function can also be one of its arguments, except for `GTPSA.slice!` and `GTPSA.par!`. `compose!`, `inv!`, `translate!`, `evaluate!` and `fgrad!` refused it.
- `TPS64(t, d)` and `setTPS!(t, t1, change=true)` also accept a `Descriptor` with another number of variables and parameters; terms that it does not have are dropped.
- The options `tmp_mono` and `unsafe_fast` of `GTPSA.hessian!` are removed (it neither allocates nor needs them).
- Errors of the C library (e.g. `inv` of a `TPS` with a zero scalar part, invalid arguments) throw a `GTPSA.GTPSAError` instead of exiting Julia.
- `GTPSA.show_eps` defaults to `1e-14`, as in MAD-NG (was `eps(Float64)`). The unused globals `GTPSA.show_sparse` and `GTPSA.show_header` are removed.
- Julia v1.10 or later is required.
