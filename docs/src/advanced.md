# Advanced Usage
## [Static and Dynamic `Descriptor` Resolution](@id descmodes)

A constructed `TPS` must correspond to some previously defined `Descriptor`. Two "modes" of the `TPS` type may be constructed to determine how the `Descriptor` to use is resolved.  Generally, we recommend using dynamic resolution, both so that code can be precompiled and binaries kept small. 

1. **Dynamic `Descriptor` resolution:** The `Descriptor` is inferred at runtime, based on the passed arguments. A non-constant global variable `GTPSA.desc_current` stores the most recently-defined `Descriptor` to use if no `Descriptor` is inferrable. `GTPSA.desc_current` can also be set manually at any time by the user. Alternatively, the `Descriptor` to use can be provided to the `use` keyword argument of a `TPS` constructor.

| Ctor Call                                | Descriptor                                                      |
| :-------------------                     | :--------------------------------------------                   |
| `TPS()`                                  | `GTPSA.desc_current`                                            |
| `TPS(use=descriptor)`                    | `descriptor`                                                    |
| `TPS(use=tps1)`                          | That of `tps1`                                                  |
| `TPS(tps)`                               | That of `tps`                                                   |
| `TPS(number)`                            | `GTPSA.desc_current`                                            |
| `TPS(number, use=(descriptor or tps1) )` | `descriptor` or that of `tps1`                                  |
| `TPS(tps, use=(descriptor or tps1) )`    | `descriptor` or that of `tps1` (copies + changes `Descriptor`!) |

The same applies for all of the above constructor calls with the constructors `TPS64(...)` and `ComplexTPS64(...)`. The created type will be a `TPS{T,GTPSA.Dynamic} where {T<:Union{Float64,ComplexF64}}`. Dynamic `Descriptor` resolution will always be type stable, as the `Descriptor` for each `TPS` is not stored in the type definition. E.g., one can have an array with elements of the concrete type `TPS{T,GTPSA.Dynamic}` even though the individual `TPS`s in the array may have differing `Descriptor`s. Another example is typing the field of a struct as `TPS{T,GTPSA.Dynamic}`, so that field can contain `TPS`s of different `Descriptor`s in a type-stable fashion. However, with dynamic `Descriptor` resolution the `use` kwarg must be specified if the `Descriptor` is both not inferrable nor `GTPSA.desc_current` is the desired `Descriptor`. For calls such as `zeros(TPS64, N)` or `TPS64(5.0)`, only `GTPSA.desc_current` can be inferred.

Note that static `Descriptor` resolution has no knowledge of `GTPSA.desc_current`, nor is the `use` kwarg allowed.

2. **Static `Descriptor` resolution:** The `Descriptor` is stored explicitly in the `TPS` type:

| Ctor Call                                | Descriptor                                                     |
| :-------------------                     | :--------------------------------------------                  |
| `TPS{descriptor}([number])`              | `descriptor`                                                   |
| `TPS{descriptor2}(::TPS{T,descriptor1})` | `descriptor2` (copies + changes `Descriptor`!)                 |  
| `TPS(::TPS{T,descriptor})`               | `descriptor`                                                   |

The same applies for all of the above constructor calls with the constructors `TPS64{...}(...)` and `ComplexTPS64{...}(...)`. The created type will be a `TPS{T,descriptor} where {T<:Union{Float64,ComplexF64}}`. Care must be taken with static `Descriptor` resolution to ensure type-stability, and in some cases it may not be possible. However, static resolution has the benefit that the `Descriptor` is stored explicitly in the type. Calls such as `zeros(TPS64{descriptor}, N)` can be made ensuring the `Descriptor` of the output is correct.

## Parameters
GTPSA allows one to explicitly distinguish between *variables* and *parameters*. Generally, a variable would be a dependent variable in a differential equation, and a parameter would be variations in something defining or influencing the system (for example, in a harmonic oscillator with restoring constant ``k``, a "parameter" in the context of `GTPSA.jl` would be ``\Delta k``).

The variables part and the parameters part of a monomial are truncated separately: the variables part at the order `mo`, and the parameters part at the **parameter order** `po`. The whole monomial is truncated at the total order `to`, which is `mo+po` by default. Monomials with two or more parameters (cross terms) are truncated at `ko`, which is 1 by default. This is best shown with an example.

**Example: allowed monomials for GTPSA with one variable to order 2, two parameters, total order 2, and varying parameter orders:**

| Exponents | `po=1` | `po=2` | `po=2, ko=2` |
| :-------: | :-----------: | :-----------: | :-----------: |
| ``1\quad \| \quad 0 \quad 0``  |       ✅      |       ✅      |       ✅      |
| ``0\quad \| \quad 1 \quad 0``  |       ✅      |       ✅      |       ✅      |
| ``0\quad \| \quad 0 \quad 1``  |       ✅      |       ✅      |       ✅      |
| ``2\quad \| \quad 0 \quad 0``  |       ✅      |       ✅      |       ✅      |
| ``1\quad \| \quad 1 \quad 0``  |       ✅      |       ✅      |       ✅      |
| ``0\quad \| \quad 2 \quad 0``  |       ❌      |       ✅      |       ✅      |
| ``1\quad \| \quad 0 \quad 1``  |       ✅      |       ✅      |       ✅      |
| ``0\quad \| \quad 1 \quad 1``  |       ❌      |       ❌      |       ✅      |
| ``0\quad \| \quad 0 \quad 2``  |       ❌      |       ✅      |       ✅      |

We can define these three GTPSA `Descriptor`s respectively with:

```@repl
using GTPSA;  #hide
Descriptor(1, 2; np=2, po=1, to=2)
Descriptor(1, 2; np=2, po=2, to=2)
Descriptor(1, 2; np=2, po=2, ko=2, to=2)
```

## [Custom Truncation Orders](@id cto)
GTPSA allows for significant customization in the truncation of specific variables within a monomial of the truncated power series (TPS). One can specify individually the truncation orders for each variable in a truncated power series, as well as the maximum truncation order for an entire monomial in the TPS. This is best shown with an example:

Suppose we'd like to express a function ``f(x_1,x_2)`` as a truncated power series, and keep only terms that are up to 1st-order in ``\Delta x_1`` but up to 2nd order in ``\Delta x_2``; basically, we should not have any monomials where ``\Delta x_1`` has an exponent > 1, nor any monomials where ``\Delta x_2`` has an exponent > 2. GTPSA allows one to select the **individual truncation orders** for variables in a monomial in this manner. The next question to consider is the truncation order for the entire monomial; in the above example, note that the 3rd-order term ``\Delta x_1\Delta x_2^2`` follows the rules we layed out so far. But what if we'd also like to truncate all monomials with order 3 and above, and not allow this monomial? This can be achieved by setting the truncation order `mo` equal to 2. `mo` is raised to the largest individual truncation order if it is lower, and has no effect above the sum of the individual truncation orders. If individual truncation orders are not specified, then they are all equal to `mo`.

**Example: allowed monomials for a GTPSA with two variables, individual variable truncation orders [1,2], and different maximum truncation orders:**

| Exponents | Max Order = 2 | Max Order = 3 |
| :-------: | :-----------: | :-----------: |
|  ``1\quad 0``  |       ✅      |       ✅      |
|  ``0\quad 1``  |       ✅      |       ✅      |
|  ``2\quad 0``  |       ❌      |       ❌      |
|  ``1\quad 1``  |       ✅      |       ✅      |
|  ``0\quad 2``  |       ✅      |       ✅      |
|  ``3\quad 0``  |       ❌      |       ❌      |
|  ``2\quad 1``  |       ❌      |       ❌      |
|  ``1\quad 2``  |       ❌      |       ✅      |
|  ``0\quad 3``  |       ❌      |       ❌      |

We can define these two GTPSA `Descriptor`s respectively with:

```@repl
using GTPSA;  #hide
d2 = Descriptor(2, 2; no=[1, 2]) # Variable truncation orders [1, 2] and mo=2
d3 = Descriptor(2, 3; no=[1, 2]) # Variable truncation orders [1, 2] and mo=3
```

Individual truncation orders for the parameters may be specified too, in `no` after those of the variables. The parameters part of a monomial is treated separately, truncated at the parameter order always.

**Example: allowed monomials for a GTPSA with one variable to order 1, two parameters with individual truncation orders [1,1], and different parameter orders (the total order is the default `mo+po`):**

| Exponents | `po=1` | `po=2, ko=2` |
| :-------: | :-----------: | :-----------: |
|  ``0\quad \| \quad 1 \quad 0``  |       ✅      |       ✅      |
|  ``0\quad \| \quad 0 \quad 1``  |       ✅      |       ✅      |
|  ``0\quad \| \quad 1 \quad 1``  |       ❌      |       ✅      |
|  ``1\quad \| \quad 1 \quad 0``  |       ✅      |       ✅      |
|  ``1\quad \| \quad 0 \quad 1``  |       ✅      |       ✅      |
|  ``1\quad \| \quad 1 \quad 1``  |       ❌      |       ✅      |
(Note: many monomials are excluded for brevity in the above table)

We can define these two GTPSA `Descriptor`s respectively with:

```julia
dp1 = Descriptor(1, 1; np=2, po=1, no=[1, 1, 1])
dp2 = Descriptor(1, 1; np=2, po=2, ko=2, no=[1, 1, 1])
```
