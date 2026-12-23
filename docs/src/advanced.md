# Advanced Usage
## [Static and Dynamic `Descriptor` Resolution](@id descmodes)

A constructed `TPS` must correspond to some previously defined `Descriptor`. Two "modes" of the `TPS` type may be constructed to determine how the `Descriptor` to use is resolved.  Generally, we recommend using dynamic resolution, both so that code can be precompiled and binaries kept small. 

1. **Dynamic `Descriptor` resolution:** The `Descriptor` is stored in each `TPS`, and is passed to the constructor or inferred from the arguments. A non-constant global variable `GTPSA.desc_current` stores the most recently-defined `Descriptor` to use if no `Descriptor` is passed or inferrable. `GTPSA.desc_current` can also be set manually at any time by the user.

| Ctor Call                     | Descriptor                                                      |
| :-------------------          | :--------------------------------------------                   |
| `TPS64()`                     | `GTPSA.desc_current`                                            |
| `TPS64(descriptor)`           | `descriptor`                                                    |
| `TPS64(number)`               | `GTPSA.desc_current`                                            |
| `TPS64(number, descriptor)`   | `descriptor`                                                    |
| `TPS64(tps)`                  | That of `tps` (and its resolution mode)                         |
| `TPS64(tps, descriptor)`      | `descriptor` (copies + changes `Descriptor`!)                   |

The same applies to `ComplexTPS64`. The created type will be `TPS64{GTPSA.Dynamic}` or `ComplexTPS64{GTPSA.Dynamic}`. Dynamic `Descriptor` resolution will always be type stable, as the `Descriptor` for each `TPS` is not stored in the type definition. E.g., one can have an array with elements of the concrete type `TPS64{GTPSA.Dynamic}` even though the individual `TPS`s in the array may have differing `Descriptor`s. Another example is typing the field of a struct as `TPS64{GTPSA.Dynamic}`, so that field can contain `TPS`s of different `Descriptor`s in a type-stable fashion. For calls such as `zeros(TPS64, N)` or `TPS64(5.0)`, only `GTPSA.desc_current` can be used. The same holds for every conversion of a number by the type alone: `convert(TPS64, 1.0)`, `oftype(t, 1.0)`, `zero(TPS64)`, and arrays built from TPSs and numbers, e.g. `[t, 1.0]` (the number is converted to the common element type). If another `Descriptor` was defined since `t`'s, such a number has a different `Descriptor` than `t` and operations between them throw an error. Functions with TPSs and numbers (arithmetic, comparisons, `max`, `min`, `clamp`, `muladd`, `isapprox`, ...) give the number the `Descriptor` of the TPS; with static resolution the type itself has the `Descriptor`.

Note that static `Descriptor` resolution has no knowledge of `GTPSA.desc_current`, nor can a `Descriptor` be passed to its constructors.

2. **Static `Descriptor` resolution:** The `Descriptor` is stored explicitly in the `TPS` type:

| Ctor Call                     | Descriptor                                                     |
| :-------------------          | :--------------------------------------------                  |
| `TPS64{descriptor}([number])` | `descriptor`                                                   |
| `TPS64{descriptor2}(tps)`     | `descriptor2` (copies + changes `Descriptor`!)                 |  

The same applies to `ComplexTPS64`. The created type will be `TPS64{descriptor}` or `ComplexTPS64{descriptor}`. Care must be taken with static `Descriptor` resolution to ensure type-stability, and in some cases it may not be possible. However, static resolution has the benefit that the `Descriptor` is stored explicitly in the type. Calls such as `zeros(TPS64{descriptor}, N)` can be made ensuring the `Descriptor` of the output is correct.

## Parameters
GTPSA allows one to explicitly distinguish between *variables* and *parameters*. Generally, a variable would be a dependent variable in a differential equation, and a parameter would be variations in something defining or influencing the system (for example, in a harmonic oscillator with restoring constant ``k``, a "parameter" in the context of `GTPSA.jl` would be ``\Delta k``).

The variables part and the parameters part of a monomial are truncated separately: the variables part at the order `vo`, and the parameters part at the **parameter order** `po`. The whole monomial is truncated at the total order `to`, which is `vo+po` by default. Monomials with two or more parameters (cross terms) are truncated at `ko`, which is 1 by default. This is best shown with an example.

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
d2 = Descriptor(2, 2; no=[1, 2]) # Variable truncation orders [1, 2] and vo=2
d3 = Descriptor(2, 3; no=[1, 2]) # Variable truncation orders [1, 2] and vo=3
```

Individual truncation orders for the parameters may be specified too, in `no` after those of the variables. The parameters part of a monomial is treated separately, truncated at the parameter order always.

**Example: allowed monomials for a GTPSA with one variable to order 1, two parameters with individual truncation orders [1,1], and different parameter orders (the total order is the default `vo+po`):**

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
