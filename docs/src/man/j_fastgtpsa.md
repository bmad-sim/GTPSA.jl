# [`@FastTPSA`/`@FastTPSA!` Macros](@id fastgtpsa)
*Speed up evaluation of expressions containing TPSs, transparent to other types*

The thread-safe macros `@FastTPSA`/`@FastTPSA!` of [TPSAInterface.jl](https://github.com/bmad-sim/TPSAInterface.jl), exported by GTPSA, can be used to speed up evaluation of expressions that may contain `TPS`s (`@FastGTPSA`/`@FastGTPSA!` are aliases). **For any other type the expression is evaluated exactly as written (only that code is compiled), so they can be prepended to any existing expressions while still maintaining type-generic code.** The operations (`+`, `-`, `*`, `/`, `^` and the elementary functions) use a stack of temporaries owned by the current task for the temporaries generated during evaluation of the expression; everything else (variables, indexing, calls of other functions) is evaluated first, from left to right. Neither macro uses any `-ffast-math` business (so still IEEE compliant). Tasks and threads never share their temporaries.

The first macro, `@FastTPSA` can be prepended to an expression following assignment (`=`, `+=`, etc) to only construct one `TPS` (which requires one allocation), instead of a `TPS` for every temporary:

```@repl
using GTPSA, BenchmarkTools

d = Descriptor(3, 7);  Δx = vars(d);

@btime $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im;

@btime @FastTPSA $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im;

y = rand(3); # transparent to non-TPS types

@btime $y[1]^3*sin($y[2])/log(2+$y[3])-exp($y[1]*$y[2])*im;

@btime @FastTPSA $y[1]^3*sin($y[2])/log(2+$y[3])-exp($y[1]*$y[2])*im;
```

The second macro, `@FastTPSA!` can be prepended to the LHS of an assignment, and will fill a preallocated `TPS` with the result of an expression. `@FastTPSA!` will calculate a `TPS` expression with _zero_ allocations, and will still have no impact if a non-TPS type is used. The only requirement is that all symbols in the expression are defined:

```@repl
using GTPSA, BenchmarkTools # hide
d = Descriptor(3, 7); Δx = vars(d); # hide

t = ComplexTPS64(); # pre-allocate

@btime @FastTPSA! $t = $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im; 

y = rand(3); @gensym z; # transparent to non-TPS types

@btime @FastTPSA! $z = $y[1]^3*sin($y[2])/log(2+$y[3])-exp($y[1]*$y[2])*im;
```

Both `@FastTPSA` and `@FastTPSA!` can also be prepended to a block of code, in which case they are applied to each assignment in the block:

```@repl
using GTPSA, BenchmarkTools # hide
d = Descriptor(3, 7); Δx = vars(d);

y = rand(3);

@btime @FastTPSA begin
        t1 = $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im;
        t2 = $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im;
        z  = $y[1]^3*sin($y[2])/log(2+$y[3])-exp($y[1]*$y[2])*im;
       end;

t3 = ComplexTPS64(); t4 = ComplexTPS64(); @gensym w;

@btime @FastTPSA! begin
        $t3 = $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im;
        $t4 = $Δx[1]^3*sin($Δx[2])/log(2+$Δx[3])-exp($Δx[1]*$Δx[2])*im;
        $w  = $y[1]^3*sin($y[2])/log(2+$y[3])-exp($y[1]*$y[2])*im;
       end;

```

Broadcasted, vectorized expressions (with `f.(x)`, `.+`, `.=` or `@.`) are not rewritten by the macros: they are evaluated as usual, creating a new `TPS` for every temporary.

If an error is thrown during the evaluation of an expression, the temporaries it took are given back. [`GTPSA.checktemps`](@ref) and [`GTPSA.cleartemps!`](@ref) check and reset the stack of the current task.

Without using the macro, each time an operation is performed using a TPS, a new TPS is dynamically-allocated containing the result. For example in the above expression, the calculation of `sin(Δx[2])` creates a new TPS, and the calculation of `Δx[1]^3` also creates a new TPS. The multiplication of these two resulting TPSs creates a new TPS, and so on until a TPS containing the full result of the evaluated expression is obtained. The intermediate TPSs that must be created to evaluate the expression are referred to as *temporaries*, because they only exist temporarily. Julia's garbage collector notices when the dynamically-allocated temporaries are no longer in scope, and cleans up that memory when it decides it's a good time to. This process can cause slowdowns in performance critical code however, especially in more complicated expressions where a lot of temporaries are created.

Both `@FastTPSA` and `@FastTPSA!` basically tell the code to instead use a stack of TPSs owned by the current task for the temporaries during evaluation of the expression. The stack is allocated the first time an expression needs it, and reused afterwards, so there is no dynamic memory allocation; for `@FastTPSA`, the number of allocations is reduced to one (which is one single `TPS`), and for `@FastTPSA!` the number of allocations is zero.

The speedup of using the macro can be quite significant. See our [example](https://github.com/bmad-sim/GTPSA.jl/blob/main/benchmark/track.jl), where we observe a x2 speedup at 2nd order. 

## Documentation
`@FastTPSA` and `@FastTPSA!` are documented in TPSAInterface.jl.
```@docs
@FastGTPSA
@FastGTPSA!
GTPSA.cleartemps!
GTPSA.checktemps
```