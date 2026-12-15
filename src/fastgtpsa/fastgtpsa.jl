# 1. Apply other macros to expression first
# taken from https://jkrumbiegel.com/pages/2022-08-09-composing-macros/
function apply_macro(exp)
  if exp isa Expr && exp.head == :macrocall
      exp.args[3] = apply_macro(exp.args[3])
      return macroexpand(@__MODULE__, exp, recursive = false)
  else
      return exp
  end
end

# 2. Broadcasting is not supported: expressions containing it (f.(x), .+, .=, ...) are left 
# as they are
isdotted(x::Symbol) = (s = string(x); length(s) > 1 && s[1] == '.')
isdotted(x::Expr) = isdotted(x.head) || (x.head == :. && Meta.isexpr(x.args[end], :tuple)) ||
                    any(isdotted, x.args)
isdotted(x) = false

# 3. Munge expression :(+, a, b, c, d) to be :(+, (+, (+, a, b), c), d)
# so temporaries push/pop handled correctly
function munge_expr(expr; inplace::Bool = false)
  if !inplace; expr = deepcopy(expr); end

  if (expr.args[1] == :+ || expr.args[1] == :*) && length(expr.args) > 3
    stub = deepcopy(expr)
    pop!(stub.args)  # d removed in above example
    expr.args = [expr.args[1], stub, expr.args[end]]
  end

  # Recursively call this routine for each element in args array if the arg is an Expr.
  for arg in expr.args
    if typeof(arg) == Expr; arg = munge_expr(arg, inplace = true); end
  end

  return expr
end

# 4. Change functions symbols to temporary types
function change_functions(expr::Expr)
  fcns = [:unit, :sqrt, :exp, :log, :sin, :cos, :tan, :cot, :sinh, :cosh, :tanh, :inv, :coth, 
          :asin, :acos, :atan, :acot, :asinh, :acosh, :atanh, :acoth, :erf, :erfc, :sinc, :sincu, 
          :sinhc, :sinhcu, :asinc, :asincu, :asinhc, :asinhcu, :csc, :csch, :acsc, :acsch, :sec, :sech, :asec, :asech, 
          :conj, :rect, :real, :imag, :angle, :abs, :atan, :polar, :complex, :zero, :one,
          :norm, :normTPS]

  function map_to_temp(fun::Symbol)
      if fun == :+
        return :(GTPSA.:±)  # \pm  (allowed as unary operator)
      elseif fun == :-
        return :(GTPSA.:∓)  # \mp  (allowed as unary operator)
      elseif fun == :*
        return :(GTPSA.:⨰)  # \dottimes
      elseif fun == :/
        return :(GTPSA.:⨱)  # \timesbar
      elseif fun == :^
        return :(GTPSA.:⤊)  # \Uuparrow
      elseif fun in fcns
        return :(GTPSA.$(Symbol("__t_" * string(fun))))
      else
        return fun
      end
  end

  for i in eachindex(expr.args)
    if expr.args[i] isa Expr
      if expr.args[i].head == :call && !(expr.args[i].args[1] in [fcns..., :+, :-, :*, :/, :^] )# || !(expr.args[i].args[1] in __t_fcns))
        # IGNORE! external fcn call
        continue
      else
        # keep going, compatible fcn call
        change_functions(expr.args[i])
      end
    elseif expr.args[i] isa Symbol
      expr.args[i] = map_to_temp(expr.args[i])
    end
  end

  return expr
end


"""
    @FastGTPSA(expr_or_block)

Macro to speed up evaluation of mathematical expressions containing TPSs.
The temporaries generated during evaluation of the expression are drawn 
from a stack of temporaries owned by the current task, reducing the number 
of heap allocations to 2 (which is for a single TPS) for the result. 
@FastGTPSA is completely transparent to all other types, so it can be 
prepended to expressions while still maintaining type-generic code.

```julia-repl
julia> using GTPSA, BenchmarkTools

julia> d = Descriptor(3,7); Δx = vars(d);

julia> t = @btime \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
  3.047 μs (20 allocations: 12.47 KiB)

julia> t = @btime @FastGTPSA \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
  2.458 μs (2 allocations: 2.05 KiB)
```

`@FastGTPSA` can also be prepended to a block of code, in which case it 
is applied after every `=` sign in the block: 

```julia-repl
julia> @btime @FastGTPSA begin
       t1 = \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
       t2 = \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
       a = t1+t2
       L = 5+3*exp(7)
       end
  5.292 μs (6 allocations: 6.14 KiB)
```

Broadcasted expressions (with `f.(x)`, `.+` or `@.`) are not rewritten: 
they are evaluated as usual.
"""
macro FastGTPSA(expr_or_block)
  if expr_or_block isa Expr && expr_or_block.head == :block
    block = MacroTools.postwalk(esc(expr_or_block)) do x
      if !(@capture(x, lhs_ = @FastGTPSA(rhs_))) && @capture(x, lhs_ = rhs_) 
        return  :($(lhs) = @FastGTPSA($(rhs)))
      elseif @capture(x, lhs_ += rhs_)
        return  :($(lhs) = @FastGTPSA($(lhs) + $(rhs)))
      elseif @capture(x, lhs_ -= rhs_)
        return  :($(lhs) = @FastGTPSA($(lhs) - $(rhs)))
      elseif @capture(x, lhs_ *= rhs_)
        return  :($(lhs) = @FastGTPSA($(lhs) * $(rhs)))
      elseif @capture(x, lhs_ /= rhs_)
        return  :($(lhs) = @FastGTPSA($(lhs) / $(rhs)))
      elseif @capture(x, lhs_ ^= rhs_)
        return  :($(lhs) = @FastGTPSA($(lhs) ^ $(rhs)))
      else
        return x
      end
    end
    return block
  elseif expr_or_block isa Expr && expr_or_block.head != :tuple # We need to ignore tuples
    expr = apply_macro(expr_or_block)
    isdotted(expr) && return esc(expr)
    expr = esc(expr)
    expr = munge_expr(expr)
    expr = change_functions(expr)
    return :(to_TPS($expr))
  else
    return :($(esc(expr_or_block)))
  end
end 

"""
    @FastGTPSA!(expr_or_block)

Macro to speed up evaluation of mathematical expressions that may contain
assignment to pre-allocated `TPS`s. The temporaries generated during 
evaluation of the expression are drawn from a stack of temporaries owned 
by the current task. With this macro, the number of heap allocations during 
evaluation of expressions containing `TPS`s is 0, and it is fully transparent 
to non-TPS types.

This macro supports assignment using `=`, `+=`, `-=`, `*=`, `/=`, and `^=`.

**Important:** The symbols must be defined prior to calling the macro 
regardless of whether or not the type is a `TPS`:

```julia-repl
julia> using GTPSA, BenchmarkTools

julia> d = Descriptor(3,7); Δx = vars(d); 

julia> t = ComplexTPS64(); # Pre-allocate

julia> @btime @FastGTPSA! \$t = \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
  2.653 μs (0 allocations: 0 bytes)

julia> @btime @FastGTPSA! \$t ^= \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
  4.196 μs (0 allocations: 0 bytes)

julia> y = rand(3); z = 2; # transparent to non-TPS types 

julia>  @btime @FastGTPSA! \$z = \$y[1]^3*sin(\$y[2])/log(2+\$y[3])-exp(\$y[1]*\$y[2])*im;
  8.875 ns (0 allocations: 0 bytes)
```

Like `@FastGTPSA`, `@FastGTPSA!` can prepended to a block of code, in 
which case it is applied before every line in the block containing assignment:

```julia-repl
julia> t1 = zero(ComplexTPS64); t2 = zero(ComplexTPS64); z = 0; 

julia> @btime @FastGTPSA! begin
       \$t1 = \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
       \$t2 -= \$Δx[1]^3*sin(\$Δx[2])/log(2+\$Δx[3])-exp(\$Δx[1]*\$Δx[2])*im;
       \$z += 7
       end
  5.104 μs (0 allocations: 0 bytes)
```

Broadcasted expressions and assignments (with `f.(x)`, `.+`, `.=` or `@.`) 
are not rewritten: they are evaluated as usual.
"""
macro FastGTPSA!(expr_or_block)
  if expr_or_block.head == :block
    MacroTools.postwalk(esc(expr_or_block)) do x
      if @capture(x,  for i_ in range_ body_ end) 
        error("for loops are not currently supported within a @FastGTPSA! block. Please use a while loop")
      else
        return x
      end
    end
    block = MacroTools.postwalk(esc(expr_or_block)) do x
      if @capture(x,  lhs_ = rhs_) 
        return :(@FastGTPSA! $(lhs) = $(rhs))
      elseif @capture(x, lhs_ += rhs_) 
        return :(@FastGTPSA! $(lhs) += $(rhs))
      elseif @capture(x, lhs_ -= rhs_) 
        return :(@FastGTPSA! $(lhs) -= $(rhs))
      elseif @capture(x, lhs_ *= rhs_) 
        return :(@FastGTPSA! $(lhs) *= $(rhs))
      elseif @capture(x, lhs_ /= rhs_) 
        return :(@FastGTPSA! $(lhs) /= $(rhs))
      elseif @capture(x, lhs_ ^= rhs_) 
        return :(@FastGTPSA! $(lhs) ^= $(rhs))
      else
        return x
      end
    end
    return block
  else
    expr = apply_macro(expr_or_block)
    isdotted(expr) && return esc(expr)
    expr = esc(expr)
    lhs = esc(expr.args[1].args[1])
    rhs = esc(expr.args[1].args[2])
    rhs = munge_expr(rhs)
    rhs = change_functions(rhs)

    op! = false
    if expr.args[1].head == :(=)
      op! = nothing
    elseif expr.args[1].head == :(+=)
      op! = add!
    elseif expr.args[1].head == :(-=)
      op! = sub!
    elseif expr.args[1].head == :(*=)
      op! = mul!
    elseif expr.args[1].head == :(/=)
      op! = div!
    elseif expr.args[1].head == :(^=)
      op! = pow!
    end

    if op! != false
      return :( if $lhs isa TPS
                  to_TPS!($lhs, $rhs, $op!)
                else
                  $(expr)
                end)
    end

    return :($(esc(expr)))
  end
end 

function to_TPS(t1::TempTPS{T,D}) where {T,D}
  t = tpstype(T, D)(t1.p.d, getmo(t1))
  copy!(t,t1)
  rel_temp!(t1)
  return t
end

function to_TPS!(t::TPS, t1, op!)
  if isnothing(op!)
    if t1 isa TPS || t1 isa TempTPS
      copy!(t,t1)
    else
      clear!(t)
      seti!(t, 0, 0, t1)
    end
  else
    (op!)(t,t,t1)
  end

  if t1 isa TempTPS
    rel_temp!(t1)
  end
  return t
end

# Fallback for non-TPS types
to_TPS(a) = a