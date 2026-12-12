# GenOpt.jl

[![Build Status](https://github.com/blegat/GenOpt.jl/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/blegat/GenOpt.jl/actions?query=workflow%3ACI)
[![codecov](https://codecov.io/gh/blegat/GenOpt.jl/branch/main/graph/badge.svg)](https://codecov.io/gh/blegat/GenOpt.jl)

Pack groups of similar constraints of sum of similar terms into lightweight generators.
The ExaModels extension passes these generators to
[ExaModels](https://github.com/exanauts/ExaModels.jl) to accelerate automatic
differentiation on CPU or GPU.
See the [presentation at JuMP-dev 2025](https://jump.dev/meetings/jumpdev2025/).

## License

`GenOpt.jl` is licensed under the [MIT license](https://github.com/blegat/GenOpt.jl/blob/main/LICENSE.md).

## Installation

Install GenOpt as follows:
```julia
import Pkg
Pkg.add("GenOpt")
```

## Use with JuMP

Use `container = ConstraintGroup` to group indexed constraints.
```julia
using GenOpt
@constraint(
    model,
    [i in 1:n],
    x[1, i] == x0[i],
    container = ConstraintGroup,
)
```
To create a grouped sum, use `lazy_sum` as follows:
```julia
@objective(
    model,
    Min,
    lazy_sum(0.5 * R[j] * (u[i, j]^2) for i in 1:N, j in 1:p),
)
```
## Solve polynomial models with HiGHS

Register the generator and scalar polynomial bridges to use affine and
quadratic lazy sums with HiGHS:

```julia
using JuMP, GenOpt
import HiGHS

model = Model(HiGHS.Optimizer)
add_bridge(model, GenOpt.FunctionGeneratorBridge)
add_bridge(model, GenOpt.PolynomialFunctionBridge)
@variable(model, x[1:4])
@constraint(model, [i in 1:4], x[i] >= 0, container = ConstraintGroup)
@constraint(model, lazy_sum(x[i] + 1 for i in 1:4) <= 12)
@objective(model, Min, lazy_sum((x[i] - i)^2 for i in 1:4))
optimize!(model)
```

GenOpt tracks known polynomial expressions using `PolynomialFunction{F}`, where
`F` is the affine or quadratic output type. The shared builders accumulate lazy
sum terms directly into that type when the optimizer needs it. HiGHS supports
quadratic objectives, but not quadratic constraints. Ordinary, untagged
`MOI.ScalarNonlinearFunction` inputs are not handled by these polynomial bridges.

Polynomial lowering currently requires filters to refer only to the iterators
bound by their sum. A filter depending on an enclosing generator raises an
explicit error.

Affine and quadratic constraint families are prepared once before their rows
are expanded. GenOpt resolves coefficient and index columns, then fills
independent scalar functions using typed loops. Functions are processed in
blocks of 65,536 rows to bound temporary function storage. Forms that cannot
be prepared use the scalar expansion path. Preparation supports common
arithmetic, literal unit and square powers, and dense arrays with up to two
dimensions. Other nonlinear numeric expressions keep MOI's scalar evaluation
semantics.

## Solve with ExaModels

Install ExaModels and a solver such as MadNLP:

```julia
import Pkg
Pkg.add(["ExaModels", "MadNLP"])
```

Loading both GenOpt and ExaModels automatically enables the extension. Use
`ExaModels.Optimizer` to solve a JuMP model while preserving its grouped
constraints and sums:

```julia
using JuMP, GenOpt
import ExaModels
import MadNLP

model = Model(() -> ExaModels.Optimizer(MadNLP.madnlp))
@variable(model, x[1:4])
@constraint(model, [i in 1:4], x[i] >= 2, container = ConstraintGroup)
@constraint(model, [i in 1:4], x[i] <= 3, container = ConstraintGroup)
@objective(model, Min, lazy_sum((x[i] - i)^2 for i in 1:4))
optimize!(model)

value.(x) # approximately [2, 2, 3, 3]
objective_value(model) # approximately 2
```

For an NVIDIA GPU, install and load CUDA, then pass its backend to the
optimizer:

```julia
import Pkg
Pkg.add("CUDA")
using CUDA

set_optimizer(model, () -> ExaModels.Optimizer(MadNLP.madnlp, CUDABackend()))
optimize!(model)
```

See the [quadrotor](examples/quadrotor) and [optimal power flow](examples/opf)
examples for larger models.

## Use a DifferentiationInterface backend with Ipopt or NLopt

Load DifferentiationInterface and the AD package you want to use, then set the
optimizer attribute before adding variables or constraints.

```julia
using GenOpt, JuMP
import DifferentiationInterface as DI
import ForwardDiff, Ipopt

model = Model(Ipopt.Optimizer)
set_attribute(
    model, MOI.AutomaticDifferentiationBackend(),
    GenOpt.DifferentiationBackend(DI.AutoForwardDiff()),
)
@variable(model, x[1:4], start = 1.0)
@constraint(model, [i in 1:4], x[i]^2 <= 25, container = ConstraintGroup)
@objective(model, Min, lazy_sum((x[i] - i)^2 for i in 1:4))
optimize!(model)
```

The backend prepares a scalar function of the variables used by one row, then
reuses its DI preparation across the group. It assembles the sparse Jacobian
and lower triangle of the weighted Lagrangian Hessian in solver variable
order. Additive lazy sums share preparations across their terms. Equality
filters in bus-balance constraints join generators and arcs to their buses.

`hessian_backend` selects the DI backend for second derivatives. Its default
is the first-order backend. Use `hessian_backend = nothing` for first-order
solves, including NLopt with `"algorithm" => :LD_SLSQP`. The chosen engines
must support DI gradients or Hessians of scalar Julia functions with a
`Constant` context. The evaluator supports built-in nonlinear operators
and uses Float64 solver buffers on the CPU. A nonlinear operation
enclosing a lazy sum is differentiated as a complete row so its mixed second
derivatives are retained.

NLopt 1.3.0 accepts grouped constraints with ordinary MOI objectives. A
top-level GenOpt objective requires NLopt's custom-objective forwarding.
Reading grouped constraint primals or duals from Ipopt requires its generic
constraint-result getters.

Run the [ACOPF benchmark](examples/opf/benchmark_di.jl) with the test
environment to compare grouped AD, expanded rows, and MOI SymbolicMode.
The ExaModels CPU comparison also uses NLPModelsIpopt.
