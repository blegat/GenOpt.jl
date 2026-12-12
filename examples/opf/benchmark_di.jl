# Run from the repository root with, for example,
# julia --project=test examples/opf/benchmark_di.jl case118_ieee grouped
# Use a fresh process for each method when comparing compilation costs.
module OPFDerivativeBenchmark

import DifferentiationInterface as DI
import ExaModels
import ForwardDiff
import Ipopt
import PGLib

include("model.jl")

function _measure!(callback, x)
    callback()
    seconds = minimum(1:8) do _
        # Invalidate any same-point cache.
        x[1] += 1e-8
        return @elapsed callback()
    end
    x[1] += 1e-8
    return (; seconds, bytes = @allocated(callback()))
end

function benchmark(data, ad)
    build = @elapsed model = build_model(data)
    set_optimizer(model, Ipopt.Optimizer)
    set_attribute(model, MOI.AutomaticDifferentiationBackend(), ad)
    set_silent(model)
    if ad isa Union{MOI.Nonlinear.SparseReverseMode,MOI.Nonlinear.SymbolicMode}
        add_bridge(model, GenOpt.FunctionGeneratorBridge)
        add_bridge(model, GenOpt.PolynomialFunctionBridge)
    end
    attach = @elapsed MOI.Utilities.attach_optimizer(backend(model))
    solve = @elapsed optimize!(model)
    @assert is_solved_and_feasible(model)
    opt = unsafe_backend(model)
    evaluator = opt.evaluator
    x = copy(opt.inner.x)
    multipliers = ones(length(opt.inner.g))
    J = zeros(length(MOI.jacobian_structure(evaluator)))
    H = zeros(length(MOI.hessian_lagrangian_structure(evaluator)))
    jac = _measure!(() -> MOI.eval_constraint_jacobian(evaluator, J, x), x)
    hess = _measure!(
        () ->
            MOI.eval_hessian_lagrangian(evaluator, H, x, 1.0, multipliers),
        x,
    )
    return (;
        objective = objective_value(model),
        build,
        attach,
        solve,
        jac,
        hess,
    )
end

function benchmark_exa(data, ipopt)
    build = @elapsed model = build_model(data)
    attach = @elapsed nlp = ExaModels.ExaModel(model)
    solve = @elapsed stats = ipopt(nlp; print_level = 0, tol = 1e-8)
    @assert stats.status == :first_order
    x = copy(stats.solution)
    multipliers = ones(nlp.meta.ncon)
    J = zeros(nlp.meta.nnzj)
    H = zeros(nlp.meta.nnzh)
    jac = _measure!(() -> ExaModels.jac_coord!(nlp, x, J), x)
    hess = _measure!(() -> ExaModels.hess_coord!(nlp, x, multipliers, H), x)
    return (; objective = stats.objective, build, attach, solve, jac, hess)
end

function backend_for(name)
    if name == "grouped"
        return GenOpt.DifferentiationBackend(DI.AutoForwardDiff())
    elseif name == "expanded"
        return MOI.Nonlinear.SparseReverseMode()
    elseif name == "symbolic"
        return MOI.Nonlinear.SymbolicMode()
    end
    return error("Expected grouped, expanded, symbolic, or exa")
end

end # module

if abspath(PROGRAM_FILE) == @__FILE__
    import PGLib
    case, method = ARGS
    data = PGLib.pglib(case)
    if method == "exa"
        # This optional comparison uses the same solver through NLPModelsIpopt.
        import NLPModelsIpopt
        result =
            OPFDerivativeBenchmark.benchmark_exa(data, NLPModelsIpopt.ipopt)
    else
        ad = OPFDerivativeBenchmark.backend_for(method)
        result = OPFDerivativeBenchmark.benchmark(data, ad)
    end
    println(result)
end
