# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module GenOptDifferentiationInterfaceExt

import DifferentiationInterface as DI
import GenOpt
import MathOptInterface as MOI

struct Mode{G,H} <: MOI.Nonlinear.AbstractAutomaticDifferentiation
    gradient::G
    hessian::H
end

function GenOpt.DifferentiationBackend(
    ad::DI.AbstractADType;
    hessian_backend = ad,
)
    return Mode(ad, hessian_backend)
end

include("model.jl")
include("kernels.jl")
include("evaluator.jl")

end
