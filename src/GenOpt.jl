# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module GenOpt

import MutableArithmetics as MA

include("MOI_wrapper.jl")
include("MOF.jl")
include("polynomial.jl")
include("Bridges/Bridges.jl")
include("JuMP_wrapper.jl")
include("group_rows.jl")

"""
    DifferentiationBackend(ad; hessian_backend = ad)

Use a DifferentiationInterface AD backend to evaluate GenOpt constraint groups
and lazy sums. Load DifferentiationInterface and the chosen AD package, then
set `MOI.AutomaticDifferentiationBackend()` before adding model data.
Set `hessian_backend = nothing` for first-order optimization.
"""
function DifferentiationBackend end

# Copied from JuMP.jl:
const _EXCLUDE_SYMBOLS = [Symbol(@__MODULE__), :eval, :include]

for sym in names(@__MODULE__; all = true)
    sym_string = string(sym)
    if sym in _EXCLUDE_SYMBOLS ||
       startswith(sym_string, "_") ||
       startswith(sym_string, "@_")
        continue
    end
    if !(
        Base.isidentifier(sym) ||
        (startswith(sym_string, "@") && Base.isidentifier(sym_string[2:end]))
    )
        continue
    end
    @eval export $sym
end

end # module GenOpt
