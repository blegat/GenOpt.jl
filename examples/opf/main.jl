import MadNLP
import ExaModels
import PGLib
include("model.jl")

model = build_model(PGLib.pglib("case3_lmbd"));
set_optimizer(model, () -> ExaModels.Optimizer(MadNLP.madnlp))
optimize!(model)
value.(model[:vm])
value.(model[:pg])
