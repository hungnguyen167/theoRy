# The 0.2.0 / AStA representation: a model with an "unknown" edge stands for
# its completions. Tests that reproduce those numbers pass it explicitly,
# because the default of build_multiverse() is c("causal", "non-causal").
.three_statuses <- c("causal", "unknown", "non-causal")
