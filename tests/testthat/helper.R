demo_data <- utils::getFromNamespace("demo_data", "baselineR")

# Unexported helpers in `R/fct_association.R` — use instead of `:::` in tests (Jarl).
internal_cramers_v <- utils::getFromNamespace("cramers_v", "baselineR")
internal_eta_ratio <- utils::getFromNamespace("eta_ratio", "baselineR")
