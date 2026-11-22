# Run from the repository root in a fresh R session.
scripts <- c(
  "analysis/neuralnetwork/1-train.r",
  "analysis/neuralnetwork/2-eval.r",
  "analysis/neuralnetwork/3-weightdecay.r",
  "analysis/neuralnetwork/4-smallnum.r",
  "analysis/neuralnetwork/5-randomoversampling.r",
  "analysis/neuralnetwork/6-extendedeval.r",
  "analysis/neuralnetwork/7-test1996.r"
)

for (script in scripts) {
  message("Running: ", script)
  source(script, print.eval = TRUE)
}