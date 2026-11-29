# 저장소 최상위 폴더에서 실행
scripts <- c(
  "analysis/boostedtree/1-baseline.r",
  "analysis/boostedtree/2-tune.r",
  "analysis/boostedtree/3-oversampling.r",
  "analysis/boostedtree/4-extended.r",
  "analysis/boostedtree/5-test1996.r",
  "analysis/boostedtree/6-redflag.r"
)

for (script in scripts) {
  message(format(Sys.time(), "%H:%M:%S"), " Running: ", script)
  source(script, print.eval = TRUE)
}
