# 저장소 최상위 폴더에서 실행
scripts <- c(
  "analysis/boosting/1-baseline.r",
  "analysis/boosting/2-tune.r",
  "analysis/boosting/3-oversampling.r",
  "analysis/boosting/4-extended.r",
  "analysis/boosting/5-test1996.r",
  "analysis/boosting/6-redflag.r"
)

for (script in scripts) {
  message(format(Sys.time(), "%H:%M:%S"), " Running: ", script)
  source(script, print.eval = TRUE)
}
