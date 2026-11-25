# Run from the repository root in a fresh R session.
# 저장소 최상위 폴더를 작업 폴더로 두고 실행합니다.
scripts <- c(
  "analysis/knn/1-baseline.r",
  "analysis/knn/2-tunek.r",
  "analysis/knn/3-oversampling.r",
  "analysis/knn/4-extended.r",
  "analysis/knn/5-test1996.r"
)

for (script in scripts) {
  message("Running: ", script)
  source(script, print.eval = TRUE)
}
