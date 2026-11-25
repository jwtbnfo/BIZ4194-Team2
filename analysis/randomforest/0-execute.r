# =====================================================================
# 0-execute.r : 랜덤포레스트 분석 전체 실행 (1 -> 2 -> 3 -> 4 순서)
# 사용법: RStudio에서 작업 폴더(Working Directory)를 저장소 최상위 폴더
#         (BIZ4194-Team2)로 맞춘 뒤 이 파일을 Source 하면 된다.
# 필요 패키지: ranger, pROC  (없으면 install.packages(c("ranger", "pROC")))
# =====================================================================
options(rf_run_all = TRUE)
for (f in c("1-baseline.r", "2-tune.r", "3-oversampling.r", "4-test1996.r")) {
  cat("\n######## 실행:", f, "########\n")
  source(file.path("analysis/randomforest", f), echo = FALSE, encoding = "UTF-8")
}
options(rf_run_all = FALSE)
cat("\n전체 실행 완료\n")
