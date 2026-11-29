######### 0-execute.r : 1번 ~ 7번을 순서대로 실행 #########


scripts <- c("analysis/naivebayes/1-train.r",
             "analysis/naivebayes/2-eval.r",
             "analysis/naivebayes/3-extended.r",
             "analysis/naivebayes/4-oversampling.r",
             "analysis/naivebayes/5-cutoff.r",
             "analysis/naivebayes/6-redflags.r",
             "analysis/naivebayes/7-test1996.r"
             )

for (i in 1:length(scripts)) {
  print(scripts[i])
  source(scripts[i], print.eval = TRUE)
}
