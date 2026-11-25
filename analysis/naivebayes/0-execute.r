######### 0-execute.r : 1번 ~ 6번을 순서대로 실행 #########


scripts <- c("1-train.r",
             "2-eval.r",
             "3-extended.r",
             "4-oversampling.r",
             "5-cutoff.r",
             "6-redflags.r",
             "7-test1996.r"
             )

for (i in 1:length(scripts)) {
  print(scripts[i])
  source(scripts[i], print.eval = TRUE)
}
