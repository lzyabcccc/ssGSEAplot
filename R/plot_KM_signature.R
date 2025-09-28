#' KM plot based on signature score
#' @param ssgsea_scores ssGSEA分数矩阵
#' @param signature_name 签名名称
#' @param clin 临床数据，包含time和event列
#' @param optimal_cut 是否使用最佳截断值
#' @param return_data 是否返回数据
#' @param time_unit 以月为单位还是日为单位
#' @return KM生存曲线和绘图数据
plot_KM_signature <- function(ssgsea_scores, signature_name, clin,
                              optimal_cut = TRUE, return_data = TRUE,
                              time_unit = c("days", "months")){
  time_unit <- match.arg(time_unit)

  # 只保留肿瘤样本（样本编号<10）
  keep_samples <- as.numeric(substr(rownames(ssgsea_scores), 14, 15)) < 10
  ssgsea_scores <- ssgsea_scores[keep_samples, , drop = FALSE]
  clin <- clin[keep_samples, ]

  # 移除缺失值
  drop <- is.na(clin$event)
  clin <- clin[!drop, ]
  ssgsea_scores <- ssgsea_scores[!drop, , drop = FALSE]

  # 转换时间单位
  if(time_unit == "months"){
    clin$time <- clin$time / 30
    xlab_text <- "Time (months)"
  } else {
    xlab_text <- "Time (days)"
  }

  # 合并数据
  expr_clin <- cbind(clin, score = ssgsea_scores[, signature_name])

  if(optimal_cut){
    res.cut <- survminer::surv_cutpoint(expr_clin, time = "time", event = "event",
                                        variables = "score", minprop = 0.0001, progressbar = FALSE)
    res.cat <- survminer::surv_categorize(res.cut)
    fit <- survival::survfit(survival::Surv(time, event) ~ score, data = res.cat)
    p1 <- survminer::ggsurvplot(fit, data = res.cat,
                                pval = TRUE, risk.table = TRUE,
                                palette = c("#E64B35", "#4DBBD5"),
                                xlab = xlab_text,
                                ylab = "Overall Survival Probability",
                                legend.title = signature_name,
                                title = paste("Kaplan-Meier Survival Curve (", signature_name, " Signature)", sep=""))
    print(p1)
    res <- list(surv_df = expr_clin, cut = res.cut[["cutpoint"]][1])
    if(return_data){return(res)}
  } else {
    expr_clin$group <- ifelse(expr_clin$score > stats::median(expr_clin$score), "high", "low")
    fit <- survival::survfit(survival::Surv(time, event) ~ group, data = expr_clin)
    p1 <- survminer::ggsurvplot(fit, data = expr_clin,
                                pval = TRUE, risk.table = TRUE,
                                palette = c("#E64B35", "#4DBBD5"),
                                xlab = xlab_text,
                                ylab = "Overall Survival Probability",
                                legend.title = signature_name,
                                title = paste("Kaplan-Meier Survival Curve (", signature_name, " Signature)", sep=""))
    print(p1)
    if(return_data){return(expr_clin)}
  }
}
