#' Plot signature score (ssGSEA result) between groups
#' @param ssgsea_scores ssGSEA分数矩阵，行是样本，列是签名
#' @param signature_name 签名名称
#' @param group 分组信息
#' @param return_data 是否返回数据
#' @return 箱线图和绘图数据
plot_signature <- function(ssgsea_scores, signature_name, group, return_data = TRUE){
  # 确保输入格式正确
  if(is.matrix(ssgsea_scores)){
    ssgsea_scores <- as.data.frame(ssgsea_scores)
  }

  # 提取指定签名的分数
  if(!signature_name %in% colnames(ssgsea_scores)){
    stop(paste("Signature", signature_name, "not found in ssgsea_scores"))
  }

  tmp <- data.frame(
    score = ssgsea_scores[, signature_name],
    group = group,
    sample_id = rownames(ssgsea_scores)
  )

  p1 <- ggplot2::ggplot(tmp, ggplot2::aes(group, score, fill = group)) +
    ggplot2::geom_boxplot() +
    ggplot2::labs(x = NULL, y = paste(signature_name, "Signature Score")) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "none") +
    ggpubr::stat_compare_means(ggplot2::aes(group = group, label = "p.format"),
                               method = "kruskal.test")
  print(p1)

  if(return_data){return(tmp)}
}
