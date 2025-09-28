#' Plot signature score (ssGSEA result) between stages
#' @param ssgsea_scores ssGSEA分数矩阵，行是样本，列是签名
#' @param signature_name 签名名称
#' @param group 分组信息
#' @param return_data 是否返回数据
#' @return 箱线图和绘图数据
plot_signature_stage <- function(ssgsea_scores, signature_name, group, return_data = TRUE){
  # 确保输入格式正确
  if(is.matrix(ssgsea_scores)){
    ssgsea_scores <- as.data.frame(ssgsea_scores)
  }

  # 检查signature是否存在
  if(!signature_name %in% colnames(ssgsea_scores)){
    stop(paste("Signature", signature_name, "not found in ssgsea_scores"))
  }

  # 整理数据
  tmp <- data.frame(
    score = ssgsea_scores[, signature_name],
    group = group,
    sample_id = rownames(ssgsea_scores)
  )

  # 去掉 NA 和 X
  tmp <- tmp[!is.na(tmp$group) & tmp$group != "X", ]

  # 合并 Stage 子分类 (IA, IB, IC → Stage I 等)
  tmp$group <- gsub("Stage[_ ]?I[A-C]?", "Stage_I", tmp$group, ignore.case = TRUE)
  tmp$group <- gsub("Stage[_ ]?II[A-C]?", "Stage_II", tmp$group, ignore.case = TRUE)
  tmp$group <- gsub("Stage[_ ]?III[A-C]?", "Stage_III", tmp$group, ignore.case = TRUE)
  tmp$group <- gsub("Stage[_ ]?IV[A-C]?", "Stage_IV", tmp$group, ignore.case = TRUE)

  # 转换为因子，并设定顺序
  tmp$group <- factor(tmp$group, levels = c("Stage_I","Stage_II","Stage_III","Stage_IV"))

  # SCI配色（NPG风格）
  sci_colors <- c("Stage_I"="#1F77B4", "Stage_II"="#2CA02C",
                  "Stage_III"="#FF7F0E", "Stage_IV"="#D62728")

  # 绘图
  p1 <- ggplot2::ggplot(tmp, ggplot2::aes(group, score, fill = group)) +
    ggplot2::geom_boxplot() +
    ggplot2::labs(x = NULL, y = paste(signature_name, "Signature Score")) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "none") +
    ggpubr::stat_compare_means(ggplot2::aes(group = group, label = "p.format"),
                               method = "kruskal.test") +
    ggplot2::scale_fill_manual(values = sci_colors)

  print(p1)

  if(return_data){return(tmp)}
}
