#' Paired plot of signature score between normal and tumor samples
#' @param ssgsea_scores ssGSEA分数矩阵
#' @param signature_name 签名名称
#' @param return_data 是否返回数据
#' @return 配对箱线图和绘图数据
plot_signature_paired <- function(ssgsea_scores, signature_name, return_data = TRUE){
  # 获取配对样本
  sample_group <- ifelse(as.numeric(substr(rownames(ssgsea_scores), 14, 15)) < 10, "tumor", "normal")
  tmp <- data.frame(sample_group = sample_group, sample_id = rownames(ssgsea_scores))
  tmp_nor <- tmp[tmp$sample_group == "normal", ]
  tmp_tum <- tmp[tmp$sample_group == "tumor", ]
  keep <- intersect(substr(tmp_tum$sample_id, 1, 12), substr(tmp_nor$sample_id, 1, 12))
  tmp_tum <- tmp_tum[substr(tmp_tum$sample_id, 1, 12) %in% keep, ]
  tmp_tum <- tmp_tum[!duplicated(substr(tmp_tum$sample_id, 1, 12)), ]
  tmp_nor <- tmp_nor[substr(tmp_nor$sample_id, 1, 12) %in% keep, ]
  tmp_nor <- tmp_nor[!duplicated(substr(tmp_nor$sample_id, 1, 12)), ]
  tmp_pair <- rbind(tmp_tum, tmp_nor)

  # 添加签名分数
  signature_data <- data.frame(
    sample_id = rownames(ssgsea_scores),
    score = ssgsea_scores[, signature_name]
  )

  tmp_pair <- merge(tmp_pair, signature_data, by = "sample_id")
  tmp_pair$sample_id_short <- substr(tmp_pair$sample_id, 1, 12)

  p2 <- ggplot2::ggplot(tmp_pair, ggplot2::aes(sample_group, score, color = sample_group)) +
    ggplot2::geom_boxplot() +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_line(ggplot2::aes(group = sample_id_short), color = "grey") +
    ggplot2::scale_color_manual(values = c("#028EA1", "#F2AA9D")) +
    ggplot2::labs(x = NULL, y = paste0("paired_", signature_name, " Signature Score")) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "none") +
    ggpubr::stat_compare_means(ggplot2::aes(group = sample_group, label = "p.format"),
                               method = "kruskal.test", paired = TRUE)
  print(p2)

  if(return_data){return(tmp_pair)}
}
