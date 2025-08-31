# =============================================================================
# 群体结构分析可视化脚本
# 功能：创建美观的数据可视化图表
# =============================================================================

# 加载必要的包
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(corrplot)
library(pheatmap)
library(ggrepel)
library(RColorBrewer)
library(factoextra)

# 设置主题和颜色
theme_set(theme_minimal() + 
          theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
                plot.subtitle = element_text(size = 12, hjust = 0.5),
                axis.title = element_text(size = 12, face = "bold"),
                axis.text = element_text(size = 10),
                legend.title = element_text(size = 11, face = "bold"),
                legend.text = element_text(size = 10),
                panel.grid.minor = element_blank()))

# 定义颜色方案
population_colors <- c("Pop_A" = "#E69F00", "Pop_B" = "#56B4E9", 
                       "Pop_C" = "#009E73", "Pop_D" = "#CC79A7")

# 函数：加载分析结果
load_analysis_results <- function() {
  cat("加载分析结果...\n")
  
  if (file.exists("results/analysis_results.rds")) {
    results <- readRDS("results/analysis_results.rds")
    cat("分析结果加载完成！\n")
    return(results)
  } else {
    stop("分析结果文件不存在！请先运行 analysis.R")
  }
}

# 函数：创建群体分布饼图
create_population_pie_chart <- function(data_list) {
  cat("创建群体分布饼图...\n")
  
  pop_data <- data_list$population_data
  
  # 计算群体分布
  pop_counts <- pop_data %>%
    group_by(Population) %>%
    summarise(Count = n(), .groups = 'drop') %>%
    mutate(Percentage = round(Count / sum(Count) * 100, 1))
  
  # 创建饼图
  pie_chart <- ggplot(pop_counts, aes(x = "", y = Count, fill = Population)) +
    geom_bar(stat = "identity", width = 1) +
    coord_polar("y", start = 0) +
    scale_fill_manual(values = population_colors) +
    labs(title = "群体分布",
         subtitle = "各群体样本数量分布",
         fill = "群体") +
    theme_void() +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5),
          legend.position = "bottom")
  
  # 添加百分比标签
  pie_chart <- pie_chart + 
    geom_text(aes(label = paste0(Count, "\n(", Percentage, "%)")), 
              position = position_stack(vjust = 0.5), 
              color = "white", size = 4, fontface = "bold")
  
  # 保存图表
  ggsave("results/population_distribution_pie.png", pie_chart, 
         width = 8, height = 6, dpi = 300)
  
  cat("群体分布饼图已保存到 results/population_distribution_pie.png\n")
  
  return(pie_chart)
}

# 函数：创建PCA散点图
create_pca_scatter <- function(results) {
  cat("创建PCA散点图...\n")
  
  pca_data <- results$pca_results$pca_data
  variance_explained <- results$pca_results$variance_explained
  
  # 创建PC1 vs PC2散点图
  pca_plot <- ggplot(pca_data, aes(x = PC1, y = PC2, color = Population)) +
    geom_point(size = 3, alpha = 0.7) +
    scale_color_manual(values = population_colors) +
    labs(title = "主成分分析（PCA）",
         subtitle = paste0("PC1 (", round(variance_explained[1]*100, 1), "%) vs PC2 (", 
                          round(variance_explained[2]*100, 1), "%)"),
         x = paste0("PC1 (", round(variance_explained[1]*100, 1), "%)"),
         y = paste0("PC2 (", round(variance_explained[2]*100, 1), "%)"),
         color = "群体") +
    theme_bw() +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5))
  
  # 添加群体中心点
  population_centers <- pca_data %>%
    group_by(Population) %>%
    summarise(PC1_mean = mean(PC1), PC2_mean = mean(PC2), .groups = 'drop')
  
  pca_plot <- pca_plot +
    geom_point(data = population_centers, aes(x = PC1_mean, y = PC2_mean), 
               size = 5, shape = 21, fill = "white", stroke = 2) +
    geom_text_repel(data = population_centers, 
                     aes(x = PC1_mean, y = PC2_mean, label = Population),
                     size = 5, fontface = "bold")
  
  # 保存图表
  ggsave("results/pca_scatter_plot.png", pca_plot, 
         width = 10, height = 8, dpi = 300)
  
  cat("PCA散点图已保存到 results/pca_scatter_plot.png\n")
  
  return(pca_plot)
}

# 函数：创建解释方差比例图
create_variance_plot <- function(results) {
  cat("创建解释方差比例图...\n")
  
  variance_explained <- results$pca_results$variance_explained
  
  # 创建数据框
  variance_data <- data.frame(
    PC = 1:length(variance_explained),
    Variance = variance_explained,
    Cumulative = cumsum(variance_explained)
  )
  
  # 创建解释方差比例图
  variance_plot <- ggplot(variance_data, aes(x = PC)) +
    geom_bar(aes(y = Variance), stat = "identity", fill = "#56B4E9", alpha = 0.7) +
    geom_line(aes(y = Cumulative), color = "#E69F00", size = 1.5) +
    geom_point(aes(y = Cumulative), color = "#E69F00", size = 3) +
    scale_x_continuous(breaks = 1:min(20, length(variance_explained))) +
    scale_y_continuous(sec.axis = sec_axis(~., name = "累积解释方差比例")) +
    labs(title = "主成分解释方差比例",
         subtitle = "前20个主成分的解释方差贡献",
         x = "主成分",
         y = "解释方差比例") +
    theme_bw() +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5))
  
  # 保存图表
  ggsave("results/variance_explained_plot.png", variance_plot, 
         width = 10, height = 6, dpi = 300)
  
  cat("解释方差比例图已保存到 results/variance_explained_plot.png\n")
  
  return(variance_plot)
}

# 函数：创建遗传距离热图
create_distance_heatmap <- function(results) {
  cat("创建遗传距离热图...\n")
  
  distance_matrix <- results$genetic_distances
  
  # 创建热图
  heatmap_plot <- pheatmap(distance_matrix,
                           color = colorRampPalette(c("#FFFFFF", "#56B4E9", "#E69F00"))(100),
                           main = "群体间遗传距离矩阵",
                           fontsize = 12,
                           fontsize_row = 10,
                           fontsize_col = 10,
                           display_numbers = TRUE,
                           number_format = "%.3f",
                           number_color = "black",
                           fontsize_number = 8)
  
  # 保存图表
  png("results/genetic_distance_heatmap.png", width = 8, height = 6, units = "in", res = 300)
  print(heatmap_plot)
  dev.off()
  
  cat("遗传距离热图已保存到 results/genetic_distance_heatmap.png\n")
  
  return(heatmap_plot)
}

# 函数：创建层次聚类树状图
create_clustering_dendrogram <- function(results) {
  cat("创建层次聚类树状图...\n")
  
  hc_result <- results$clustering_results$hc_result
  
  # 创建树状图
  dendrogram_plot <- fviz_dend(hc_result, 
                               k = 4,  # 显示4个群体
                               cex = 0.8,
                               color_labels_by_k = TRUE,
                               rect = TRUE,
                               rect_fill = TRUE,
                               rect_border = "black",
                               labels_track_height = 0.5) +
    labs(title = "层次聚类分析",
         subtitle = "基于遗传距离的个体聚类树状图") +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5))
  
  # 保存图表
  ggsave("results/clustering_dendrogram.png", dendrogram_plot, 
         width = 12, height = 8, dpi = 300)
  
  cat("层次聚类树状图已保存到 results/clustering_dendrogram.png\n")
  
  return(dendrogram_plot)
}

# 函数：创建遗传多样性箱线图
create_diversity_boxplot <- function(results) {
  cat("创建遗传多样性箱线图...\n")
  
  # 计算每个个体的杂合度
  pop_data <- read_csv("data/sample_population_data.csv")
  
  individual_diversity <- pop_data %>%
    rowwise() %>%
    mutate(Heterozygosity = mean(c_across(starts_with("SNP")) == 1, na.rm = TRUE)) %>%
    select(Individual, Population, Heterozygosity)
  
  # 创建箱线图
  diversity_boxplot <- ggplot(individual_diversity, aes(x = Population, y = Heterozygosity, fill = Population)) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(width = 0.2, alpha = 0.5, size = 1) +
    scale_fill_manual(values = population_colors) +
    labs(title = "群体遗传多样性比较",
         subtitle = "各群体杂合度分布",
         x = "群体",
         y = "杂合度",
         fill = "群体") +
    theme_bw() +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5))
  
  # 保存图表
  ggsave("results/genetic_diversity_boxplot.png", diversity_boxplot, 
         width = 10, height = 6, dpi = 300)
  
  cat("遗传多样性箱线图已保存到 results/genetic_diversity_boxplot.png\n")
  
  return(diversity_boxplot)
}

# 函数：创建SNP频率分布图
create_snp_frequency_plot <- function(results) {
  cat("创建SNP频率分布图...\n")
  
  snp_frequencies <- results$diversity_results$snp_frequencies
  
  # 创建数据框
  snp_data <- data.frame(
    SNP = names(snp_frequencies),
    Frequency = snp_frequencies
  )
  
  # 创建频率分布图
  snp_frequency_plot <- ggplot(snp_data, aes(x = Frequency)) +
    geom_histogram(bins = 20, fill = "#56B4E9", alpha = 0.7, color = "black") +
    geom_vline(xintercept = mean(snp_frequencies), color = "#E69F00", 
               linetype = "dashed", size = 1) +
    labs(title = "SNP等位基因频率分布",
         subtitle = paste0("平均频率: ", round(mean(snp_frequencies), 3)),
         x = "等位基因频率",
         y = "SNP数量") +
    theme_bw() +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 12, hjust = 0.5))
  
  # 保存图表
  ggsave("results/snp_frequency_distribution.png", snp_frequency_plot, 
         width = 10, height = 6, dpi = 300)
  
  cat("SNP频率分布图已保存到 results/snp_frequency_distribution.png\n")
  
  return(snp_frequency_plot)
}

# 主可视化函数
main_visualization <- function() {
  cat("=== 群体结构分析 - 可视化模块 ===\n")
  
  # 加载分析结果
  results <- load_analysis_results()
  
  # 加载原始数据
  data_list <- list(
    population_data = read_csv("data/sample_population_data.csv"),
    population_info = read_csv("data/population_info.csv"),
    snp_info = read_csv("data/snp_info.csv")
  )
  
  # 创建各种可视化图表
  cat("开始创建可视化图表...\n")
  
  # 1. 群体分布饼图
  population_pie <- create_population_pie_chart(data_list)
  
  # 2. PCA散点图
  pca_scatter <- create_pca_scatter(results)
  
  # 3. 解释方差比例图
  variance_plot <- create_variance_plot(results)
  
  # 4. 遗传距离热图
  distance_heatmap <- create_distance_heatmap(results)
  
  # 5. 层次聚类树状图
  clustering_dendrogram <- create_clustering_dendrogram(results)
  
  # 6. 遗传多样性箱线图
  diversity_boxplot <- create_diversity_boxplot(results)
  
  # 7. SNP频率分布图
  snp_frequency_plot <- create_snp_frequency_plot(results)
  
  cat("\n=== 可视化完成 ===\n")
  cat("所有图表已保存到 results/ 目录中：\n")
  cat("- population_distribution_pie.png: 群体分布饼图\n")
  cat("- pca_scatter_plot.png: PCA散点图\n")
  cat("- variance_explained_plot.png: 解释方差比例图\n")
  cat("- genetic_distance_heatmap.png: 遗传距离热图\n")
  cat("- clustering_dendrogram.png: 层次聚类树状图\n")
  cat("- genetic_diversity_boxplot.png: 遗传多样性箱线图\n")
  cat("- snp_frequency_distribution.png: SNP频率分布图\n")
  
  cat("\n可视化模块执行完成！\n")
  
  return(list(
    population_pie = population_pie,
    pca_scatter = pca_scatter,
    variance_plot = variance_plot,
    distance_heatmap = distance_heatmap,
    clustering_dendrogram = clustering_dendrogram,
    diversity_boxplot = diversity_boxplot,
    snp_frequency_plot = snp_frequency_plot
  ))
}

# 如果直接运行此脚本，则执行可视化
if (!interactive()) {
  main_visualization()
}
