# =============================================================================
# 群体结构分析项目演示脚本
# 功能：展示项目的基本功能和使用方法
# =============================================================================

# 加载必要的包
library(dplyr)
library(tidyr)
library(ggplot2)

cat("=== 群体结构分析项目演示 ===\n")

# 检查工作目录
cat("当前工作目录：", getwd(), "\n")

# 检查文件是否存在
required_files <- c("main.R", "data_download.R", "analysis.R", "visualization.R")
missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  cat("警告：以下文件缺失：", paste(missing_files, collapse = ", "), "\n")
  cat("请确保所有必要的文件都在当前目录中\n")
} else {
  cat("所有必要的文件都存在\n")
}

# 创建目录
if (!dir.exists("data")) {
  dir.create("data")
  cat("创建 data/ 目录\n")
}

if (!dir.exists("results")) {
  dir.create("results")
  cat("创建 results/ 目录\n")
}

# 演示数据下载功能
cat("\n=== 演示数据下载功能 ===\n")
cat("正在生成示例数据...\n")

# 设置随机种子
set.seed(123)

# 创建简单的示例数据
n_individuals <- 40
n_snps <- 10

# 创建群体标识
populations <- rep(c("Pop_A", "Pop_B"), each = n_individuals/2)
individuals <- paste0("Ind_", 1:n_individuals)

# 生成基因型数据
genotype_data <- matrix(0, nrow = n_individuals, ncol = n_snps)

# 为不同群体设置不同的等位基因频率
for (i in 1:n_snps) {
  # 群体A：低变异频率
  pop_a_freq <- 0.2
  # 群体B：高变异频率
  pop_b_freq <- 0.6
  
  # 为每个群体生成基因型
  for (j in 1:(n_individuals/2)) {
    # 群体A
    idx_a <- j
    genotype_data[idx_a, i] <- sample(c(0, 1, 2), 1, 
                                      prob = c(1-pop_a_freq, pop_a_freq/2, pop_a_freq/2))
    
    # 群体B
    idx_b <- j + n_individuals/2
    genotype_data[idx_b, i] <- sample(c(0, 1, 2), 1, 
                                      prob = c(1-pop_b_freq, pop_b_freq/2, pop_b_freq/2))
  }
}

# 创建SNP名称
snp_names <- paste0("SNP_", 1:n_snps)

# 创建数据框
demo_data <- data.frame(
  Individual = individuals,
  Population = populations,
  genotype_data
)

# 设置列名
colnames(demo_data)[3:(2+n_snps)] <- snp_names

# 保存演示数据
write.csv(demo_data, "data/demo_population_data.csv", row.names = FALSE)

# 创建群体信息
demo_pop_info <- data.frame(
  Population = c("Pop_A", "Pop_B"),
  Size = c(n_individuals/2, n_individuals/2),
  Description = c("低变异群体", "高变异群体"),
  Color = c("#E69F00", "#56B4E9")
)

write.csv(demo_pop_info, "data/demo_population_info.csv", row.names = FALSE)

cat("演示数据已创建并保存到 data/ 目录\n")
cat("数据概览：\n")
cat("- 个体数量：", nrow(demo_data), "\n")
cat("- 群体数量：", length(unique(demo_data$Population)), "\n")
cat("- SNP位点数：", ncol(demo_data) - 2, "\n")

# 显示群体分布
cat("\n群体分布：\n")
print(table(demo_data$Population))

# 演示基本统计
cat("\n=== 演示基本统计分析 ===\n")

# 计算每个群体的基本统计
basic_stats <- demo_data %>%
  group_by(Population) %>%
  summarise(
    Sample_Size = n(),
    Mean_Heterozygosity = mean(rowMeans(select(., starts_with("SNP")) == 1, na.rm = TRUE)),
    .groups = 'drop'
  )

cat("群体基本统计：\n")
print(basic_stats)

# 演示PCA分析
cat("\n=== 演示PCA分析 ===\n")

# 提取基因型数据
genotype_matrix <- as.matrix(demo_data[, 3:ncol(demo_data)])

# 执行PCA
pca_result <- prcomp(genotype_matrix, scale. = TRUE)

# 计算解释方差比例
variance_explained <- pca_result$sdev^2 / sum(pca_result$sdev^2)

cat("PCA结果：\n")
cat("前3个主成分解释的方差比例：\n")
for (i in 1:3) {
  cat("PC", i, ": ", round(variance_explained[i] * 100, 1), "%\n")
}

# 创建PCA数据框
pca_data <- data.frame(
  Individual = demo_data$Individual,
  Population = demo_data$Population,
  PC1 = pca_result$x[, 1],
  PC2 = pca_result$x[, 2]
)

# 演示可视化
cat("\n=== 演示可视化功能 ===\n")

# 加载ggplot2
if (require(ggplot2)) {
  # 创建PCA散点图
  pca_plot <- ggplot(pca_data, aes(x = PC1, y = PC2, color = Population)) +
    geom_point(size = 3, alpha = 0.7) +
    scale_color_manual(values = c("Pop_A" = "#E69F00", "Pop_B" = "#56B4E9")) +
    labs(title = "演示PCA分析结果",
         subtitle = paste0("PC1 (", round(variance_explained[1]*100, 1), "%) vs PC2 (", 
                          round(variance_explained[2]*100, 1), "%)"),
         x = paste0("PC1 (", round(variance_explained[1]*100, 1), "%)"),
         y = paste0("PC2 (", round(variance_explained[2]*100, 1), "%)")) +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
  
  # 保存图表
  ggsave("results/demo_pca_plot.png", pca_plot, width = 8, height = 6, dpi = 300)
  
  cat("PCA散点图已保存到 results/demo_pca_plot.png\n")
  
  # 创建群体分布饼图
  pop_counts <- demo_data %>%
    group_by(Population) %>%
    summarise(Count = n(), .groups = 'drop') %>%
    mutate(Percentage = round(Count / sum(Count) * 100, 1))
  
  pie_chart <- ggplot(pop_counts, aes(x = "", y = Count, fill = Population)) +
    geom_bar(stat = "identity", width = 1) +
    coord_polar("y", start = 0) +
    scale_fill_manual(values = c("Pop_A" = "#E69F00", "Pop_B" = "#56B4E9")) +
    labs(title = "演示群体分布",
         fill = "群体") +
    theme_void() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
  
  # 添加百分比标签
  pie_chart <- pie_chart + 
    geom_text(aes(label = paste0(Count, "\n(", Percentage, "%)")), 
              position = position_stack(vjust = 0.5), 
              color = "white", size = 4, fontface = "bold")
  
  # 保存图表
  ggsave("results/demo_population_pie.png", pie_chart, width = 6, height = 6, dpi = 300)
  
  cat("群体分布饼图已保存到 results/demo_population_pie.png\n")
  
} else {
  cat("ggplot2包未安装，跳过可视化演示\n")
}

# 演示结果解释
cat("\n=== 演示结果解释 ===\n")

cat("基于演示数据的分析结果：\n")
cat("1. 数据特征：\n")
cat("   - 包含2个群体，每个群体20个个体\n")
cat("   - 每个个体有10个SNP位点\n")
cat("   - 群体A为低变异群体，群体B为高变异群体\n")

cat("\n2. PCA分析结果：\n")
cat("   - PC1解释了", round(variance_explained[1]*100, 1), "%的遗传变异\n")
cat("   - PC2解释了", round(variance_explained[2]*100, 1), "%的遗传变异\n")
cat("   - 前两个主成分共解释了", round(sum(variance_explained[1:2])*100, 1), "%的变异\n")

cat("\n3. 群体分化：\n")
cat("   - 两个群体在PCA图中应该能够清晰分离\n")
cat("   - 群体B的遗传多样性高于群体A\n")
cat("   - 群体间存在明显的遗传分化\n")

# 总结
cat("\n=== 演示总结 ===\n")
cat("演示脚本执行完成！\n")
cat("生成的文件：\n")
cat("- data/demo_population_data.csv: 演示数据\n")
cat("- data/demo_population_info.csv: 群体信息\n")
cat("- results/demo_pca_plot.png: PCA散点图\n")
cat("- results/demo_population_pie.png: 群体分布饼图\n")

cat("\n现在可以运行完整的分析流程：\n")
cat("source('main.R')\n")

cat("\n演示脚本执行完成！\n")
