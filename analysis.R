# =============================================================================
# 群体结构分析脚本
# 功能：从本地加载数据并进行群体结构分析
# =============================================================================

# 加载必要的包
library(readr)
library(dplyr)
library(tidyr)
library(cluster)
library(factoextra)

# 函数：加载本地数据
load_local_data <- function() {
  cat("正在加载本地数据...\n")
  
  # 检查数据文件是否存在
  if (!file.exists("data/sample_population_data.csv")) {
    stop("数据文件不存在！请先运行 data_download.R 下载数据。")
  }
  
  # 加载主要数据
  population_data <- read_csv("data/sample_population_data.csv")
  population_info <- read_csv("data/population_info.csv")
  snp_info <- read_csv("data/snp_info.csv")
  
  cat("数据加载完成！\n")
  
  return(list(
    population_data = population_data,
    population_info = population_info,
    snp_info = snp_info
  ))
}

# 函数：计算基本统计信息
calculate_basic_stats <- function(data_list) {
  cat("计算基本统计信息...\n")
  
  pop_data <- data_list$population_data
  pop_info <- data_list$population_info
  
  # 计算每个群体的基本统计
  basic_stats <- pop_data %>%
    group_by(Population) %>%
    summarise(
      Sample_Size = n(),
      Mean_Heterozygosity = mean(rowMeans(select(., starts_with("SNP")) == 1, na.rm = TRUE)),
      .groups = 'drop'
    )
  
  # 计算总体统计
  total_stats <- list(
    total_individuals = nrow(pop_data),
    total_populations = nrow(pop_info),
    total_snps = ncol(pop_data) - 2
  )
  
  cat("基本统计计算完成！\n")
  
  return(list(
    basic_stats = basic_stats,
    total_stats = total_stats
  ))
}

# 函数：计算群体间遗传距离
calculate_genetic_distances <- function(data_list) {
  cat("计算群体间遗传距离...\n")
  
  pop_data <- data_list$population_data
  
  # 提取基因型数据（排除Individual和Population列）
  genotype_matrix <- as.matrix(pop_data[, 3:ncol(pop_data)])
  
  # 计算每个群体的平均基因型
  population_means <- pop_data %>%
    group_by(Population) %>%
    summarise(across(starts_with("SNP"), mean, .groups = 'drop')) %>%
    select(-Population)
  
  # 计算群体间的欧几里得距离
  distances <- dist(population_means, method = "euclidean")
  
  # 转换为矩阵格式
  distance_matrix <- as.matrix(distances)
  rownames(distance_matrix) <- unique(pop_data$Population)
  colnames(distance_matrix) <- unique(pop_data$Population)
  
  cat("遗传距离计算完成！\n")
  
  return(distance_matrix)
}

# 函数：主成分分析（PCA）
perform_pca <- function(data_list) {
  cat("执行主成分分析（PCA）...\n")
  
  pop_data <- data_list$population_data
  
  # 提取基因型数据
  genotype_matrix <- as.matrix(pop_data[, 3:ncol(pop_data)])
  
  # 执行PCA
  pca_result <- prcomp(genotype_matrix, scale. = TRUE)
  
  # 计算解释方差比例
  variance_explained <- pca_result$sdev^2 / sum(pca_result$sdev^2)
  
  # 创建PCA结果数据框
  pca_data <- data.frame(
    Individual = pop_data$Individual,
    Population = pop_data$Population,
    PC1 = pca_result$x[, 1],
    PC2 = pca_result$x[, 2],
    PC3 = pca_result$x[, 3]
  )
  
  cat("PCA分析完成！\n")
  
  return(list(
    pca_result = pca_result,
    pca_data = pca_data,
    variance_explained = variance_explained
  ))
}

# 函数：层次聚类分析
perform_hierarchical_clustering <- function(data_list) {
  cat("执行层次聚类分析...\n")
  
  pop_data <- data_list$population_data
  
  # 提取基因型数据
  genotype_matrix <- as.matrix(pop_data[, 3:ncol(pop_data)])
  
  # 计算个体间的距离矩阵
  individual_distances <- dist(genotype_matrix, method = "euclidean")
  
  # 执行层次聚类
  hc_result <- hclust(individual_distances, method = "ward.D2")
  
  # 确定最佳聚类数
  optimal_clusters <- fviz_nbclust(genotype_matrix, FUN = hcut, method = "silhouette", k.max = 10)
  
  cat("层次聚类分析完成！\n")
  
  return(list(
    hc_result = hc_result,
    individual_distances = individual_distances,
    optimal_clusters = optimal_clusters
  ))
}

# 函数：计算群体内和群体间遗传多样性
calculate_genetic_diversity <- function(data_list) {
  cat("计算遗传多样性指标...\n")
  
  pop_data <- data_list$population_data
  
  # 计算每个SNP的等位基因频率
  snp_frequencies <- list()
  for (i in 3:ncol(pop_data)) {
    snp_name <- colnames(pop_data)[i]
    snp_data <- pop_data[, i]
    
    # 计算等位基因频率
    total_alleles <- sum(snp_data * 2, na.rm = TRUE)
    minor_allele_count <- sum(snp_data, na.rm = TRUE)
    minor_allele_frequency <- minor_allele_count / total_alleles
    
    snp_frequencies[[snp_name]] <- minor_allele_frequency
  }
  
  # 计算每个群体的遗传多样性
  population_diversity <- pop_data %>%
    group_by(Population) %>%
    summarise(
      Mean_Heterozygosity = mean(rowMeans(select(., starts_with("SNP")) == 1, na.rm = TRUE)),
      Allelic_Richness = mean(colSums(select(., starts_with("SNP")) > 0, na.rm = TRUE)),
      .groups = 'drop'
    )
  
  cat("遗传多样性计算完成！\n")
  
  return(list(
    snp_frequencies = unlist(snp_frequencies),
    population_diversity = population_diversity
  ))
}

# 主分析函数
main_analysis <- function() {
  cat("=== 群体结构分析 - 分析模块 ===\n")
  
  # 加载数据
  data_list <- load_local_data()
  
  # 执行各种分析
  basic_stats <- calculate_basic_stats(data_list)
  genetic_distances <- calculate_genetic_distances(data_list)
  pca_results <- perform_pca(data_list)
  clustering_results <- perform_hierarchical_clustering(data_list)
  diversity_results <- calculate_genetic_diversity(data_list)
  
  # 保存分析结果
  saveRDS(list(
    basic_stats = basic_stats,
    genetic_distances = genetic_distances,
    pca_results = pca_results,
    clustering_results = clustering_results,
    diversity_results = diversity_results
  ), "results/analysis_results.rds")
  
  # 输出分析摘要
  cat("\n=== 分析结果摘要 ===\n")
  cat("总个体数：", basic_stats$total_stats$total_individuals, "\n")
  cat("总群体数：", basic_stats$total_stats$total_populations, "\n")
  cat("总SNP数：", basic_stats$total_stats$total_snps, "\n")
  
  cat("\n群体基本统计：\n")
  print(basic_stats$basic_stats)
  
  cat("\n群体间遗传距离矩阵：\n")
  print(round(genetic_distances, 3))
  
  cat("\nPCA解释方差比例（前5个主成分）：\n")
  print(round(pca_results$variance_explained[1:5], 4))
  
  cat("\n遗传多样性指标：\n")
  print(diversity_results$population_diversity)
  
  cat("\n分析完成！结果已保存到 results/analysis_results.rds\n")
  cat("可以运行 visualization.R 进行可视化。\n")
  
  return(list(
    basic_stats = basic_stats,
    genetic_distances = genetic_distances,
    pca_results = pca_results,
    clustering_results = clustering_results,
    diversity_results = diversity_results
  ))
}

# 如果直接运行此脚本，则执行分析
if (!interactive()) {
  main_analysis()
}
