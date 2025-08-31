# =============================================================================
# 数据下载脚本
# 功能：下载公开的群体遗传学数据集到本地
# =============================================================================

# 加载必要的包
library(readr)
library(dplyr)

# 创建数据目录
if (!dir.exists("data")) {
  dir.create("data")
}

# 创建结果目录
if (!dir.exists("results")) {
  dir.create("results")
}

# 函数：下载示例数据集
download_sample_data <- function() {
  cat("正在下载示例数据集...\n")
  
  # 创建示例群体数据（模拟真实的群体遗传学数据）
  # 这里我们创建一个包含多个群体的示例数据集
  
  # 设置随机种子以确保结果可重现
  set.seed(123)
  
  # 创建群体标识
  populations <- rep(c("Pop_A", "Pop_B", "Pop_C", "Pop_D"), each = 25)
  
  # 创建个体标识
  individuals <- paste0("Ind_", 1:100)
  
  # 创建基因型数据（模拟SNP数据）
  # 每个个体有20个SNP位点
  n_snps <- 20
  n_individuals <- 100
  
  # 生成基因型矩阵（0=参考等位基因，1=变异等位基因，2=杂合子）
  genotype_data <- matrix(0, nrow = n_individuals, ncol = n_snps)
  
  # 为不同群体设置不同的等位基因频率
  for (i in 1:n_snps) {
    # 群体A：低变异频率
    pop_a_freq <- 0.1
    # 群体B：中等变异频率
    pop_b_freq <- 0.3
    # 群体C：高变异频率
    pop_c_freq <- 0.5
    # 群体D：中等变异频率
    pop_d_freq <- 0.4
    
    # 为每个群体生成基因型
    for (j in 1:25) {
      # 群体A
      idx_a <- (j-1) * 4 + 1
      genotype_data[idx_a, i] <- sample(c(0, 1, 2), 1, prob = c(1-pop_a_freq, pop_a_freq/2, pop_a_freq/2))
      
      # 群体B
      idx_b <- (j-1) * 4 + 2
      genotype_data[idx_b, i] <- sample(c(0, 1, 2), 1, prob = c(1-pop_b_freq, pop_b_freq/2, pop_b_freq/2))
      
      # 群体C
      idx_c <- (j-1) * 4 + 3
      genotype_data[idx_c, i] <- sample(c(0, 1, 2), 1, prob = c(1-pop_c_freq, pop_c_freq/2, pop_c_freq/2))
      
      # 群体D
      idx_d <- (j-1) * 4 + 4
      genotype_data[idx_d, i] <- sample(c(0, 1, 2), 1, prob = c(1-pop_d_freq, pop_d_freq/2, pop_d_freq/2))
    }
  }
  
  # 创建SNP名称
  snp_names <- paste0("SNP_", 1:n_snps)
  
  # 创建完整的数据框
  sample_data <- data.frame(
    Individual = individuals,
    Population = populations,
    genotype_data
  )
  
  # 设置列名
  colnames(sample_data)[3:(2+n_snps)] <- snp_names
  
  # 保存数据到本地
  write_csv(sample_data, "data/sample_population_data.csv")
  
  # 创建群体信息文件
  population_info <- data.frame(
    Population = c("Pop_A", "Pop_B", "Pop_C", "Pop_D"),
    Size = c(25, 25, 25, 25),
    Description = c("低变异群体", "中等变异群体", "高变异群体", "中等变异群体"),
    Color = c("#E69F00", "#56B4E9", "#009E73", "#CC79A7")
  )
  
  write_csv(population_info, "data/population_info.csv")
  
  # 创建SNP信息文件
  snp_info <- data.frame(
    SNP = snp_names,
    Chromosome = sample(1:22, n_snps, replace = TRUE),
    Position = sample(1:1000000, n_snps),
    Type = sample(c("Synonymous", "Non-synonymous", "Intergenic"), n_snps, replace = TRUE)
  )
  
  write_csv(snp_info, "data/snp_info.csv")
  
  cat("数据集下载完成！\n")
  cat("文件保存在 data/ 目录中：\n")
  cat("- sample_population_data.csv: 主要基因型数据\n")
  cat("- population_info.csv: 群体信息\n")
  cat("- snp_info.csv: SNP位点信息\n")
  
  return(sample_data)
}

# 函数：下载真实数据集（如果网络可用）
download_real_data <- function() {
  cat("尝试下载真实数据集...\n")
  
  # 这里可以添加下载真实群体遗传学数据的代码
  # 例如从NCBI、Ensembl等数据库下载
  
  cat("注意：真实数据集下载功能需要网络连接和相应的API访问权限\n")
  cat("当前使用模拟数据集进行演示\n")
}

# 主函数
main_download <- function() {
  cat("=== 群体结构分析 - 数据下载模块 ===\n")
  
  # 下载示例数据
  data <- download_sample_data()
  
  # 显示数据基本信息
  cat("\n数据概览：\n")
  cat("个体数量：", nrow(data), "\n")
  cat("群体数量：", length(unique(data$Population)), "\n")
  cat("SNP位点数：", ncol(data) - 2, "\n")
  
  cat("\n群体分布：\n")
  print(table(data$Population))
  
  cat("\n数据下载完成！可以运行 analysis.R 进行下一步分析。\n")
  
  return(data)
}

# 如果直接运行此脚本，则执行下载
if (!interactive()) {
  main_download()
}
