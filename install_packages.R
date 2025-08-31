# =============================================================================
# R包安装脚本
# 功能：安装群体结构分析所需的R包
# =============================================================================

cat("=== 群体结构分析项目 - R包安装脚本 ===\n")

# 定义需要安装的包
required_packages <- c(
  "readr",      # 数据读取
  "dplyr",      # 数据处理
  "tidyr",      # 数据整理
  "ggplot2",    # 数据可视化
  "cluster",    # 聚类分析
  "factoextra", # 聚类可视化
  "ggrepel",    # 标签避免重叠
  "RColorBrewer", # 颜色方案
  "corrplot",   # 相关性图
  "pheatmap"    # 热图
)

# 检查并安装包
cat("正在检查并安装必要的R包...\n")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat("正在安装包：", pkg, "\n")
    tryCatch({
      install.packages(pkg, dependencies = TRUE)
      cat("包", pkg, "安装成功！\n")
    }, error = function(e) {
      cat("包", pkg, "安装失败：", e$message, "\n")
    })
  } else {
    cat("包", pkg, "已安装\n")
  }
}

# 尝试安装生物信息学相关的包（可选）
bio_packages <- c("adegenet", "poppr")

cat("\n尝试安装生物信息学相关包（可选）...\n")

for (pkg in bio_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat("正在安装包：", pkg, "\n")
    tryCatch({
      if (!requireNamespace("BiocManager", quietly = TRUE)) {
        install.packages("BiocManager")
      }
      BiocManager::install(pkg)
      cat("包", pkg, "安装成功！\n")
    }, error = function(e) {
      cat("包", pkg, "安装失败：", e$message, "\n")
      cat("注意：生物信息学包需要Bioconductor环境\n")
    })
  } else {
    cat("包", pkg, "已安装\n")
  }
}

# 验证安装
cat("\n=== 包安装验证 ===\n")

successful_packages <- c()
failed_packages <- c()

for (pkg in required_packages) {
  if (require(pkg, character.only = TRUE, quietly = TRUE)) {
    successful_packages <- c(successful_packages, pkg)
    cat("✓", pkg, "加载成功\n")
  } else {
    failed_packages <- c(failed_packages, pkg)
    cat("✗", pkg, "加载失败\n")
  }
}

# 总结
cat("\n=== 安装总结 ===\n")
cat("成功安装的包数量：", length(successful_packages), "\n")
cat("安装失败的包数量：", length(failed_packages), "\n")

if (length(failed_packages) > 0) {
  cat("安装失败的包：", paste(failed_packages, collapse = ", "), "\n")
  cat("请检查网络连接或手动安装这些包\n")
} else {
  cat("所有必要的包都已成功安装！\n")
  cat("现在可以运行 main.R 开始群体结构分析\n")
}

cat("\n安装脚本执行完成！\n")
