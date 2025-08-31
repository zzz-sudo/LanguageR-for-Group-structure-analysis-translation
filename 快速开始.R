# =============================================================================
# 群体结构分析项目 - 快速开始脚本
# 功能：帮助用户快速上手项目
# 作者：群体结构分析项目
# =============================================================================

cat("=== 群体结构分析项目 - 快速开始 ===\n")
cat("欢迎使用群体结构分析工具！\n\n")

# 检查R版本
r_version <- R.version.string
cat("R版本：", r_version, "\n")

# 检查工作目录
cat("当前工作目录：", getwd(), "\n")

# 检查必要文件
cat("\n检查项目文件...\n")
required_files <- c("main.R", "data_download.R", "analysis.R", "visualization.R", "config.R")
missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  cat("❌ 以下文件缺失：", paste(missing_files, collapse = ", "), "\n")
  cat("请确保所有必要的文件都在当前目录中\n")
  stop("项目文件不完整，无法继续")
} else {
  cat("✅ 所有必要的项目文件都存在\n")
}

# 创建必要目录
cat("\n创建项目目录...\n")
dirs_to_create <- c("data", "results", "temp")
for (dir in dirs_to_create) {
  if (!dir.exists(dir)) {
    dir.create(dir)
    cat("✅ 创建目录：", dir, "\n")
  } else {
    cat("✅ 目录已存在：", dir, "\n")
  }
}

# 加载配置文件
cat("\n加载项目配置...\n")
tryCatch({
  source("config.R")
  cat("✅ 配置文件加载成功\n")
}, error = function(e) {
  cat("❌ 配置文件加载失败：", e$message, "\n")
  stop("无法加载配置文件")
})

# 检查R包
cat("\n检查R包...\n")
required_packages <- c("readr", "dplyr", "tidyr", "ggplot2", "cluster", "factoextra")

missing_packages <- c()
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    missing_packages <- c(missing_packages, pkg)
    cat("❌ 包缺失：", pkg, "\n")
  } else {
    cat("✅ 包已安装：", pkg, "\n")
  }
}

if (length(missing_packages) > 0) {
  cat("\n⚠️  以下R包缺失：", paste(missing_packages, collapse = ", "), "\n")
  cat("建议运行以下命令安装：\n")
  cat("source('install_packages.R')\n")
  
  # 询问是否自动安装
  cat("\n是否自动安装缺失的包？(y/n): ")
  user_input <- readline()
  
  if (tolower(user_input) %in% c("y", "yes", "是")) {
    cat("正在安装缺失的包...\n")
    tryCatch({
      source("install_packages.R")
      cat("✅ 包安装完成\n")
    }, error = function(e) {
      cat("❌ 包安装失败：", e$message, "\n")
      cat("请手动运行：source('install_packages.R')\n")
    })
  } else {
    cat("请手动安装缺失的包后再继续\n")
    cat("运行命令：source('install_packages.R')\n")
  }
}

# 显示项目信息
cat("\n=== 项目信息 ===\n")
cat("项目名称：", PROJECT_NAME, "\n")
cat("项目版本：", PROJECT_VERSION, "\n")
cat("项目描述：", PROJECT_DESCRIPTION, "\n")

# 显示配置摘要
cat("\n=== 当前配置 ===\n")
cat("数据配置：", DATA_CONFIG$n_individuals, "个个体，", 
    DATA_CONFIG$n_populations, "个群体，", DATA_CONFIG$n_snps, "个SNP位点\n")
cat("分析配置：PCA标准化=", ANALYSIS_CONFIG$pca_scale, 
    "，聚类方法=", ANALYSIS_CONFIG$clustering_method, "\n")
cat("可视化配置：分辨率=", VISUALIZATION_CONFIG$dpi, " DPI\n")

# 提供使用选项
cat("\n=== 使用选项 ===\n")
cat("1. 运行演示脚本（推荐新手）：\n")
cat("   source('demo.R')\n\n")

cat("2. 运行完整分析流程：\n")
cat("   source('main.R')\n\n")

cat("3. 分步运行：\n")
cat("   # 第一步：数据下载\n")
cat("   source('data_download.R')\n")
cat("   main_download()\n\n")
cat("   # 第二步：数据分析\n")
cat("   source('analysis.R')\n")
cat("   main_analysis()\n\n")
cat("   # 第三步：可视化\n")
cat("   source('visualization.R')\n")
cat("   main_visualization()\n\n")

cat("4. 查看配置：\n")
cat("   show_config_summary()\n\n")

cat("5. 修改配置：\n")
cat("   update_config('DATA_CONFIG', 'n_individuals', 200)\n\n")

# 推荐新手流程
cat("=== 推荐新手流程 ===\n")
cat("1. 首先运行演示脚本了解基本功能：\n")
cat("   source('demo.R')\n\n")

cat("2. 然后运行完整分析流程：\n")
cat("   source('main.R')\n\n")

cat("3. 查看结果文件：\n")
cat("   - 数据文件：data/ 目录\n")
cat("   - 分析结果：results/ 目录\n")
cat("   - 可视化图表：results/ 目录\n")
cat("   - 分析报告：results/analysis_report.md\n\n")

# 检查是否要运行演示
cat("是否现在运行演示脚本？(y/n): ")
user_input <- readline()

if (tolower(user_input) %in% c("y", "yes", "是")) {
  cat("\n正在运行演示脚本...\n")
  tryCatch({
    source("demo.R")
    cat("\n✅ 演示脚本运行完成！\n")
  }, error = function(e) {
    cat("❌ 演示脚本运行失败：", e$message, "\n")
  })
} else {
  cat("\n好的，您可以稍后手动运行演示脚本\n")
}

# 最终提示
cat("\n=== 快速开始完成 ===\n")
cat("🎉 项目已准备就绪！\n")
cat("📚 详细使用说明请查看：使用说明.md\n")
cat("🔧 配置文件：config.R\n")
cat("📊 演示脚本：demo.R\n")
cat("🚀 主程序：main.R\n")
cat("📁 结果将保存在：results/ 目录\n")

cat("\n祝您使用愉快！如有问题，请查看使用说明文档。\n")
cat("=== 快速开始脚本执行完成 ===\n")
