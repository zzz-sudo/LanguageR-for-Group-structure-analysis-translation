# =============================================================================
# 群体结构分析项目配置文件
# 功能：集中管理项目的各种参数和设置
# =============================================================================

# 项目基本信息
PROJECT_NAME <- "群体结构分析项目"
PROJECT_VERSION <- "1.0.0"
PROJECT_DESCRIPTION <- "使用R语言进行群体结构分析的完整工具包"

# 数据参数设置
DATA_CONFIG <- list(
  # 数据生成参数
  n_individuals = 100,        # 总个体数
  n_populations = 4,          # 群体数量
  n_snps = 20,               # SNP位点数量
  
  # 群体特征参数
  population_sizes = c(25, 25, 25, 25),  # 各群体样本数量
  population_names = c("Pop_A", "Pop_B", "Pop_C", "Pop_D"),  # 群体名称
  population_descriptions = c("低变异群体", "中等变异群体", "高变异群体", "中等变异群体"),
  
  # 等位基因频率参数
  allele_frequencies = list(
    Pop_A = 0.1,    # 群体A的变异频率
    Pop_B = 0.3,    # 群体B的变异频率
    Pop_C = 0.5,    # 群体C的变异频率
    Pop_D = 0.4     # 群体D的变异频率
  ),
  
  # 随机种子
  random_seed = 123
)

# 分析参数设置
ANALYSIS_CONFIG <- list(
  # PCA参数
  pca_scale = TRUE,           # 是否标准化数据
  pca_center = TRUE,          # 是否中心化数据
  n_pc_display = 5,          # 显示的主成分数量
  
  # 聚类参数
  clustering_method = "ward.D2",  # 聚类方法
  max_clusters = 10,             # 最大聚类数
  optimal_cluster_method = "silhouette",  # 最佳聚类数确定方法
  
  # 遗传距离参数
  distance_method = "euclidean",  # 距离计算方法
  
  # 统计参数
  confidence_level = 0.95,    # 置信水平
  bootstrap_replicates = 1000 # 自助法重复次数
)

# 可视化参数设置
VISUALIZATION_CONFIG <- list(
  # 颜色方案
  colors = list(
    population_colors = c(
      "Pop_A" = "#E69F00",    # 橙色
      "Pop_B" = "#56B4E9",    # 蓝色
      "Pop_C" = "#009E73",    # 绿色
      "Pop_D" = "#CC79A7"     # 粉色
    ),
    gradient_colors = c("#FFFFFF", "#56B4E9", "#E69F00"),  # 热图颜色
    categorical_colors = c("#E69F00", "#56B4E9", "#009E73", "#CC79A7", "#F0E442", "#0072B2")
  ),
  
  # 图表尺寸
  plot_sizes = list(
    small = c(width = 6, height = 4),
    medium = c(width = 8, height = 6),
    large = c(width = 10, height = 8),
    extra_large = c(width = 12, height = 8)
  ),
  
  # 图表分辨率
  dpi = 300,
  
  # 字体设置
  fonts = list(
    title_size = 16,
    subtitle_size = 12,
    axis_title_size = 12,
    axis_text_size = 10,
    legend_title_size = 11,
    legend_text_size = 10
  ),
  
  # 主题设置
  theme_settings = list(
    base_theme = "theme_minimal",
    remove_grid_minor = TRUE,
    title_center = TRUE
  )
)

# 文件路径设置
PATH_CONFIG <- list(
  # 目录路径
  data_dir = "data",
  results_dir = "results",
  temp_dir = "temp",
  
  # 文件路径
  data_files = list(
    population_data = "data/sample_population_data.csv",
    population_info = "data/population_info.csv",
    snp_info = "data/snp_info.csv"
  ),
  
  results_files = list(
    analysis_results = "results/analysis_results.rds",
    analysis_report = "results/analysis_report.md"
  ),
  
  plot_files = list(
    population_pie = "results/population_distribution_pie.png",
    pca_scatter = "results/pca_scatter_plot.png",
    variance_plot = "results/variance_explained_plot.png",
    distance_heatmap = "results/genetic_distance_heatmap.png",
    clustering_dendrogram = "results/clustering_dendrogram.png",
    diversity_boxplot = "results/genetic_diversity_boxplot.png",
    snp_frequency_plot = "results/snp_frequency_distribution.png"
  )
)

# 输出设置
OUTPUT_CONFIG <- list(
  # 控制台输出
  console_output = TRUE,
  verbose = TRUE,
  
  # 文件输出
  save_results = TRUE,
  save_plots = TRUE,
  save_report = TRUE,
  
  # 输出格式
  output_formats = c("png", "pdf", "svg"),
  default_format = "png"
)

# 性能设置
PERFORMANCE_CONFIG <- list(
  # 内存管理
  memory_limit = "2GB",
  
  # 并行计算
  use_parallel = FALSE,
  n_cores = 1,
  
  # 缓存设置
  use_cache = TRUE,
  cache_dir = "cache"
)

# 函数：获取配置参数
get_config <- function(config_name = NULL) {
  if (is.null(config_name)) {
    return(list(
      DATA_CONFIG = DATA_CONFIG,
      ANALYSIS_CONFIG = ANALYSIS_CONFIG,
      VISUALIZATION_CONFIG = VISUALIZATION_CONFIG,
      PATH_CONFIG = PATH_CONFIG,
      OUTPUT_CONFIG = OUTPUT_CONFIG,
      PERFORMANCE_CONFIG = PERFORMANCE_CONFIG
    ))
  } else {
    return(get(config_name))
  }
}

# 函数：更新配置参数
update_config <- function(config_name, parameter_name, new_value) {
  if (exists(config_name) && is.list(get(config_name))) {
    config <- get(config_name)
    if (parameter_name %in% names(config)) {
      config[[parameter_name]] <- new_value
      assign(config_name, config, envir = .GlobalEnv)
      cat("配置已更新：", config_name, "$", parameter_name, " = ", new_value, "\n")
    } else {
      cat("警告：参数", parameter_name, "在配置", config_name, "中不存在\n")
    }
  } else {
    cat("错误：配置", config_name, "不存在或不是列表\n")
  }
}

# 函数：显示配置摘要
show_config_summary <- function() {
  cat("=== 群体结构分析项目配置摘要 ===\n")
  cat("项目名称：", PROJECT_NAME, "\n")
  cat("项目版本：", PROJECT_VERSION, "\n")
  cat("项目描述：", PROJECT_DESCRIPTION, "\n\n")
  
  cat("数据配置：\n")
  cat("- 个体数量：", DATA_CONFIG$n_individuals, "\n")
  cat("- 群体数量：", DATA_CONFIG$n_populations, "\n")
  cat("- SNP位点数：", DATA_CONFIG$n_snps, "\n\n")
  
  cat("分析配置：\n")
  cat("- PCA标准化：", ANALYSIS_CONFIG$pca_scale, "\n")
  cat("- 聚类方法：", ANALYSIS_CONFIG$clustering_method, "\n")
  cat("- 距离方法：", ANALYSIS_CONFIG$distance_method, "\n\n")
  
  cat("可视化配置：\n")
  cat("- 图表分辨率：", VISUALIZATION_CONFIG$dpi, " DPI\n")
  cat("- 默认图表尺寸：", VISUALIZATION_CONFIG$plot_sizes$medium["width"], "x", 
      VISUALIZATION_CONFIG$plot_sizes$medium["height"], "\n\n")
  
  cat("输出配置：\n")
  cat("- 保存结果：", OUTPUT_CONFIG$save_results, "\n")
  cat("- 保存图表：", OUTPUT_CONFIG$save_plots, "\n")
  cat("- 默认格式：", OUTPUT_CONFIG$default_format, "\n")
}

# 函数：创建必要的目录
create_directories <- function() {
  dirs <- c(PATH_CONFIG$data_dir, PATH_CONFIG$results_dir, PATH_CONFIG$temp_dir)
  
  for (dir in dirs) {
    if (!dir.exists(dir)) {
      dir.create(dir, recursive = TRUE)
      cat("创建目录：", dir, "\n")
    }
  }
}

# 函数：检查配置有效性
validate_config <- function() {
  cat("正在验证配置...\n")
  
  # 检查数据配置
  if (DATA_CONFIG$n_individuals <= 0) {
    cat("错误：个体数量必须大于0\n")
    return(FALSE)
  }
  
  if (DATA_CONFIG$n_populations <= 0) {
    cat("错误：群体数量必须大于0\n")
    return(FALSE)
  }
  
  if (DATA_CONFIG$n_snps <= 0) {
    cat("错误：SNP位点数量必须大于0\n")
    return(FALSE)
  }
  
  # 检查路径配置
  for (path in unlist(PATH_CONFIG$data_files)) {
    dir <- dirname(path)
    if (!dir.exists(dir)) {
      cat("警告：目录不存在：", dir, "\n")
    }
  }
  
  cat("配置验证完成！\n")
  return(TRUE)
}

# 初始化配置
cat("群体结构分析项目配置文件已加载\n")
cat("使用 show_config_summary() 查看配置摘要\n")
cat("使用 get_config() 获取配置参数\n")
cat("使用 update_config() 更新配置参数\n")
