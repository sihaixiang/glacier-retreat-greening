## ===============================================================
## 0. 加载/安装必要 R 包 + 并行环境
## ===============================================================
packages <- c(
  "readxl", "dplyr", "ranger",
  "ggplot2", "tibble", "pdp", "rlang", "RColorBrewer",
  "doParallel", "foreach", "fastshap", "shapviz", "progress"
)

# 如果没装，自动安装，设置 CRAN 源为云镜像
# installed <- rownames(installed.packages())
# to_install <- setdiff(packages, installed)
# if (length(to_install) > 0) {
#   try(install.packages(to_install, repos = "https://cloud.r-project.org", dependencies = TRUE),
#       silent = TRUE)
# }

lapply(packages, library, character.only = TRUE)

set.seed(123)  # 结果可重复

## ---------------- 并行设置 ----------------
n_cores <- max(1, parallel::detectCores() - 1)
cl <- parallel::makeCluster(n_cores)
doParallel::registerDoParallel(cl)
message("[Parallel] 使用核心数: ", n_cores)

# 进度条工具：统一格式
new_pb <- function(total, fmt = "[:bar] :current/:total (:percent) ETA: :eta") {
  progress::progress_bar$new(total = total, format = fmt, clear = FALSE, width = 60)
}

## ===============================================================
## 全局出图风格：坐标轴黑线、字体 Arial、文字黑色
## 作用于所有 ggplot2 图（包含 pdp::autoplot 返回的 ggplot）
## ===============================================================
theme_set(
  theme_classic(base_size = 24, base_family = "Arial") +
    theme(
      text        = element_text(color = "black", size = 24),
      axis.title  = element_text(color = "black", size = 24),
      axis.text   = element_text(color = "black", size = 24),
      axis.ticks  = element_line(color = "black"),
      axis.line.x = element_line(color = "black", linewidth = 0.5),
      axis.line.y = element_line(color = "black", linewidth = 0.5),
      panel.grid  = element_blank(),
      legend.text  = element_text(color = "black", size = 24),
      legend.title = element_text(color = "black", size = 24),
      plot.title   = element_text(color = "black", size = 24)
    )
)


pdp2d_fill_colors <- colorRampPalette(rev(brewer.pal(n = 7, name = "RdYlBu")))(100)
pdp2d_color_palette_name <- "RdYlBu"
pdp2d_color_direction <- -1


## ===============================================================
## 1. 读入 Excel 数据 & 基本配置
## ===============================================================
# 修改成你自己的 Excel 文件路径
excel_path <- "C:/Users/dell/Desktop/RF_new20260405/final_data20260405.xlsx"

data <- read_excel(excel_path)

# 检查列名（确认跟你提供的一致）
print(colnames(data))

# 目标变量和自变量（与你给的一致）
y_var  <- "NDVI"
x_vars <- c("Slope", "Aspect",
            "Mean Temperature of Wettest Quarter",
            "SWI", "lagYears",
            "Distance to Glacier",
            "Topographic Position Index",
            "Glacier Form",
            "Frontal Characteristic",
            "Longitudinal Profile",
            "Moraines 1",
            "Moraines 2",
            "Primary Class",
            "Tongue Activity",
            "Distance to Vegetation")

# 显示名称映射：用于出图时替换展示文本
label_var <- function(nm) {
  if (is.null(nm)) return(nm)
  if (identical(nm, "NDVI")) return("NDVI Change Rate")
  if (identical(nm, "SWI"))  return("SWI Change Rate")
  nm
}

# 明确哪些是分类变量（带空格的写成字符串即可）
cat_vars <- c("Primary Class", "Glacier Form", "Frontal Characteristic",
              "Longitudinal Profile", "Moraines 1", "Moraines 2",
              "Tongue Activity")

## 如果这些列在表里是数字编码（0,1,2...），这里先转成 factor
data[cat_vars] <- lapply(data[cat_vars], function(x) factor(x))

# 统一引用：待过滤缺失类别的终碛变量
moraine_vars <- c("Moraines 1", "Moraines 2")

var_group_map <- c(
  "Slope" = "Topographic",
  "Aspect" = "Topographic",
  "Topographic Position Index" = "Topographic",
  
  "Mean Temperature of Wettest Quarter" = "Climate",
  "SWI" = "Climate",
  
  "lagYears" = "Climate",
  "Distance to Glacier" = "Spatial",
  "Distance to Vegetation" = "Spatial",
  
  "Glacier Form" = "Glacier",
  "Frontal Characteristic" = "Glacier",
  "Longitudinal Profile" = "Glacier",
  "Moraines 1" = "Glacier",
  "Moraines 2" = "Glacier",
  "Primary Class" = "Glacier",
  "Tongue Activity" = "Glacier"
)

# 颜色映射（按你的 4 类：Topographic / Climate / Spatial / Glacier）
group_colors <- c(
  "Climate"     = "#5B8FA8",   # 柔和蓝，低饱和，高级稳重
  "Spatial"     = "#E1965C",   # 柔橙，不刺眼，Nature 最常用橙色
  "Topographic" = "#4A7C59",   # 高级绿，偏灰，地形类常用
  "Glacier"     = "#8E77B8"    # 柔紫，冰川类非常合适
)


## ===============================================================
## 2. 用你给的 category_labels 做“人类可读”的 factor 标签
## ===============================================================
category_labels <- list(
  "Primary Class" = c(
    "0" = "Miscellaneous",
    "2" = "Ice Field",
    "3" = "Ice Cap",
    "4" = "Outlet Glacier",
    "5" = "Valley Glacier",
    "6" = "Mountain Glacier",
    "7" = "Glacieret and Snowfield"
  ),
  "Glacier Form" = c(
    "0" = "Miscellaneous",
    "1" = "Compound Basins",
    "2" = "Compound Basin",
    "3" = "Simple Basin",
    "4" = "Cirque",
    "5" = "Niche",
    "6" = "Crater",
    "7" = "Ice Apron",
    "8" = "Group",
    "9" = "Remnant"
  ),
  "Frontal Characteristic" = c(
    "0" = "Miscellaneous",
    "1" = "Piedmont",
    "2" = "Expanded Foot",
    "3" = "Lobed",
    "4" = "Calving",
    "5" = "Confluent",
    "7" = "Irregular, mainly debris-covered"
  ),
  "Longitudinal Profile" = c(
    "0" = "Miscellaneous",
    "1" = "Even/Regular",
    "2" = "Hanging",
    "3" = "Cascading",
    "4" = "Ice Fall",
    "5" = "Interrupted"
  ),
  "Tongue Activity" = c(
    "0" = "Uncertain",
    "1" = "Marked retreat",
    "2" = "Slight retreat",
    "3" = "Stationary",
    "4" = "Slight advance",
    "5" = "Marked advance",
    "6" = "Possible surge",
    "7" = "Known surge",
    "8" = "Oscillating"
  ),
  "Moraines 1" = c(
    "0" = "No moraines",
    "1" = "Terminal moraine",
    "2" = "Lateral and/or medial moraine",
    "3" = "Push moraine",
    "4" = "Combination of terminal and lateral/medial moraines",
    "5" = "Combination of terminal and push moraines",
    "6" = "Combination of lateral/medial and push moraines",
    "7" = "Combination of terminal, lateral/medial, and push moraines",
    "8" = "Debris present, uncertain if moraine-related",
    "9" = "Moraines present, but type is uncertain or not classified"
  ),
  "Moraines 2" = c(
    "0" = "No moraines",
    "1" = "Terminal moraine",
    "2" = "Lateral and/or medial moraine",
    "3" = "Push moraine",
    "4" = "Combination of terminal and lateral/medial moraines",
    "5" = "Combination of terminal and push moraines",
    "6" = "Combination of lateral/medial and push moraines",
    "7" = "Combination of terminal, lateral/medial, and push moraines",
    "8" = "Debris present, uncertain if moraine-related",
    "9" = "Moraines present, but type is uncertain or not classified"
  )
)

# 先把 Moraines 1/2 中的 NA 显式变成 "Missing" 类别，避免 ranger 报 NA 错
null_factorize <- function(x) {
  x <- as.character(x)
  x[is.na(x) | x == "NA"] <- "Missing"
  factor(x)
}

for (v in c("Moraines 1", "Moraines 2")) {
  if (v %in% names(data)) {
    data[[v]] <- null_factorize(data[[v]])
  }
}

# 应用映射：把 0/1/2... 转成描述性的 label
for (v in names(category_labels)) {
  if (v %in% colnames(data)) {
    mapping <- category_labels[[v]]           # named character
    # 原始列转换为字符后，用映射
    new_labels <- mapping[as.character(data[[v]])]
    # 对于不在 mapping 里的取值，保留原始字符，避免变成 NA
    idx_na <- is.na(new_labels) & !is.na(data[[v]])
    if (any(idx_na)) {
      new_labels[idx_na] <- as.character(data[[v]])[idx_na]
    }
    data[[v]] <- factor(new_labels)
  }
}


# 把分类变量的“描述性标签”转换回“数字编码”的 factor
factor_to_code <- function(var_name, x) {
  # x 一般是 factor，里面现在是英文描述
  mapping <- category_labels[[var_name]]
  if (is.null(mapping)) return(x)  # 没有映射表就原样返回
  
  x_chr <- as.character(x)
  # mapping 的 names 是 "0", "1", ...；值是英文描述
  codes <- names(mapping)[match(x_chr, unname(mapping))]
  # 没匹配上的（比如 Missing），保留原字符，避免 NA
  codes[is.na(codes)] <- x_chr[is.na(codes)]
  
  factor(codes, levels = sort(unique(codes)))
}


# 将分类变量的“描述性标签”映射回其“数字编码”的轴刻度标签
get_cat_code_labeller <- function(var_name) {
  if (!exists("category_labels")) return(identity)
  mapping <- category_labels[[var_name]]
  if (is.null(mapping)) return(identity)
  function(x) {
    codes <- names(mapping)[match(x, unname(mapping))]
    ifelse(is.na(codes), x, codes)
  }
}


## ===============================================================
## 3. 处理 type 分组（核心：两个类别分别建随机森林）
## ===============================================================

data$type <- factor(
  data$type,
  levels = c(1, 2),
  labels = c("CLVR",
             "VLAR")
)

# 分别取两类数据
data_vlc <- data %>% filter(type == "CLVR")
data_clv <- data %>% filter(type == "VLAR")

# 随机森林公式：NDVI ~ Slope + Aspect + ...（自动加反引号）
formula_rf <- as.formula(
  paste(y_var, "~", paste(sprintf("`%s`", x_vars), collapse = " + "))
)


## ===============================================================
## 4. 用 x/y 接口建立随机森林模型（避免公式解析列名）
##      —— 并行大规模调参版本
## ===============================================================

# 检查 x_vars 是否都在列名中（有错会提前报出来）
missing_x <- setdiff(x_vars, colnames(data))
if (length(missing_x) > 0) {
  stop("这些 x_vars 在数据中找不到列名：\n",
       paste(missing_x, collapse = ", "))
}

## ----------------- 并行调参函数（改造版） -----------------
tune_ranger_model <- function(data_df, y_name, x_names,
                              num.trees.grid = c(400, 600, 800),
                              mtry.grid = NULL,
                              min.node.size.grid = c(3, 5, 10),
                              sample.fraction.grid = c(0.6, 0.7, 0.8),
                              splitrule.grid = c("variance", "extratrees"),
                              seed = 123,
                              cv_folds = 0,
                              cv_seed = 123,
                              max_configs = 80) {
  set.seed(seed)
  y_vec <- data_df[[y_name]]
  p <- length(x_names)
  if (is.null(mtry.grid)) {
    mtry.grid <- unique(c(max(1, floor(sqrt(p))),
                          max(1, floor(p/3)),
                          max(1, floor(p/2))))
  }
  grid <- expand.grid(num.trees = num.trees.grid,
                      mtry = mtry.grid,
                      min.node.size = min.node.size.grid,
                      sample.fraction = sample.fraction.grid,
                      splitrule = splitrule.grid,
                      KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  if (nrow(grid) > max_configs) {
    grid <- grid[sample(seq_len(nrow(grid)), max_configs), , drop = FALSE]
  }
  
  base_var <- var(y_vec, na.rm = TRUE)
  
  # ===== 使用 foreach 并行遍历参数组合 =====
  message("[TUNE] 总配置数: ", nrow(grid))
  
  tune_res <- foreach::foreach(i = seq_len(nrow(grid)),
                               .combine = rbind,
                               .packages = c("ranger")) %dopar% {
                                 g <- grid[i, ]
                                 # 基础模型（带 OOB）
                                 fit <- tryCatch(
                                   ranger::ranger(
                                     x = data_df[, x_names, drop = FALSE],
                                     y = y_vec,
                                     importance = "permutation",
                                     num.trees = g$num.trees,
                                     mtry = g$mtry,
                                     min.node.size = g$min.node.size,
                                     sample.fraction = g$sample.fraction,
                                     splitrule = g$splitrule,
                                     respect.unordered.factors = "partition",
                                     verbose = FALSE
                                   ),
                                   error = function(e) NULL
                                 )
                                 
                                 if (is.null(fit)) {
                                   return(data.frame(
                                     num.trees = g$num.trees,
                                     mtry = g$mtry,
                                     min.node.size = g$min.node.size,
                                     sample.fraction = g$sample.fraction,
                                     splitrule = g$splitrule,
                                     oob_mse = NA_real_, oob_r2 = NA_real_,
                                     cv_mse = NA_real_, cv_r2 = NA_real_,
                                     stringsAsFactors = FALSE
                                   ))
                                 }
                                 
                                 oob_mse <- fit$prediction.error
                                 oob_r2 <- if (!is.null(oob_mse) && !is.na(oob_mse) && base_var > 0) 1 - oob_mse / base_var else NA_real_
                                 
                                 cv_mse <- NA_real_
                                 cv_r2  <- NA_real_
                                 
                                 # 可选的 CV（每个配置内串行，以避免嵌套并行）
                                 if (cv_folds > 1) {
                                   set.seed(cv_seed)
                                   fold_ids <- sample(rep(seq_len(cv_folds), length.out = nrow(data_df)))
                                   fold_err <- numeric(cv_folds)
                                   for (fold in seq_len(cv_folds)) {
                                     train_idx <- fold_ids != fold
                                     test_idx  <- !train_idx
                                     fit_cv <- tryCatch(
                                       ranger::ranger(
                                         x = data_df[train_idx, x_names, drop = FALSE],
                                         y = y_vec[train_idx],
                                         importance = "none",
                                         num.trees = g$num.trees,
                                         mtry = g$mtry,
                                         min.node.size = g$min.node.size,
                                         sample.fraction = g$sample.fraction,
                                         splitrule = g$splitrule,
                                         respect.unordered.factors = "partition",
                                         verbose = FALSE
                                       ),
                                       error = function(e) NULL
                                     )
                                     if (is.null(fit_cv)) {
                                       fold_err[fold] <- NA_real_
                                     } else {
                                       preds <- predict(fit_cv, data = data_df[test_idx, x_names, drop = FALSE])$predictions
                                       obs   <- y_vec[test_idx]
                                       fold_err[fold] <- mean((obs - preds) ^ 2, na.rm = TRUE)
                                     }
                                   }
                                   cv_mse <- mean(fold_err, na.rm = TRUE)
                                   cv_r2  <- if (!is.na(cv_mse) && base_var > 0) 1 - cv_mse / base_var else NA_real_
                                 }
                                 
                                 data.frame(
                                   num.trees = g$num.trees,
                                   mtry = g$mtry,
                                   min.node.size = g$min.node.size,
                                   sample.fraction = g$sample.fraction,
                                   splitrule = as.character(g$splitrule),
                                   oob_mse = oob_mse, oob_r2 = oob_r2,
                                   cv_mse = cv_mse, cv_r2 = cv_r2,
                                   stringsAsFactors = FALSE
                                 )
                               }
  
  res_df <- as.data.frame(tune_res, stringsAsFactors = FALSE)
  
  # 确保数值列为 numeric
  num_cols <- c("num.trees", "mtry", "min.node.size", "sample.fraction",
                "oob_mse", "oob_r2", "cv_mse", "cv_r2")
  for (cc in num_cols) {
    if (cc %in% names(res_df)) {
      res_df[[cc]] <- as.numeric(res_df[[cc]])
    }
  }
  
  score_col <- if (cv_folds > 1 && any(!is.na(res_df$cv_mse))) "cv_mse" else "oob_mse"
  valid_idx <- which(!is.na(res_df[[score_col]]))
  if (length(valid_idx) == 0) {
    warning("调参全部失败，回退到默认参数 (num.trees=500, mtry=sqrt(p))")
    fallback_model <- ranger::ranger(
      x = data_df[, x_names],
      y = y_vec,
      importance = "permutation",
      num.trees = 500,
      mtry = max(1, floor(sqrt(length(x_names)))),
      splitrule = "variance",
      respect.unordered.factors = "partition",
      verbose = FALSE
    )
    return(list(model = fallback_model,
                grid_results = res_df,
                best = data.frame(num.trees = 500,
                                  mtry = max(1, floor(sqrt(length(x_names)))),
                                  min.node.size = NA_real_,
                                  sample.fraction = NA_real_,
                                  splitrule = "variance",
                                  oob_mse = NA_real_, oob_r2 = NA_real_,
                                  cv_mse = NA_real_, cv_r2 = NA_real_)))
  }
  
  # 选择最优：优先最小 score_col
  best_idx_rel <- which.min(res_df[[score_col]][valid_idx])
  best_idx <- valid_idx[best_idx_rel]
  best_par <- res_df[best_idx, ]
  
  best_model <- ranger::ranger(
    x = data_df[, x_names],
    y = y_vec,
    importance = "permutation",
    num.trees = as.integer(best_par$num.trees),
    mtry = as.integer(best_par$mtry),
    min.node.size = if (!is.na(best_par$min.node.size)) as.integer(best_par$min.node.size) else NULL,
    sample.fraction = if (!is.na(best_par$sample.fraction)) best_par$sample.fraction else NULL,
    splitrule = best_par$splitrule,
    respect.unordered.factors = "partition",
    verbose = FALSE
  )
  
  list(model = best_model, grid_results = res_df, best = best_par)
}

# 调参并训练两组模型（保持你原来的参数设置）
tuned_vlc <- tune_ranger_model(data_vlc, y_var, x_vars,
                               cv_folds = 3,
                               max_configs = 70)
rf_vlc <- tuned_vlc$model

tuned_clv <- tune_ranger_model(data_clv, y_var, x_vars,
                               cv_folds = 3,
                               max_configs = 70)
rf_clv <- tuned_clv$model

message("[BEST CLVR] ", paste(names(tuned_vlc$best), tuned_vlc$best, sep = "=", collapse = ", "))
message("[BEST VLAR] ", paste(names(tuned_clv$best), tuned_clv$best, sep = "=", collapse = ", "))

print_ranger_safe <- function(model_obj, label = NULL) {
  tmp <- model_obj
  if (is.list(tmp$splitrule)) {
    tmp$splitrule <- paste(unlist(tmp$splitrule), collapse = ", ")
  }
  if (!is.null(label)) {
    cat("---", label, "---\n")
  }
  print(tmp)
}

# 保存调参结果到 Importance 目录（追加 CSV）
try({
  tune_out_dir <- "C:/Users/dell/Desktop/RF_new20260405/Importance"
  dir.create(tune_out_dir, showWarnings = FALSE)
  utils::write.csv(tuned_vlc$grid_results,
                   file = file.path(tune_out_dir, "TuningResults_CLVR.csv"),
                   row.names = FALSE)
  utils::write.csv(tuned_clv$grid_results,
                   file = file.path(tune_out_dir, "TuningResults_VLAR.csv"),
                   row.names = FALSE)
}, silent = TRUE)

print_ranger_safe(rf_vlc, "CLVR")
print_ranger_safe(rf_clv, "VLAR")


## ===============================================================
## 5. 变量重要性：百分比 + 分组着色 + 显著性
##    （下面开始为你的原出图流程，未改动）
## ===============================================================

library(ggplot2)
library(tibble)
library(dplyr)

# ----------------------------
# 1. 提取原始 permutation importance
# ----------------------------
imp_vlc <- data.frame(
  variable   = names(rf_vlc$variable.importance),
  importance = as.numeric(rf_vlc$variable.importance),
  row.names  = NULL
) %>%
  mutate(variable_lab = vapply(variable, label_var, character(1)))

imp_clv <- data.frame(
  variable   = names(rf_clv$variable.importance),
  importance = as.numeric(rf_clv$variable.importance),
  row.names  = NULL
) %>%
  mutate(variable_lab = vapply(variable, label_var, character(1)))


# ----------------------------
# 2. 变量分组映射（你提供的表）
# ----------------------------
var_group_map <- c(
  "Slope"                            = "Topographic",
  "Aspect"                           = "Topographic",
  "Mean Temperature of Wettest Quarter" = "Climate",
  "SWI"                              = "Climate",
  "lagYears"                         = "Climate",
  "Distance to Glacier"              = "Spatial",
  "Topographic Position Index"       = "Topographic",
  "Glacier Form"                     = "Glacier",
  "Frontal Characteristic"           = "Glacier",
  "Longitudinal Profile"             = "Glacier",
  "Moraines 1"                       = "Glacier",
  "Moraines 2"                       = "Glacier",
  "Primary Class"                    = "Glacier",
  "Tongue Activity"                  = "Glacier",
  "Distance to Vegetation"           = "Spatial"
)

# 统一分组顺序
group_levels <- c("Climate", "Topographic", "Glacier", "Spatial")

# ----------------------------
# 3. 百分比化 + 取绝对值 + 分组
# ----------------------------
normalize_importance <- function(df) {
  df$group <- var_group_map[df$variable]
  df$group <- factor(df$group, levels = group_levels)
  
  df$importance_raw <- df$importance
  df$importance_mag <- abs(df$importance)
  
  total <- sum(df$importance_mag)
  if (!is.finite(total) || total <= 0) {
    df$importance_pct <- 0
  } else {
    df$importance_pct <- 100 * df$importance_mag / total
  }
  
  df %>%
    arrange(desc(importance_pct))
}

imp_vlc <- normalize_importance(imp_vlc)
imp_clv <- normalize_importance(imp_clv)


# ----------------------------
# 4. Altmann P 值（保留你的显著性检验 + 并行 fallback）
# ----------------------------
attach_importance_significance <- function(model, data_df, formula_obj, imp_df,
                                           y_name, x_vars, nperm = 100) {
  pvec <- tryCatch({
    pv <- ranger::importance_pvalues(
      model, data = data_df, formula = formula_obj,
      method = "altmann", num.permutations = nperm
    )
    stats::setNames(pv$pvalue, pv$variable)
  }, error = function(e) NULL)
  
  need_fallback <- is.null(pvec) || any(is.na(pvec[imp_df$variable]))
  
  if (need_fallback) {
    set.seed(123)
    obs_imp <- stats::setNames(imp_df$importance_mag, imp_df$variable)
    pnames  <- imp_df$variable
    
    # ===== 使用 foreach 并行做 permutation fallback =====
    perm_mat <- foreach::foreach(k = seq_len(nperm),
                                 .combine = cbind,
                                 .packages = c("ranger")) %dopar% {
                                   y_perm <- sample(data_df[[y_name]])
                                   fit_perm <- tryCatch(
                                     ranger::ranger(
                                       x = data_df[, x_vars, drop = FALSE],
                                       y = y_perm,
                                       importance = "permutation",
                                       num.trees = model$num.trees,
                                       mtry      = model$mtry,
                                       respect.unordered.factors = "partition",
                                       verbose = FALSE
                                     ),
                                     error = function(e) NULL
                                   )
                                   if (is.null(fit_perm)) {
                                     rep(NA_real_, length(pnames))
                                   } else {
                                     vi <- stats::setNames(
                                       as.numeric(fit_perm$variable.importance),
                                       names(fit_perm$variable.importance)
                                     )
                                     abs(vi[pnames])
                                   }
                                 }
    
    perm_mat <- as.matrix(perm_mat)
    rownames(perm_mat) <- pnames
    
    pcalc <- vapply(pnames, function(v) {
      obs <- obs_imp[[v]]
      per <- perm_mat[v, ]
      per <- per[!is.na(per)]
      if (length(per) == 0) return(NA_real_)
      mean(per >= obs)
    }, numeric(1))
    
    pvec <- stats::setNames(pcalc, pnames)
  }
  
  imp_df %>%
    mutate(
      pvalue = unname(pvec[variable]),
      signif = ifelse(!is.na(pvalue) & pvalue < 0.05, "Yes", "No")
    )
}

imp_vlc <- attach_importance_significance(rf_vlc, data_vlc, formula_rf, imp_vlc, y_var, x_vars)
imp_clv <- attach_importance_significance(rf_clv, data_clv, formula_rf, imp_clv, y_var, x_vars)

print(imp_vlc)
print(imp_clv)


# ----------------------------
# 5. 画“百分比 + 分组着色”的重要性条形图
# （以下出图代码保持原样）
# ----------------------------
imp_dir <- "C:/Users/dell/Desktop/RF_new20260405/Importance"
dir.create(imp_dir, showWarnings = FALSE)

# 组别颜色（你可以按需要微调）
group_colors <- c(
  "Climate"    = "#2b6a9995",
  "Topographic"= "#f16c2370",
  "Glacier"    = "#1b7c3d",
  "Spatial"      = "#99999980"
)

# CLVR
p_imp_vlc <- ggplot(imp_vlc,
                    aes(x = reorder(variable_lab, importance_pct),
                        y = importance_pct,
                        fill = group)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = group_colors,
                    name = "Group") +
  labs(x = NULL,
       y = "Importance (%)",
       title = "Variable Importance (%) - CLVR") +
  theme(legend.position = "right")

print(p_imp_vlc)

ggsave(
  filename = file.path(imp_dir, "VariableImportance_CLVR_Percent_Grouped.png"),
  plot     = p_imp_vlc,
  width    = 14,
  height   = 10,
  dpi      = 300
)

# VLAR
p_imp_clv <- ggplot(imp_clv,
                    aes(x = reorder(variable_lab, importance_pct),
                        y = importance_pct,
                        fill = group)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = group_colors,
                    name = "Group") +
  labs(x = NULL,
       y = "Importance (%)",
       title = "Variable Importance (%) - VLAR") +
  theme(legend.position = "right")

print(p_imp_clv)

ggsave(
  filename = file.path(imp_dir, "VariableImportance_VLAR_Percent_Grouped.png"),
  plot     = p_imp_clv,
  width    = 14,
  height   = 10,
  dpi      = 300
)

# 导出 imp_vlc / imp_clv 到 CSV 与 RDS（覆盖写入），并保存一个只含关键列的精简表
imp_out_dir <- "C:/Users/dell/Desktop/RF_new20260405/Importance"
dir.create(imp_out_dir, showWarnings = FALSE, recursive = TRUE)

tryCatch({
  # 全表导出
  write.csv(imp_vlc, file.path(imp_out_dir, "imp_vlc_full.csv"), row.names = FALSE)
  write.csv(imp_clv, file.path(imp_out_dir, "imp_clv_full.csv"), row.names = FALSE)
  
  # 精简列（只保留存在的关键列）
  key_cols <- c("variable", "variable_lab", "group", "importance_raw", "importance_mag", "importance_pct", "pvalue", "signif", "importance")
  imp_vlc_sel <- imp_vlc[, intersect(key_cols, names(imp_vlc)), drop = FALSE]
  imp_clv_sel <- imp_clv[, intersect(key_cols, names(imp_clv)), drop = FALSE]
  write.csv(imp_vlc_sel, file.path(imp_out_dir, "imp_vlc_summary.csv"), row.names = FALSE)
  write.csv(imp_clv_sel, file.path(imp_out_dir, "imp_clv_summary.csv"), row.names = FALSE)
  
  # 二进制保存以便后续在 R 中直接载入
  saveRDS(list(imp_vlc = imp_vlc, imp_clv = imp_clv),
          file = file.path(imp_out_dir, "importance_all.rds"))
  
  message("Importance 已导出到：", normalizePath(imp_out_dir))
}, error = function(e) {
  warning("导出 importance 失败：", conditionMessage(e))
})


## ===============================================================
## 6. Partial Dependence Plot（PDP）—— 单变量依赖图
##    （以下出图相关代码保持原样）
## ===============================================================
# 选各组前若干重要变量（例如前 6 个）做 PDP
n_top <- 6
top_vars_vlc <- imp_vlc$variable[seq_len(min(n_top, nrow(imp_vlc)))]
top_vars_clv <- imp_clv$variable[seq_len(min(n_top, nrow(imp_clv)))]

# 为防止变量名中有反引号的问题，用原始列名再交叉匹配一下
top_vars_vlc <- intersect(top_vars_vlc, colnames(data_vlc))
top_vars_clv <- intersect(top_vars_clv, colnames(data_clv))

# 依赖图函数封装一下：单变量 PDP
plot_pdp_1d <- function(model, train_data, var_name, group_label) {
  p <- partial(
    object   = model,
    pred.var = var_name,
    train    = train_data,
    grid.resolution = 20
  )
  # 对 Moraines 1/2：过滤掉 "Missing" 水平，避免在图中展示
  if (var_name %in% moraine_vars) {
    if (is.factor(train_data[[var_name]])) {
      p <- p[p[[var_name]] != "Missing", , drop = FALSE]
      if (is.factor(p[[var_name]])) p[[var_name]] <- droplevels(p[[var_name]])
    }
  }
  gp <- autoplot(p) +
    labs(title = paste0("PDP of ", label_var(var_name), " - ", group_label),
         y = "NDVI Change Rate",
         x = label_var(var_name))
  if (is.factor(train_data[[var_name]])) {
    gp <- gp + scale_x_discrete(labels = get_cat_code_labeller(var_name))
  }
  # 统一折线宽度为2（尽可能修改现有 line 图层）
  try({
    for (k in seq_along(gp$layers)) {
      gp$layers[[k]]$aes_params$size <- 2
      gp$layers[[k]]$geom_params$size <- 2
    }
  }, silent = TRUE)
  gp
}

# 对组 1：Vegetation lagging climate 的前若干重要变量画单变量 PDP
for (v in top_vars_vlc) {
  print(plot_pdp_1d(rf_vlc, data_vlc, v, "CLVR"))
}

# 对组 2：Climate lagging vegetation 的前若干重要变量画单变量 PDP
for (v in top_vars_clv) {
  print(plot_pdp_1d(rf_clv, data_clv, v, "VLAR"))
}

## ===============================================================
## 7. 两两交互的 PDP（2D PDP / 面图）—— 全部变量对 + 自动导出图片
##    （出图逻辑保持不变）
## ===============================================================

library(pdp)
library(ggplot2)

# 基本输出目录
out_dir_base <- "C:/Users/dell/Desktop/RF_new20260405/PDP_2D"
dir.create(out_dir_base, showWarnings = FALSE)

out_dir_vlc <- file.path(out_dir_base, "CLVR")  # Vegetation lagging climate
out_dir_clv <- file.path(out_dir_base, "VLAR")  # Climate lagging vegetation
dir.create(out_dir_vlc, showWarnings = FALSE)
dir.create(out_dir_clv, showWarnings = FALSE)

# 想做 2D PDP 的变量集合：直接用你定义的 x_vars
pdp_vars <- x_vars

# 把变量名变成“安全”的文件名（去掉空格、特殊字符）
safe_name <- function(x) {
  x2 <- gsub("[^A-Za-z0-9]+", "_", x)
  x2 <- gsub("_+", "_", x2)
  x2 <- gsub("^_|_$", "", x2)
  x2
}

# 双变量 PDP：根据变量类型（numeric / factor）返回 ggplot
plot_pdp_2d <- function(model, train_data, v1, v2, group_label) {
  # 使用全部观测：直接用模型对训练子集的预测
  yhat <- predict(model, data = train_data)$predictions
  df <- tibble::tibble(x1 = train_data[[v1]], x2 = train_data[[v2]], yhat = yhat)
  # 过滤 Moraines 1/2 的 "Missing" 水平，避免在图中展示
  if (v1 %in% moraine_vars && is.factor(train_data[[v1]])) {
    df <- df[df$x1 != "Missing", , drop = FALSE]
    if (is.factor(df$x1)) df$x1 <- droplevels(df$x1)
  }
  if (v2 %in% moraine_vars && is.factor(train_data[[v2]])) {
    df <- df[df$x2 != "Missing", , drop = FALSE]
    if (is.factor(df$x2)) df$x2 <- droplevels(df$x2)
  }
  
  is_num_v1 <- is.numeric(train_data[[v1]])
  is_num_v2 <- is.numeric(train_data[[v2]])
  
  lv1 <- label_var(v1)
  lv2 <- label_var(v2)
  
  if (is_num_v1 && is_num_v2) {
    # 连续 + 连续：按栅格统计均值热力图（所有观测）
    p <- ggplot(df, aes(x = x1, y = x2, z = yhat)) +
      stat_summary_2d(fun = mean, bins = 60) +
      scale_fill_gradientn(colors = pdp2d_fill_colors) +
      labs(fill = "NDVI Change Rate")
    
  } else if (is_num_v1 && !is_num_v2) {
    # 连续 + 因子：对每个因子水平基于全部观测拟合平滑曲线
    p <- ggplot(df, aes(x = x1, y = yhat, color = x2, group = x2)) +
      geom_smooth(method = "loess", se = FALSE, span = 0.75, size = 2) +
      labs(y = "NDVI Change Rate", color = lv2) +
      scale_color_brewer(palette = pdp2d_color_palette_name, direction = pdp2d_color_direction,
                         labels = get_cat_code_labeller(v2))
    
  } else if (!is_num_v1 && is_num_v2) {
    # 因子 + 连续：交换角色，基于全部观测拟合平滑曲线
    p <- ggplot(df, aes(x = x2, y = yhat, color = x1, group = x1)) +
      geom_smooth(method = "loess", se = FALSE, span = 0.75, size = 2) +
      labs(x = lv2, y = "NDVI Change Rate", color = lv1) +
      scale_color_brewer(palette = pdp2d_color_palette_name, direction = pdp2d_color_direction,
                         labels = get_cat_code_labeller(v1))
    
  } else {
    # 因子 + 因子：对全部观测按两因子组合取均值后绘制热力图
    df_sum <- df %>% dplyr::group_by(x1, x2) %>% dplyr::summarise(yhat = mean(yhat, na.rm = TRUE), .groups = "drop")
    p <- ggplot(df_sum, aes(x = x1, y = x2, fill = yhat)) +
      geom_tile() +
      scale_fill_gradientn(colors = pdp2d_fill_colors) +
      labs(fill = "NDVI Change Rate") +
      scale_x_discrete(labels = get_cat_code_labeller(v1)) +
      scale_y_discrete(labels = get_cat_code_labeller(v2))
  }
  
  p + labs(title = paste0(lv1, " & ", lv2, " - ", group_label), x = lv1, y = lv2)
}

# 循环所有两两变量组合（每一对只画一次：v1 != v2 且不重复）
if (length(pdp_vars) >= 2) {
  tot_pairs <- choose(length(pdp_vars), 2)
  pb2d <- new_pb(tot_pairs, fmt = "PDP2D [:bar] :current/:total :percent ETA: :eta")
  for (i in 2:length(pdp_vars)) {
    for (j in 1:(i - 1)) {
      v1 <- pdp_vars[j]
      v2 <- pdp_vars[i]
      
      message(v1, " & ", v2)
      
      ## 组 1：CLVR（Vegetation lagging climate）
      p_clvr <- plot_pdp_2d(
        model      = rf_vlc,
        train_data = data_vlc,
        v1         = v1,
        v2         = v2,
        group_label = "CLVR"
      )
      
      file_clvr <- file.path(
        out_dir_vlc,
        paste0("PDP2D_CLVR_",
               safe_name(v1), "_",
               safe_name(v2), ".png")
      )
      
      # 加 tryCatch，防止个别组合出错中断整个循环
      tryCatch(
        {
          ggsave(
            filename = file_clvr,
            plot     = p_clvr,
            width    = 10,
            height   = 8,
            dpi      = 300
          )
        },
        error = function(e) {
          message("  [CLVR] 保存出错：", e$message)
        }
      )
      
      ## 组 2：VLAR（Climate lagging vegetation）
      p_vlar <- plot_pdp_2d(
        model      = rf_clv,
        train_data = data_clv,
        v1         = v1,
        v2         = v2,
        group_label = "VLAR"
      )
      
      file_vlar <- file.path(
        out_dir_clv,
        paste0("PDP2D_VLAR_",
               safe_name(v1), "_",
               safe_name(v2), ".png")
      )
      
      tryCatch(
        {
          ggsave(
            filename = file_vlar,
            plot     = p_vlar,
            width    = 10,
            height   = 8,
            dpi      = 300
          )
        },
        error = function(e) {
          message("  [VLAR] 保存出错：", e$message)
        }
      )
      pb2d$tick()
    }
  }
}


## ===============================================================
## 8. 单变量 PDP（1D）批量绘制并导出图片
##    （原出图代码保持不变）
## ===============================================================

# 如果前面已经定义了 safe_name，可以跳过这里；重复定义也没关系
safe_name <- function(x) {
  x2 <- gsub("[^A-Za-z0-9]+", "_", x)
  x2 <- gsub("_+", "_", x2)
  x2 <- gsub("^_|_$", "", x2)
  x2
}

# 输出目录
out_dir_base_1d <- "C:/Users/dell/Desktop/RF_new20260405/PDP_1D"
dir.create(out_dir_base_1d, showWarnings = FALSE)

out_dir_combined_1d <- file.path(out_dir_base_1d, "Combined")
dir.create(out_dir_combined_1d, showWarnings = FALSE)

# 想做 1D PDP 的变量集合：这里直接用 x_vars
pdp_vars_1d <- x_vars

## 单变量 PDP 合并：在同一图上叠加 CLVR 与 VLAR
plot_pdp_1d_combined <- function(model1, data1, model2, data2, var_name) {
  # 使用全部观测的预测作为拟合依据（不再走 PDP 网格）
  y1 <- predict(model1, data = data1)$predictions
  y2 <- predict(model2, data = data2)$predictions
  x1 <- data1[[var_name]]
  x2 <- data2[[var_name]]
  df <- dplyr::bind_rows(
    tibble::tibble(x = x1, yhat = y1, Group = "CLVR"),
    tibble::tibble(x = x2, yhat = y2, Group = "VLAR")
  )
  # 对 Moraines 1/2：过滤掉 "Missing" 水平
  if (var_name %in% moraine_vars) {
    df <- df[df$x != "Missing", , drop = FALSE]
    if (is.factor(df$x)) df$x <- droplevels(df$x)
  }
  
  is_num <- is.numeric(x1)
  if (is_num) {
    g <- ggplot(df, aes(x = x, y = yhat, color = Group)) +
      geom_smooth(method = "loess", se = FALSE, span = 0.75, size = 2)
  } else {
    # 分类变量：每个类别位置加小箱线图，再连组内均值线
    g <- ggplot(df, aes(x = x, y = yhat)) +
      geom_boxplot(aes(fill = Group, group = interaction(Group, x)),
                   width = 0.35, position = position_dodge(width = 0.6),
                   outlier.size = 0.5, alpha = 0.25, color = "black", size = 0.3, show.legend = FALSE) +
      stat_summary(aes(color = Group, group = Group), fun = mean, geom = "line", size = 2)
  }
  
  g +
    scale_color_manual(values = c(CLVR = "#1A9640", VLAR = "#A80000")) +
    scale_fill_manual(values = c(CLVR = "#4fd477", VLAR = "#da7070")) +
    labs(title = paste0("1D PDP of ", label_var(var_name), " (CLVR vs VLAR)"),
         x = label_var(var_name),
         y = "NDVI Change Rate",
         color = NULL) +
    {
      if (!is_num) scale_x_discrete(labels = get_cat_code_labeller(var_name)) else NULL
    }
}

# 1D PDP 合并（线+散点）：与上图一致配色，增加散点显示网格点
plot_pdp_1d_combined_points <- function(model1, data1, model2, data2, var_name) {
  # 散点为全部观测点，叠加拟合曲线
  y1 <- predict(model1, data = data1)$predictions
  y2 <- predict(model2, data = data2)$predictions
  x1 <- data1[[var_name]]
  x2 <- data2[[var_name]]
  df <- dplyr::bind_rows(
    tibble::tibble(x = x1, yhat = y1, Group = "CLVR"),
    tibble::tibble(x = x2, yhat = y2, Group = "VLAR")
  )
  # 对 Moraines 1/2：过滤掉 "Missing" 水平
  if (var_name %in% moraine_vars) {
    df <- df[df$x != "Missing", , drop = FALSE]
    if (is.factor(df$x)) df$x <- droplevels(df$x)
  }
  
  is_num <- is.numeric(x1)
  if (is_num) {
    g <- ggplot(df) +
      # 散点在下：先画散点，再画曲线
      geom_point(aes(x = x, y = yhat, fill = Group),
                 shape = 21, color = NA, size = 11.0, alpha = 0.2) +
      # 轻微加深的小号实心点（同样在下，不进图例）
      geom_point(aes(x = x, y = yhat, color = Group),
                 shape = 16, size = 2.2, alpha = 0.15, show.legend = FALSE) +
      # 线在上：最后画拟合曲线
      geom_smooth(aes(x = x, y = yhat, color = Group),
                  method = "loess", se = FALSE, span = 0.75, size = 2)
  } else {
    # 为抖动定义共享位置，保证边框与填充对齐
    pos <- position_jitter(width = 0.2, height = 0)
    g <- ggplot(df) +
      # 散点在下：先画散点
      geom_point(aes(x = x, y = yhat, fill = Group),
                 shape = 21, color = NA, size = 11.0, alpha = 0.2,
                 position = pos) +
      # 轻微加深的小号实心点（同样在下，不进图例）
      geom_point(aes(x = x, y = yhat, color = Group),
                 shape = 16, size = 2.2, alpha = 0.15, position = pos, show.legend = FALSE) +
      # 线在上：最后画均值连线
      stat_summary(aes(x = x, y = yhat, color = Group, group = Group),
                   fun = mean, geom = "line", size = 2)
  }
  
  g +
    scale_color_manual(values = c(CLVR = "#1A9640", VLAR = "#A80000"), guide = "none") +
    # 使用与线相同的基色作为填充，通过 alpha=0.2 自然变浅，保证点可见
    scale_fill_manual(values = c(CLVR = "#1A9640", VLAR = "#A80000")) +
    labs(title = paste0("1D PDP of ", label_var(var_name), " (CLVR vs VLAR, with points)"),
         x = label_var(var_name),
         y = "NDVI Change Rate",
         fill = NULL) +
    {
      if (!is_num) scale_x_discrete(labels = get_cat_code_labeller(var_name)) else NULL
    }
}

# 循环所有变量，合并 CLVR / VLAR 到同一图并保存（带进度条）
pb1d <- new_pb(length(pdp_vars_1d), fmt = "PDP1D [:bar] :current/:total :percent ETA: :eta")
for (v in pdp_vars_1d) {
  message(v)
  
  p_combined <- plot_pdp_1d_combined(
    model1 = rf_vlc, data1 = data_vlc,
    model2 = rf_clv, data2 = data_clv,
    var_name = v
  )
  
  file_combined_1d <- file.path(
    out_dir_combined_1d,
    paste0("PDP1D_CLVR_vs_VLAR_", safe_name(v), ".png")
  )
  
  ggsave(
    filename = file_combined_1d,
    plot     = p_combined,
    width    = 10,
    height   = 6,
    dpi      = 300
  )
  
  # 另存一版：带散点
  p_combined_pts <- plot_pdp_1d_combined_points(
    model1 = rf_vlc, data1 = data_vlc,
    model2 = rf_clv, data2 = data_clv,
    var_name = v
  )
  
  file_combined_1d_pts <- file.path(
    out_dir_combined_1d,
    paste0("PDP1D_CLVR_vs_VLAR_", safe_name(v), "_withPoints.png")
  )
  
  ggsave(
    filename = file_combined_1d_pts,
    plot     = p_combined_pts,
    width    = 10,
    height   = 6,
    dpi      = 300
  )
  pb1d$tick()
}


## ===============================================================
## 9. 预测 vs 观测 & SHAP 分析（CLVR / VLAR）
##    （出图部分保持原样）
## ===============================================================

library(fastshap)
library(shapviz)
library(ggplot2)
library(dplyr)

out_base <- "C:/Users/dell/Desktop/RF_new20260405"
shap_dir <- file.path(out_base, "SHAP")
scatter_dir <- file.path(out_base, "Scatter")
dir.create(shap_dir, showWarnings = FALSE)
dir.create(scatter_dir, showWarnings = FALSE)

# ----------------------------
# 9.1 预测 vs 观测散点图（类似你示例里的 Fig.3(a)(c)）
# ----------------------------
plot_pred_vs_obs <- function(model, data_df, y_name, group_label, out_file) {
  y_obs <- data_df[[y_name]]
  y_pred <- predict(model, data = data_df)$predictions
  
  df <- tibble::tibble(
    Observed  = y_obs,
    Predicted = y_pred
  )
  
  # 线性拟合，算 R2、Slope、p 值
  fit <- lm(Observed ~ Predicted, data = df)
  s   <- summary(fit)
  r2  <- s$r.squared
  slope <- coef(fit)[2]
  pval  <- coef(s)[2, "Pr(>|t|)"]
  
  p_lab <- if (pval < 0.0001) "p < 0.0001" else paste0("p = ", signif(pval, 2))
  
  txt <- paste0(
    "R² = ", sprintf("%.2f", r2), "\n",
    "Slope = ", sprintf("%.2f", slope), "\n",
    p_lab
  )
  
  gp <- ggplot(df, aes(x = Predicted, y = Observed)) +
    geom_point(alpha = 0.3, size = 1.2) +
    geom_abline(intercept = 0, slope = 1, color = "red", size = 1) +
    labs(
      x = "Predicted NDVI change rate",
      y = "Observed NDVI change rate",
      title = paste0("Random Forest - ", group_label)
    ) +
    annotate("text",
             x = min(df$Predicted, na.rm = TRUE),
             y = max(df$Observed, na.rm = TRUE),
             label = txt,
             hjust = 0, vjust = 1, size = 4)
  
  ggsave(
    filename = out_file,
    plot     = gp,
    width    = 10,
    height   = 8,
    dpi      = 300
  )
  
  gp
}

p_scatter_clvr <- plot_pred_vs_obs(
  model     = rf_vlc,
  data_df   = data_vlc,
  y_name    = y_var,
  group_label = "CLVR",
  out_file  = file.path(scatter_dir, "Scatter_RF_CLVR.png")
)

p_scatter_vlar <- plot_pred_vs_obs(
  model     = rf_clv,
  data_df   = data_clv,
  y_name    = y_var,
  group_label = "VLAR",
  out_file  = file.path(scatter_dir, "Scatter_RF_VLAR.png")
)


# ----------------------------
# 9.2 SHAP 计算（fastshap）
# ----------------------------
compute_shap <- function(model, data_df, x_vars, nsim = 100) {
  X <- data_df[, x_vars, drop = FALSE]
  
  shap_values <- fastshap::explain(
    object = model,
    X      = X,
    nsim   = nsim,
    pred_wrapper = function(object, newdata) {
      # ranger 的 predict 返回 list，需要取 $predictions
      predict(object, data = newdata)$predictions
    }
  )
  
  list(
    shap = as.matrix(shap_values),   # shapviz 需要基础矩阵
    X    = as.data.frame(X)          # 避免 tibble 阻断 S3 plot 方法
  )
}

shap_clvr <- compute_shap(rf_vlc, data_vlc, x_vars, nsim = 100)
shap_vlar <- compute_shap(rf_clv, data_clv, x_vars, nsim = 100)


# ----------------------------
# 9.3 SHAP 重要性（Mean |SHAP|）→ 百分比 + 分组着色
# ----------------------------
shap_importance_df <- function(shap_obj) {
  shap_mat <- shap_obj$shap
  X        <- shap_obj$X
  
  imp <- colMeans(abs(shap_mat))
  
  df <- data.frame(
    variable       = names(imp),
    importance     = imp,
    importance_pct = 100 * imp / sum(imp),
    group          = var_group_map[names(imp)]
  )
  
  df$group[is.na(df$group)] <- "Spatial"
  
  # ⭐ 关键：这里增加 variable_lab 来匹配你画图代码
  df$variable_lab <- label_var(df$variable)
  
  df <- df[order(df$importance_pct, decreasing = TRUE), ]
  
  df
}

shap_imp_clvr <- shap_importance_df(shap_clvr)
shap_imp_vlar <- shap_importance_df(shap_vlar)

# 保存 SHAP 重要性表
write.csv(shap_imp_clvr, file.path(shap_dir, "SHAP_Importance_CLVR.csv"), row.names = FALSE)
write.csv(shap_imp_vlar, file.path(shap_dir, "SHAP_Importance_VLAR.csv"), row.names = FALSE)


# ----------------------------
# 9.4 SHAP 重要性条形图（百分比 + 分组）
# ----------------------------
p_shap_bar_clvr <- ggplot(
  shap_imp_clvr,
  aes(
    x    = reorder(variable_lab, importance_pct),
    y    = importance_pct,
    fill = group
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = group_colors, name = "Group") +
  labs(
    x = NULL,
    y = "SHAP importance (%)",
    title = "SHAP Importance (%) - CLVR"
  ) +
  theme(legend.position = "right")

ggsave(
  filename = file.path(shap_dir, "SHAP_Importance_CLVR_Percent_Grouped.png"),
  plot     = p_shap_bar_clvr,
  width    = 7,
  height   = 5,
  dpi      = 300
)

p_shap_bar_vlar <- ggplot(
  shap_imp_vlar,
  aes(
    x    = reorder(variable_lab, importance_pct),
    y    = importance_pct,
    fill = group
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = group_colors, name = "Group") +
  labs(
    x = NULL,
    y = "SHAP importance (%)",
    title = "SHAP Importance (%) - VLAR"
  ) +
  theme(legend.position = "right")

ggsave(
  filename = file.path(shap_dir, "SHAP_Importance_VLAR_Percent_Grouped.png"),
  plot     = p_shap_bar_vlar,
  width    = 7,
  height   = 5,
  dpi      = 300
)


# ----------------------------
# 9.5 SHAP beeswarm & dependence（用 shapviz，可选）
# ----------------------------

sv_clvr <- shapviz::shapviz(shap_clvr$shap, X = shap_clvr$X)
sv_vlar <- shapviz::shapviz(shap_vlar$shap, X = shap_vlar$X)

# 自定义 SHAP beeswarm：兼容旧版 shapviz，按 mean(|SHAP|) 排序变量
build_beeswarm_data <- function(shap_obj, top_n = 15) {
  shap_mat <- shap_obj$shap
  X <- shap_obj$X
  imp <- colMeans(abs(shap_mat))
  ordered_vars <- names(sort(imp, decreasing = TRUE))
  if (length(ordered_vars) == 0) {
    stop("没有可用于绘图的 SHAP 变量")
  }
  vars <- ordered_vars[seq_len(min(top_n, length(ordered_vars)))]
  plot_list <- lapply(vars, function(v) {
    feat <- X[[v]]
    dfv <- data.frame(
      variable     = v,
      variable_lab = label_var(v),
      shap         = shap_mat[, v],
      feature      = feat,
      is_numeric   = is.numeric(feat),
      stringsAsFactors = FALSE
    )
    # 对 Moraines 1/2：去掉 feature == "Missing" 的行
    if (v %in% moraine_vars && !is.numeric(feat)) {
      dfv <- dfv[dfv$feature != "Missing", , drop = FALSE]
      if (is.factor(dfv$feature)) dfv$feature <- droplevels(dfv$feature)
    }
    dfv
  })
  plot_df <- do.call(rbind, plot_list)
  plot_df$variable_lab <- factor(
    plot_df$variable_lab,
    levels = rev(vapply(vars, label_var, character(1)))
  )
  # 连续特征：按“每个变量自身范围”做 0-1 归一化，便于统一色标但不失真
  if (nrow(plot_df) > 0 && any(plot_df$is_numeric, na.rm = TRUE)) {
    plot_df$feature_num <- suppressWarnings(as.numeric(plot_df$feature))
    plot_df$feature_num_scaled <- NA_real_
    uniq_vars <- unique(plot_df$variable[plot_df$is_numeric])
    for (v in uniq_vars) {
      idx <- plot_df$variable == v & plot_df$is_numeric
      fv <- plot_df$feature_num[idx]
      rmin <- suppressWarnings(min(fv, na.rm = TRUE))
      rmax <- suppressWarnings(max(fv, na.rm = TRUE))
      if (is.finite(rmin) && is.finite(rmax) && (rmax - rmin) > 0) {
        plot_df$feature_num_scaled[idx] <- (fv - rmin) / (rmax - rmin)
      } else {
        plot_df$feature_num_scaled[idx] <- 0.5
      }
    }
  }
  plot_df
}

plot_shap_beeswarm_custom <- function(shap_obj, group_label, top_n = 15) {
  plot_df <- build_beeswarm_data(shap_obj, top_n)
  pos <- position_jitter(width = 0, height = 0.25)
  g <- ggplot()
  df_num <- plot_df[plot_df$is_numeric, , drop = FALSE]
  if (nrow(df_num) > 0) {
    # 若未带入缩放列，则临时按变量内 0-1 归一化
    if (!"feature_num_scaled" %in% names(df_num) || all(is.na(df_num$feature_num_scaled))) {
      df_num$feature_num <- suppressWarnings(as.numeric(df_num$feature))
      df_num$feature_num_scaled <- NA_real_
      for (v in unique(df_num$variable)) {
        idx <- df_num$variable == v
        fv <- df_num$feature_num[idx]
        rmin <- suppressWarnings(min(fv, na.rm = TRUE))
        rmax <- suppressWarnings(max(fv, na.rm = TRUE))
        if (is.finite(rmin) && is.finite(rmax) && (rmax - rmin) > 0) {
          df_num$feature_num_scaled[idx] <- (fv - rmin) / (rmax - rmin)
        } else {
          df_num$feature_num_scaled[idx] <- 0.5
        }
      }
    }
    g <- g +
      geom_point(
        data = df_num,
        aes(x = shap, y = variable_lab, color = feature_num_scaled),
        alpha = 0.6, size = 1.4, position = pos
      )
  }
  df_cat <- plot_df[!plot_df$is_numeric, , drop = FALSE]
  if (nrow(df_cat) > 0) {
    df_cat$feature_cat <- factor(df_cat$feature)
    g <- g +
      geom_point(
        data = df_cat,
        aes(x = shap, y = variable_lab, fill = feature_cat),
        shape = 21, color = "black", alpha = 0.5, size = 1.8,
        position = pos
      )
  }
  g <- g +
    labs(
      title = paste0("SHAP Beeswarm - ", group_label),
      x = "SHAP value",
      y = NULL,
      color = "Feature (scaled per var)",
      fill = "Category"
    ) +
    theme(legend.position = "right",
          plot.title = element_text(hjust = 0.5))
  if (nrow(df_num) > 0) {
    g <- g + scale_color_gradientn(colors = rev(brewer.pal(11, "RdYlBu")))
  } else {
    g <- g + guides(color = "none")
  }
  if (nrow(df_cat) == 0) {
    g <- g + guides(fill = "none")
  }
  g
}

p_bee_clvr <- plot_shap_beeswarm_custom(shap_clvr, "CLVR")

ggsave(
  filename = file.path(shap_dir, "SHAP_Beeswarm_CLVR.png"),
  plot     = p_bee_clvr,
  width    = 40,
  height   = 10,
  dpi      = 300
)

p_bee_vlar <- plot_shap_beeswarm_custom(shap_vlar, "VLAR")

ggsave(
  filename = file.path(shap_dir, "SHAP_Beeswarm_VLAR.png"),
  plot     = p_bee_vlar,
  width    = 40,
  height   = 10,
  dpi      = 300
)

# Dependence：各组 Top 6 变量
top6_clvr <- shap_imp_clvr$variable[seq_len(min(6, nrow(shap_imp_clvr)))]
top6_vlar <- shap_imp_vlar$variable[seq_len(min(6, nrow(shap_imp_vlar)))]

# 自定义 SHAP dependence（避免旧版 shapviz 画图报错）
plot_shap_dependence_custom <- function(shap_obj, var_name, group_label) {
  shap_vals    <- shap_obj$shap[, var_name]
  feature_vals <- shap_obj$X[[var_name]]
  if (is.null(feature_vals)) {
    stop("变量 ", var_name, " 在特征矩阵中不存在")
  }
  df <- data.frame(
    feature = feature_vals,
    shap    = shap_vals
  )
  
  # 对 Moraines 1/2：过滤 "Missing" 类别
  if (var_name %in% moraine_vars && !is.numeric(df$feature)) {
    df <- df[df$feature != "Missing", , drop = FALSE]
    if (is.factor(df$feature)) df$feature <- droplevels(df$feature)
  }
  
  is_num <- is.numeric(feature_vals)
  
  if (is_num) {
    # 数值变量：保持原来的画法
    g <- ggplot(df, aes(x = feature, y = shap)) +
      geom_point(alpha = 0.5, size = 1.4, color = "#1f77b4") +
      geom_smooth(method = "loess", se = FALSE, color = "black", size = 0.8)
  } else {
    # 分类变量：先把“英文描述”转成数字编码，再画箱线图
    df$feature_code <- factor_to_code(var_name, df$feature)
    
    g <- ggplot(df, aes(x = feature_code, y = shap, fill = feature_code)) +
      geom_boxplot(alpha = 0.6, outlier.size = 0.8)
    # 不再用 scale_x_discrete(labels = ...)：
    # x 轴刻度 & 图例里都会直接显示 0,1,2,... 这些编码
  }
  
  g +
    labs(
      title = paste0("SHAP Dependence - ", label_var(var_name), " (", group_label, ")"),
      x = label_var(var_name),
      y = "SHAP value",
      color = NULL,
      fill  = if (!is_num) label_var(var_name) else NULL
    ) +
    theme(plot.title = element_text(hjust = 0.5))
}


pb_shap_clvr <- new_pb(length(top6_clvr), fmt = "SHAP CLVR [:bar] :current/:total :percent ETA: :eta")
for (v in top6_clvr) {
  p_dep <- plot_shap_dependence_custom(shap_clvr, v, "CLVR")
  ggsave(
    filename = file.path(
      shap_dir,
      paste0("SHAP_Dep_CLVR_", gsub("[^A-Za-z0-9]+", "_", v), ".png")
    ),
    plot = p_dep,
    width = 10,
    height = 8,
    dpi = 300
  )
  pb_shap_clvr$tick()
}

pb_shap_vlar <- new_pb(length(top6_vlar), fmt = "SHAP VLAR [:bar] :current/:total :percent ETA: :eta")
for (v in top6_vlar) {
  p_dep <- plot_shap_dependence_custom(shap_vlar, v, "VLAR")
  ggsave(
    filename = file.path(
      shap_dir,
      paste0("SHAP_Dep_VLAR_", gsub("[^A-Za-z0-9]+", "_", v), ".png")
    ),
    plot = p_dep,
    width = 10,
    height = 8,
    dpi = 300
  )
  pb_shap_vlar$tick()
}

# 合并版 dependence：同一变量对比 CLVR / VLAR
# 合并版 dependence：同一变量对比 CLVR / VLAR
plot_shap_dependence_combined <- function(shap_obj1, shap_obj2, var_name, with_points = TRUE) {
  shap_vals1 <- shap_obj1$shap[, var_name]
  shap_vals2 <- shap_obj2$shap[, var_name]
  feat1 <- shap_obj1$X[[var_name]]
  feat2 <- shap_obj2$X[[var_name]]
  if (is.null(feat1) || is.null(feat2)) {
    stop("变量 ", var_name, " 在特征矩阵中不存在")
  }
  df <- dplyr::bind_rows(
    data.frame(feature = feat1, shap = shap_vals1, Group = "CLVR"),
    data.frame(feature = feat2, shap = shap_vals2, Group = "VLAR")
  )
  # 对 Moraines 1/2：过滤 "Missing" 类别
  if (var_name %in% moraine_vars && !is.numeric(df$feature)) {
    df <- df[df$feature != "Missing", , drop = FALSE]
    if (is.factor(df$feature)) df$feature <- droplevels(df$feature)
  }
  is_num <- is.numeric(df$feature)
  
  if (is_num) {
    g <- ggplot(df, aes(x = feature, y = shap, color = Group))
    
    # 是否画散点由 with_points 控制
    if (isTRUE(with_points)) {
      g <- g + geom_point(alpha = 0.2, size = 1.4)
    }
    
    g <- g +
      geom_smooth(se = FALSE, method = "loess", size = 1) +
      scale_color_manual(values = c(CLVR = "#1A9640", VLAR = "#A80000"))
    
  } else {
    # 因子型本来就没有散点，这里保持原来的箱线图即可
    g <- ggplot(df, aes(x = feature, y = shap, fill = Group)) +
      geom_boxplot(alpha = 0.6, outlier.size = 0.8,
                   position = position_dodge(width = 0.6)) +
      scale_x_discrete(labels = get_cat_code_labeller(var_name)) +
      scale_fill_manual(values = c(CLVR = "#aef5c4ff", VLAR = "#f7adadff"))
  }
  
  g
}


combined_dep_dir <- file.path(shap_dir, "Dependence_Combined")
dir.create(combined_dep_dir, showWarnings = FALSE)


# Dependence：各组 Top 15变量
top15_clvr <- shap_imp_clvr$variable[seq_len(min(15, nrow(shap_imp_clvr)))]
top15_vlar <- shap_imp_vlar$variable[seq_len(min(15, nrow(shap_imp_vlar)))]

vars_combined <- union(top15_clvr, top15_vlar)



pb_shap_comb <- new_pb(length(vars_combined), fmt = "SHAP Combined [:bar] :current/:total :percent ETA: :eta")

for (v in vars_combined) {
  # 有散点版本（保持原有文件名）
  p_dep_comb <- plot_shap_dependence_combined(shap_clvr, shap_vlar, v, with_points = TRUE) +
    labs(
      title = paste0("SHAP Dependence (CLVR vs VLAR) - ", label_var(v)),
      x = label_var(v),
      y = "SHAP value",
      color = "Group",
      fill  = "Group"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", gsub("[^A-Za-z0-9]+", "_", v), ".png")
    ),
    plot  = p_dep_comb,
    width = 10,
    height = 8,
    dpi   = 300
  )
  
  # 新增：无散点版本（数值变量时只有曲线；因子变量与上图一致）
  p_dep_comb_nopt <- plot_shap_dependence_combined(shap_clvr, shap_vlar, v, with_points = FALSE) +
    labs(
      title = paste0("SHAP Dependence (CLVR vs VLAR, no points) - ", label_var(v)),
      x = label_var(v),
      y = "SHAP value",
      color = "Group",
      fill  = "Group"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", gsub("[^A-Za-z0-9]+", "_", v), "_noPoints.png")
    ),
    plot  = p_dep_comb_nopt,
    width = 10,
    height = 8,
    dpi   = 300
  )
  
  pb_shap_comb$tick()
}


## ===============================================================
## combine 带置信区间
## ===============================================================
# 合并版 dependence：同一变量对比 CLVR / VLAR
plot_shap_dependence_combined_1 <- function(shap_obj1, shap_obj2, var_name,
                                          with_points = TRUE,
                                          with_ci     = FALSE) {
  shap_vals1 <- shap_obj1$shap[, var_name]
  shap_vals2 <- shap_obj2$shap[, var_name]
  feat1 <- shap_obj1$X[[var_name]]
  feat2 <- shap_obj2$X[[var_name]]
  if (is.null(feat1) || is.null(feat2)) {
    stop("变量 ", var_name, " 在特征矩阵中不存在")
  }
  df <- dplyr::bind_rows(
    data.frame(feature = feat1, shap = shap_vals1, Group = "CLVR"),
    data.frame(feature = feat2, shap = shap_vals2, Group = "VLAR")
  )
  # 对 Moraines 1/2：过滤 "Missing" 类别
  if (var_name %in% moraine_vars && !is.numeric(df$feature)) {
    df <- df[df$feature != "Missing", , drop = FALSE]
    if (is.factor(df$feature)) df$feature <- droplevels(df$feature)
  }
  
  is_num <- is.numeric(df$feature)
  
  if (is_num) {
    g <- ggplot(df, aes(x = feature, y = shap, color = Group))
    
    # 是否画散点
    if (isTRUE(with_points)) {
      g <- g + geom_point(alpha = 0.2, size = 1.4)
    }
    
    # 拟合曲线 + 可选置信区间
    g <- g +
      geom_smooth(
        se     = with_ci,
        method = "loess",
        size   = 1
      ) +
      scale_color_manual(values = c(CLVR = "#FDAE61", VLAR = "#1A9640"))
    
  } else {
    # 因子型：保留原来的箱线图（这里一般不画置信区间）
    g <- ggplot(df, aes(x = feature, y = shap, fill = Group)) +
      geom_boxplot(
        alpha = 0.6,
        outlier.size = 0.8,
        position = position_dodge(width = 0.6)
      ) +
      scale_x_discrete(labels = get_cat_code_labeller(var_name)) +
      scale_fill_manual(values = c(CLVR = "#F8CBAD", VLAR = "#C5E0B4"))
  }
  
  g
}

pb_shap_comb <- new_pb(length(vars_combined), fmt = "SHAP Combined [:bar] :current/:total :percent ETA: :eta")

for (v in vars_combined) {
  # 有散点版本（保持原有文件名）
  p_dep_comb <- plot_shap_dependence_combined_1(shap_clvr, shap_vlar, v,
                                              with_points = TRUE,
                                              with_ci     = FALSE) +
    labs(
      #title = paste0("SHAP Dependence (CLVR vs VLAR) - ", label_var(v)),
      x = label_var(v),
      y = "SHAP value",
      color = "Group",
      fill  = "Group"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", gsub("[^A-Za-z0-9]+", "_", v), ".png")
    ),
    plot  = p_dep_comb,
    width = 12,
    height = 8,
    dpi   = 300
  )
  
  # 无散点、无 CI（原来的 noPoints 版本）
  p_dep_comb_nopt <- plot_shap_dependence_combined_1(shap_clvr, shap_vlar, v,
                                                   with_points = FALSE,
                                                   with_ci     = FALSE) +
    labs(
      #title = paste0("SHAP Dependence (CLVR vs VLAR, no points) - ", label_var(v)),
      x = label_var(v),
      y = "SHAP value",
      color = "Group",
      fill  = "Group"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", gsub("[^A-Za-z0-9]+", "_", v), "_noPoints.png")
    ),
    plot  = p_dep_comb_nopt,
    width = 12,
    height = 8,
    dpi   = 300
  )
  
  # ⭐ 新增：无散点 + 置信区间版本（数值变量时有 CI，因子变量和 noPoints 一样）
  p_dep_comb_ci <- plot_shap_dependence_combined_1(shap_clvr, shap_vlar, v,
                                                 with_points = FALSE,
                                                 with_ci     = TRUE) +
    labs(
      #title = paste0("SHAP Dependence (CLVR vs VLAR, no points + CI) - ", label_var(v)),
      x = label_var(v),
      y = "SHAP value",
      color = "Group",
      fill  = "Group"
    ) +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", gsub("[^A-Za-z0-9]+", "_", v), "_noPoints_CI.png")
    ),
    plot  = p_dep_comb_ci,
    width = 12,
    height = 8,
    dpi   = 300
  )
  
  pb_shap_comb$tick()
}


#===================
#只有置信区间
#===================

## ===============================================================
## 合并版 SHAP Dependence（CLVR vs VLAR）
## 只导出：无散点 + loess 拟合曲线 + 置信区间
## ===============================================================

# 合并版 dependence：同一变量对比 CLVR / VLAR
# 数值变量：无散点，只画 loess 曲线 + 置信区间
# 因子变量：箱线图（不画 CI）
plot_shap_dependence_combined_CI <- function(shap_obj1, shap_obj2, var_name,
                                          with_ci = TRUE) {
  shap_vals1 <- shap_obj1$shap[, var_name]
  shap_vals2 <- shap_obj2$shap[, var_name]
  feat1 <- shap_obj1$X[[var_name]]
  feat2 <- shap_obj2$X[[var_name]]
  if (is.null(feat1) || is.null(feat2)) {
    stop("变量 ", var_name, " 在特征矩阵中不存在")
  }
  
  df <- dplyr::bind_rows(
    data.frame(feature = feat1, shap = shap_vals1, Group = "CLVR"),
    data.frame(feature = feat2, shap = shap_vals2, Group = "VLAR")
  )
  
  # 对 Moraines 1/2：过滤 "Missing" 类别
  if (var_name %in% moraine_vars && !is.numeric(df$feature)) {
    df <- df[df$feature != "Missing", , drop = FALSE]
    if (is.factor(df$feature)) df$feature <- droplevels(df$feature)
  }
  
  is_num <- is.numeric(df$feature)
  
  if (is_num) {
    # 数值变量：无散点，只画曲线 + CI
    g <- ggplot(df, aes(x = feature, y = shap, color = Group)) +
      geom_smooth(
        se     = with_ci,
        method = "loess",
        #linewidth = 1.5
        linewidth = 4.0
      ) +
      scale_color_manual(values = c(CLVR = "#ce8540", VLAR = "#2e8a57"))
    
  } else {
    # 因子变量：箱线图（可以理解为“无散点 + 无 CI”，逻辑单独处理）
    g <- ggplot(df, aes(x = feature, y = shap, fill = Group)) +
      geom_boxplot(
        #alpha = 0.6,
        alpha = 1.0,
        outlier.size = 0.8,
        position = position_dodge(width = 1.0)
      ) +
      scale_x_discrete(labels = get_cat_code_labeller(var_name)) +
      scale_fill_manual(values = c(CLVR = "#ce8540", VLAR = "#2e8a57"))
  }
  
  g
}



combined_dep_dir <- file.path(shap_dir, "dependence_combineds1")
dir.create(combined_dep_dir, showWarnings = FALSE)


# 选各组 Top 15 变量（按 SHAP 重要性排序）
top15_clvr <- shap_imp_clvr$variable[seq_len(min(15, nrow(shap_imp_clvr)))]
top15_vlar <- shap_imp_vlar$variable[seq_len(min(15, nrow(shap_imp_vlar)))]

vars_combined <- union(top15_clvr, top15_vlar)

# 若还没定义 safe_name，可顺手加一个
safe_name <- function(x) {
  x2 <- gsub("[^A-Za-z0-9]+", "_", x)
  x2 <- gsub("_+", "_", x2)
  x2 <- gsub("^_|_$", "", x2)
  x2
}

pb_shap_comb <- new_pb(length(vars_combined),
                       fmt = "SHAP Combined CI [:bar] :current/:total :percent ETA: :eta")

for (v in vars_combined) {
  p_dep_comb_ci <- plot_shap_dependence_combined_CI(
    shap_obj1 = shap_clvr,
    shap_obj2 = shap_vlar,
    var_name  = v,
    with_ci   = TRUE
  ) +
    labs(
      #title = paste0("SHAP Dependence (CLVR vs VLAR, no points + CI) - ", label_var(v)),
      x     = label_var(v),
      y     = "Shapley values",
      color = "Group",
      fill  = "Group"
    ) +
    theme(
      plot.title   = element_text(hjust = 0.5, size = 36, colour = "black"),
      axis.title.x = element_text(size = 36, colour = "black"),
      axis.title.y = element_text(size = 36, colour = "black"),
      axis.text.x  = element_text(size = 36, colour = "black"),
      axis.text.y  = element_text(size = 36, colour = "black"),
      legend.title = element_text(size = 36, colour = "black"),
      legend.text  = element_text(size = 36, colour = "black")
    )
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", safe_name(v), "_noPoints_CI.png")
    ),
    plot  = p_dep_comb_ci,
    width = 12,
    height = 8,
    dpi   = 300
  )
  
  pb_shap_comb$tick()
}


#############20251208增加，与上面那一段功能一致
#===================
#===================
# 只有置信区间（无散点）—— 合并版 SHAP Dependence（CLVR vs VLAR）
#===================

## ===============================================================
## 合并版 SHAP Dependence（CLVR vs VLAR）
## 只导出：无散点 + loess 拟合曲线 + 置信区间
## ===============================================================

# 数值变量：无散点，只画 loess 曲线 + 置信区间
# 因子变量：箱线图（不画 CI）
plot_shap_dependence_combined_CI <- function(shap_obj1, shap_obj2, var_name,
                                             with_ci = TRUE) {
  shap_vals1 <- shap_obj1$shap[, var_name]
  shap_vals2 <- shap_obj2$shap[, var_name]
  feat1 <- shap_obj1$X[[var_name]]
  feat2 <- shap_obj2$X[[var_name]]
  if (is.null(feat1) || is.null(feat2)) {
    stop("变量 ", var_name, " 在特征矩阵中不存在")
  }
  
  df <- dplyr::bind_rows(
    data.frame(feature = feat1, shap = shap_vals1, Group = "CLVR"),
    data.frame(feature = feat2, shap = shap_vals2, Group = "VLAR")
  )
  
  # 对 Moraines 1/2：过滤 "Missing" 类别
  if (var_name %in% moraine_vars && !is.numeric(df$feature)) {
    df <- df[df$feature != "Missing", , drop = FALSE]
    if (is.factor(df$feature)) df$feature <- droplevels(df$feature)
  }
  
  is_num <- is.numeric(df$feature)
  
  if (is_num) {
    # 数值变量：无散点，只画 loess 曲线 + CI
    g <- ggplot(df, aes(x = feature, y = shap, color = Group)) +
      geom_smooth(
        se        = with_ci,
        method    = "loess",
        linewidth = 4.0
      ) +
      scale_color_manual(values = c(CLVR = "#ce8540", VLAR = "#2e8a57"))
    
  } else {
    # 因子变量：箱线图（边框保持默认，不单独加粗）
    g <- ggplot(df, aes(x = feature, y = shap, fill = Group)) +
      geom_boxplot(
        alpha        = 1.0,
        outlier.size = 0.8,
        position     = position_dodge(width = 1.0)
      ) +
      scale_x_discrete(labels = get_cat_code_labeller(var_name)) +
      scale_fill_manual(values = c(CLVR = "#ce8540", VLAR = "#2e8a57"))
  }
  
  g
}

# 输出目录
combined_dep_dir <- file.path(shap_dir, "dependence_combineds3")
dir.create(combined_dep_dir, showWarnings = FALSE, recursive = TRUE)

# 选各组 Top 15 变量（按 SHAP 重要性排序）
top15_clvr <- shap_imp_clvr$variable[seq_len(min(15, nrow(shap_imp_clvr)))]
top15_vlar <- shap_imp_vlar$variable[seq_len(min(15, nrow(shap_imp_vlar)))]

vars_combined <- union(top15_clvr, top15_vlar)

# 安全文件名函数
safe_name <- function(x) {
  x2 <- gsub("[^A-Za-z0-9]+", "_", x)
  x2 <- gsub("_+", "_", x2)
  x2 <- gsub("^_|_$", "", x2)
  x2
}

pb_shap_comb <- new_pb(
  length(vars_combined),
  fmt = "SHAP Combined CI [:bar] :current/:total :percent ETA: :eta"
)

for (v in vars_combined) {
  p_dep_comb_ci <- plot_shap_dependence_combined_CI(
    shap_obj1 = shap_clvr,
    shap_obj2 = shap_vlar,
    var_name  = v,
    with_ci   = TRUE
  ) +
    # y 轴刻度：把 2e-4 显示为 2，单位放到标题上
    scale_y_continuous(labels = function(x) x * 1e4) +
    labs(
      x     = label_var(v),
      y     = expression("Shapley values (×10"^{-4}*")"),
      color = "Group",
      fill  = "Group"
    ) +
    theme(
      plot.title   = element_text(hjust = 0.5, size = 38, colour = "black"),
      axis.title.x = element_text(size = 38, colour = "black"),
      axis.title.y = element_text(size = 38, colour = "black"),
      axis.text.x  = element_text(size = 38, colour = "black"),
      axis.text.y  = element_text(size = 38, colour = "black"),
      legend.title = element_text(size = 38, colour = "black"),
      legend.text  = element_text(size = 38, colour = "black"),
      panel.border = element_rect(colour = "black", fill = NA, linewidth = 2),
      panel.background = element_blank()
    )
  
  ggsave(
    filename = file.path(
      combined_dep_dir,
      paste0("SHAP_Dep_Combined_", safe_name(v), "_noPoints_CI.png")
    ),
    plot  = p_dep_comb_ci,
    width = 12,
    height = 8,
    dpi   = 300
  )
  
  pb_shap_comb$tick()
}
















## ===============================================================
## 10. 关闭并行集群
## ===============================================================
parallel::stopCluster(cl)
message("[Parallel] 集群已关闭")




## ===============================================================
## 11. 打印 & 导出 CLVR / VLAR 的 p-value 具体数值（科学计数法）
## ===============================================================

# 创建输出目录（和 importance 目录一致）
p_out_dir <- "C:/Users/dell/Desktop/RF_new20260405/Importance"
dir.create(p_out_dir, showWarnings = FALSE)

# ----------- CLVR -----------
pvals_clvr <- imp_vlc %>%
  select(variable, variable_lab, group, importance_mag, pvalue) %>%
  arrange(pvalue) %>%
  mutate(
    pvalue_display = format(pvalue, scientific = TRUE, digits = 4)
  )

cat("\n==================== CLVR p-values ====================\n")
print(pvals_clvr, row.names = FALSE)

write.csv(pvals_clvr,
          file = file.path(p_out_dir, "Pvalues_CLVR.csv"),
          row.names = FALSE)

# ----------- VLAR -----------
pvals_vlar <- imp_clv %>%
  select(variable, variable_lab, group, importance_mag, pvalue) %>%
  arrange(pvalue) %>%
  mutate(
    pvalue_display = format(pvalue, scientific = TRUE, digits = 4)
  )

cat("\n==================== VLAR p-values ====================\n")
print(pvals_vlar, row.names = FALSE)

write.csv(pvals_vlar,
          file = file.path(p_out_dir, "Pvalues_VLAR.csv"),
          row.names = FALSE)

message("所有 p 值已按科学计数法打印，并导出到：", normalizePath(p_out_dir))






## ===============================================================
## 9.x 多面板 SHAP 依赖图（示例图风格，前 8 个变量）
## ===============================================================

# 构造多面板 SHAP 依赖图的数据：取前 n_top 个重要变量
build_shap_dep_panel_data <- function(shap_obj, shap_imp, n_top = 8) {
  shap_mat <- shap_obj$shap
  X        <- shap_obj$X
  
  # 按 SHAP 重要性排序，取前 n_top
  vars_all <- shap_imp$variable
  vars_sel <- vars_all[seq_len(min(n_top, length(vars_all)))]
  
  plot_list <- lapply(seq_along(vars_sel), function(i) {
    v  <- vars_sel[i]
    xv <- X[[v]]
    sv <- shap_mat[, v]
    
    # 只处理数值型变量（和示例图一致）；分类变量直接跳过
    if (!is.numeric(xv)) {
      message("[SHAP panel] 变量 ", v, " 非数值型，跳过（仅绘制连续变量）。")
      return(NULL)
    }
    
    dfv <- data.frame(
      feature   = xv,
      shap      = sv,
      variable  = v,
      var_label = label_var(v),
      rank      = i,
      stringsAsFactors = FALSE
    )
    
    # Moraines 1/2 没有影响，这里只是防守性写法
    if (v %in% moraine_vars && !is.numeric(dfv$feature)) {
      dfv <- dfv[dfv$feature != "Missing", , drop = FALSE]
    }
    
    dfv
  })
  
  plot_list <- Filter(Negate(is.null), plot_list)
  if (length(plot_list) == 0) stop("没有可用于面板图的数值型变量。")
  
  df_all <- do.call(rbind, plot_list)
  
  # 面板标题加 (a)(b)... 和变量名
  letters_idx <- letters[seq_len(max(df_all$rank))]
  panel_names <- paste0(
  #  "(", letters_idx, ") ",
    vapply(vars_sel, label_var, character(1))
  )
  df_all$panel <- factor(
    panel_names[df_all$rank],
    levels = panel_names
  )
  
  df_all
}

# 画多面板 SHAP 依赖图：灰色散点 + 红色 loess 曲线
plot_shap_dep_panel <- function(shap_obj, shap_imp, group_label,
                                n_top = 8) {
  df_all <- build_shap_dep_panel_data(shap_obj, shap_imp, n_top = n_top)
  
  ggplot(df_all, aes(x = feature, y = shap)) +
    geom_point(color = "grey40", alpha = 0.4, size = 1.2) +
    geom_smooth(method = "loess", se = FALSE,
                color = "red", size = 1) +
    facet_wrap(~ panel, scales = "free_x", ncol = 4) +
    labs(
      x = "The eight most important predictors",
      y = "Shapley value",
      title = paste0("SHAP dependence of top predictors - ", group_label)
    ) +
    theme_bw() +
    theme(
      plot.title       = element_text(hjust = 0.5, size = 12, colour = "black"),
      axis.title.x     = element_text(size = 12, colour = "black"),
      axis.title.y     = element_text(size = 12, colour = "black"),
      axis.text.x      = element_text(size = 12, colour = "black"),
      axis.text.y      = element_text(size = 12, colour = "black"),
      strip.text       = element_text(size = 12, colour = "black"),
      panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
      panel.grid.minor = element_blank()
    )
}

# --------- 生成 & 导出 CLVR / VLAR 多面板图 ---------

# CLVR
p_shap_panel_clvr <- plot_shap_dep_panel(
  shap_obj  = shap_clvr,
  shap_imp  = shap_imp_clvr,
  group_label = "CLVR",
  n_top = 15
)

ggsave(
  filename = file.path(shap_dir, "SHAP_Dep_Panel_CLVR_Top8.png"),
  plot     = p_shap_panel_clvr,
  width    = 10,   # 可按需要微调
  height   = 5,
  dpi      = 300
)

# VLAR
p_shap_panel_vlar <- plot_shap_dep_panel(
  shap_obj  = shap_vlar,
  shap_imp  = shap_imp_vlar,
  group_label = "VLAR",
  n_top = 15
)

ggsave(
  filename = file.path(shap_dir, "SHAP_Dep_Panel_VLAR_Top8.png"),
  plot     = p_shap_panel_vlar,
  width    = 10,
  height   = 5,
  dpi      = 300
)




## ===============================================================
## 9.xx 多面板 SHAP 依赖图（只针对类别变量，横轴为原始类别值）
## ===============================================================

# 构造类别变量的多面板 SHAP 数据
build_shap_dep_panel_cat <- function(shap_obj, shap_imp, n_top = 4) {
  shap_mat <- shap_obj$shap
  X        <- shap_obj$X
  
  # 先从按 SHAP 重要性排序的列表里，筛出真正是“非数值”的变量
  vars_all <- shap_imp$variable
  is_factor_var <- vapply(
    vars_all,
    function(v) !is.numeric(X[[v]]),
    logical(1)
  )
  factor_vars <- vars_all[is_factor_var]
  if (length(factor_vars) == 0) {
    stop("当前模型中没有需要绘制的类别型变量。")
  }
  
  vars_sel <- factor_vars[seq_len(min(n_top, length(factor_vars)))]
  
  plot_list <- lapply(seq_along(vars_sel), function(i) {
    v   <- vars_sel[i]
    xv  <- X[[v]]
    sv  <- shap_mat[, v]
    if (is.null(xv)) return(NULL)
    
    # Moraines 1 / 2：过滤 Missing
    if (v %in% moraine_vars) {
      xv_chr <- as.character(xv)
      keep   <- xv_chr != "Missing"
      xv     <- xv[keep]
      sv     <- sv[keep]
    }
    
    # 用原始类别代码作为横坐标刻度（0,1,2,...）
    x_code <- factor_to_code(v, xv)  # 前面我们已经定义过这个函数
    
    data.frame(
      x_cat     = x_code,
      shap      = sv,
      variable  = v,
      var_label = label_var(v),
      rank      = i,
      stringsAsFactors = FALSE
    )
  })
  
  plot_list <- Filter(Negate(is.null), plot_list)
  if (length(plot_list) == 0) stop("没有可用于类别面板图的变量。")
  
  df_all <- do.call(rbind, plot_list)
  
  # 面板标题加 (a)(b)... + 变量名（用 label_var）
  letters_idx <- letters[seq_len(max(df_all$rank))]
  panel_names <- paste0(
  #  "(", letters_idx, ") ",
    vapply(vars_sel, label_var, character(1))
  )
  df_all$panel <- factor(
    panel_names[df_all$rank],
    levels = panel_names
  )
  
  df_all
}

# 多面板 SHAP 依赖图（只包含类别变量）
# 多面板 SHAP 依赖图（只包含类别变量）
# 多面板 SHAP 依赖图（只包含类别变量）
plot_shap_dep_panel_cat <- function(shap_obj, shap_imp, group_label,
                                    n_top = 4) {
  df_all <- build_shap_dep_panel_cat(shap_obj, shap_imp, n_top = n_top)
  
  ggplot(df_all, aes(x = x_cat, y = shap)) +
    # 箱线图
    geom_boxplot(
      fill  = "grey80",
      color = "black",
      alpha = 0.8,
      outlier.size = 0.3
    ) +
    # 抖动散点
    geom_jitter(
      width = 0.15,
      alpha = 0.3,
      size  = 0.8,
      color = "grey30"
    ) +
    # 每个类别均值的红色连接线
    stat_summary(
      aes(group = 1),
      fun  = mean,
      geom = "line",
      color = "red",
      linewidth = 1.5
    ) +
    facet_wrap(~ panel, scales = "free_x", ncol = 4) +
    labs(
      x = "Categorical predictors (original codes)",
      y = "Shapley value",
      title = paste0("SHAP dependence of categorical predictors - ", group_label)
    ) +
    theme_bw() +
    theme(
      plot.title       = element_text(hjust = 0.5, size = 12, colour = "black"),
      axis.title.x     = element_text(size = 12, colour = "black"),
      axis.title.y     = element_text(size = 12, colour = "black"),
      axis.text.x      = element_text(size = 12, colour = "black"),
      axis.text.y      = element_text(size = 12, colour = "black"),
      strip.text       = element_text(size = 12, colour = "black"),
      panel.grid.major = element_line(color = "grey85", linewidth = 0.3),
      panel.grid.minor = element_blank()
    )
}



## --------- CLVR：类别变量多面板 SHAP 图 ---------
p_shap_cat_clvr <- plot_shap_dep_panel_cat(
  shap_obj   = shap_clvr,
  shap_imp   = shap_imp_clvr,
  group_label = "CLVR",
  n_top      = 7   # 自己改想要展示的类别变量个数
)

ggsave(
  filename = file.path(shap_dir, "SHAP_Dep_Panel_CLVR_Categorical.png"),
  plot     = p_shap_cat_clvr,
  width    = 10,
  height   = 5,
  dpi      = 300
)

## --------- VLAR：类别变量多面板 SHAP 图 ---------
p_shap_cat_vlar <- plot_shap_dep_panel_cat(
  shap_obj   = shap_vlar,
  shap_imp   = shap_imp_vlar,
  group_label = "VLAR",
  n_top      = 7
)

ggsave(
  filename = file.path(shap_dir, "SHAP_Dep_Panel_VLAR_Categorical.png"),
  plot     = p_shap_cat_vlar,
  width    = 10,
  height   = 5,
  dpi      = 300
)



## ===============================================================
## 9.xx 归一化 Shapley 重要性图
## 预测因子的重要性 = 每个因子的 mean(|Shapley|)，
## 再除以所有因子 mean(|Shapley|) 之和 × 100%
## ===============================================================

# 画归一化 Shapley 重要性图（单组）
plot_shap_importance_normalized <- function(shap_imp, group_label) {
  ggplot(
    shap_imp,
    aes(x = reorder(variable_lab, importance_pct),
        y = importance_pct,
        fill = group)
  ) +
    geom_col() +
    coord_flip() +
    scale_fill_manual(values = group_colors, name = "Group") +
    labs(
      x = NULL,
      y = "Importance (%)",
      #title = paste0("Normalized SHAP importance - ", group_label),
      #subtitle = "Importance is mean absolute Shapley value per predictor,\nnormalized by the sum over all predictors (×100%)"
    ) +
    theme(legend.position = "right",
          plot.title  = element_text(hjust = 0.5))
}

# --------- CLVR ---------
p_shap_imp_norm_clvr <- plot_shap_importance_normalized(
  shap_imp    = shap_imp_clvr,
  group_label = "CLVR"
)

ggsave(
  filename = file.path(shap_dir, "SHAP_Importance_Normalized_CLVR.png"),
  plot     = p_shap_imp_norm_clvr,
  width    = 16,
  height   = 8,
  dpi      = 300
)

# --------- VLAR ---------
p_shap_imp_norm_vlar <- plot_shap_importance_normalized(
  shap_imp    = shap_imp_vlar,
  group_label = "VLAR"
)

ggsave(
  filename = file.path(shap_dir, "SHAP_Importance_Normalized_VLAR.png"),
  plot     = p_shap_imp_norm_vlar,
  width    = 16,
  height   = 8,
  dpi      = 300
)

print(shap_imp_clvr)




## ===============================================================
## 9.x 预测 vs 观测散点图（使用 OOB 预测 + OOB R²）
## ===============================================================

plot_pred_vs_obs_oob <- function(model, data_df, y_name, group_label, out_file) {
  y_obs <- data_df[[y_name]]
  
  # ranger 对训练集的 model$predictions 就是 OOB 预测
  if (!is.null(model$predictions) &&
      length(model$predictions) == length(y_obs)) {
    y_pred <- model$predictions
  } else {
    # 兜底：如果没有保存 OOB 预测，就用普通预测
    y_pred <- predict(model, data = data_df)$predictions
  }
  
  df <- tibble::tibble(
    Observed  = y_obs,
    Predicted = y_pred
  )
  
  # OOB R²：和调参时一致的公式 1 - MSE_oob / Var(y)
  mse_oob <- model$prediction.error
  var_y   <- var(y_obs, na.rm = TRUE)
  r2_oob  <- if (is.finite(mse_oob) && is.finite(var_y) && var_y > 0) {
    1 - mse_oob / var_y
  } else {
    NA_real_
  }
  
  # 线性回归只用来估 slope 和 p 值（R² 用 OOB 的）
  fit <- lm(Observed ~ Predicted, data = df)
  s   <- summary(fit)
  slope <- coef(fit)[2]
  pval  <- coef(s)[2, "Pr(>|t|)"]
  
  p_lab <- if (pval < 0.0001) "p < 0.0001" else paste0("p = ", signif(pval, 2))
  
  txt <- paste0(
    group_label, "\n",
    "OOB R² = ", sprintf("%.2f", r2_oob), "\n",
    "Slope = ", sprintf("%.2f", slope), "\n",
    p_lab
  )
  
  gp <- ggplot(df, aes(x = Predicted, y = Observed)) +
    geom_point(alpha = 0.3, size = 1.2) +
    geom_abline(intercept = 0, slope = 1, color = "red", linewidth = 1) +
    labs(
      x = "Predicted NDVI change rate",
      y = "Observed NDVI change rate",
      #title = paste0("Random Forest (OOB) - ", group_label)
    ) +
    annotate(
      "text",
      x     = min(df$Predicted, na.rm = TRUE),
      y     = max(df$Observed,  na.rm = TRUE),
      label = txt,
      hjust = 0,
      vjust = 1,
      size  = 8   # 字号稍微大一点
    ) +
    theme(
      plot.title   = element_text(hjust = 0.5, size = 25, colour = "black"),
      axis.title.x = element_text(size = 25, colour = "black"),
      axis.title.y = element_text(size = 25, colour = "black"),
      axis.text.x  = element_text(size = 25, colour = "black"),
      axis.text.y  = element_text(size = 25, colour = "black")
    )
  
  ggsave(
    filename = out_file,
    plot     = gp,
    width    = 10,
    height   = 8,
    dpi      = 300
  )
  
  gp
}

## --------- 调用：CLVR / VLAR 的 OOB 散点图 ---------

p_scatter_clvr_oob <- plot_pred_vs_obs_oob(
  model      = rf_vlc,
  data_df    = data_vlc,
  y_name     = y_var,
  group_label = "CLVR",
  out_file   = file.path(scatter_dir, "Scatter_RF_CLVR_OOB.png")
)

p_scatter_vlar_oob <- plot_pred_vs_obs_oob(
  model      = rf_clv,
  data_df    = data_clv,
  y_name     = y_var,
  group_label = "VLAR",
  out_file   = file.path(scatter_dir, "Scatter_RF_VLAR_OOB.png")
)


## ===============================================================
## 9.x 预测 vs 观测散点图（使用 OOB 预测 + OOB R²）
## ===============================================================

plot_pred_vs_obs_oob <- function(model, data_df, y_name, group_label, out_file) {
  y_obs <- data_df[[y_name]]
  
  # ranger 对训练集的 model$predictions 就是 OOB 预测
  if (!is.null(model$predictions) &&
      length(model$predictions) == length(y_obs)) {
    y_pred <- model$predictions
  } else {
    # 兜底：如果没有保存 OOB 预测，就用普通预测
    y_pred <- predict(model, data = data_df)$predictions
  }
  
  df <- tibble::tibble(
    Observed  = y_obs,
    Predicted = y_pred
  )
  
  # OOB R²：和调参时一致的公式 1 - MSE_oob / Var(y)
  mse_oob <- model$prediction.error
  var_y   <- var(y_obs, na.rm = TRUE)
  r2_oob  <- if (is.finite(mse_oob) && is.finite(var_y) && var_y > 0) {
    1 - mse_oob / var_y
  } else {
    NA_real_
  }
  
  # 线性回归只用来估 slope 和 p 值（R² 用 OOB 的）
  fit <- lm(Observed ~ Predicted, data = df)
  s   <- summary(fit)
  slope <- coef(fit)[2]
  pval  <- coef(s)[2, "Pr(>|t|)"]
  
  p_lab <- if (pval < 0.0001) "p < 0.0001" else paste0("p = ", signif(pval, 2))
  
  txt <- paste0(
    group_label, "\n",
    "OOB R² = ", sprintf("%.2f", r2_oob), "\n",
    "Slope = ", sprintf("%.2f", slope), "\n",
    p_lab
  )
  
  gp <- ggplot(df, aes(x = Predicted, y = Observed)) +
    geom_point(alpha = 0.3, size = 1.2) +
    geom_abline(intercept = 0, slope = 1, color = "red", linewidth = 1) +
    labs(
      x = "Predicted NDVI change rate",
      y = "Observed NDVI change rate",
      #title = paste0("Random Forest (OOB) - ", group_label)
    ) +
    annotate(
      "text",
      x     = min(df$Predicted, na.rm = TRUE),
      y     = max(df$Observed,  na.rm = TRUE),
      label = txt,
      hjust = 0,
      vjust = 1,
      size  = 8   # 字号稍微大一点
    ) +
    theme(
      plot.title   = element_text(hjust = 0.5, size = 25, colour = "black"),
      axis.title.x = element_text(size = 25, colour = "black"),
      axis.title.y = element_text(size = 25, colour = "black"),
      axis.text.x  = element_text(size = 25, colour = "black"),
      axis.text.y  = element_text(size = 25, colour = "black")
    )
  
  ggsave(
    filename = out_file,
    plot     = gp,
    width    = 10,
    height   = 8,
    dpi      = 300
  )
  
  gp
}

## --------- 调用：CLVR / VLAR 的 OOB 散点图 ---------

p_scatter_clvr_oob <- plot_pred_vs_obs_oob(
  model      = rf_vlc,
  data_df    = data_vlc,
  y_name     = y_var,
  group_label = "CLVR",
  out_file   = file.path(scatter_dir, "Scatter_RF_CLVR_OOB.png")
)

p_scatter_vlar_oob <- plot_pred_vs_obs_oob(
  model      = rf_clv,
  data_df    = data_clv,
  y_name     = y_var,
  group_label = "VLAR",
  out_file   = file.path(scatter_dir, "Scatter_RF_VLAR_OOB.png")
)





## ===============================================================
## 9.x 预测 vs 观测散点图（使用 OOB 预测 + OOB R²）
## ===============================================================

plot_pred_vs_obs_oob <- function(model, data_df, y_name, group_label, out_file) {
  y_obs <- data_df[[y_name]]
  
  # ranger 对训练集的 model$predictions 就是 OOB 预测
  if (!is.null(model$predictions) &&
      length(model$predictions) == length(y_obs)) {
    y_pred <- model$predictions
  } else {
    # 兜底：如果没有保存 OOB 预测，就用普通预测
    y_pred <- predict(model, data = data_df)$predictions
  }
  
  df <- tibble::tibble(
    Observed  = y_obs,
    Predicted = y_pred
  )
  
  # OOB R²：和调参时一致的公式 1 - MSE_oob / Var(y)
  mse_oob <- model$prediction.error
  var_y   <- var(y_obs, na.rm = TRUE)
  r2_oob  <- if (is.finite(mse_oob) && is.finite(var_y) && var_y > 0) {
    1 - mse_oob / var_y
  } else {
    NA_real_
  }
  
  # 线性回归只用来估 slope 和 p 值（R² 用 OOB 的）
  fit <- lm(Observed ~ Predicted, data = df)
  s   <- summary(fit)
  slope <- coef(fit)[2]
  pval  <- coef(s)[2, "Pr(>|t|)"
  ]
  
  p_lab <- if (pval < 0.0001) "p < 0.0001" else paste0("p = ", signif(pval, 2))
  
  txt <- paste0(
    group_label, "\n",
    "OOB R² = ", sprintf("%.2f", r2_oob), "\n",
    "Slope = ", sprintf("%.2f", slope), "\n",
    p_lab
  )
  
  gp <- ggplot(df, aes(x = Predicted, y = Observed)) +
    # 带透明度的蓝色大点
    geom_point(alpha = 0.4, size = 2.5, color = "steelblue") +
    # 1:1 线：黑色、线宽 2
    geom_abline(intercept = 0, slope = 1, color = "black", linewidth = 1.5) +
    labs(
      x = "Predicted NDVI change rate",
      y = "Observed NDVI change rate"
      #title = paste0("Random Forest (OOB) - ", group_label)
    ) +
    annotate(
      "text",
      x     = min(df$Predicted, na.rm = TRUE),
      y     = max(df$Observed,  na.rm = TRUE),
      label = txt,
      hjust = 0,
      vjust = 1,
      size  = 8   # 字号稍微大一点
    ) +
    theme(
      plot.title   = element_text(hjust = 0.5, size = 25, colour = "black"),
      axis.title.x = element_text(size = 25, colour = "black"),
      axis.title.y = element_text(size = 25, colour = "black"),
      axis.text.x  = element_text(size = 25, colour = "black"),
      axis.text.y  = element_text(size = 25, colour = "black")
    )
  
  ggsave(
    filename = out_file,
    plot     = gp,
    width    = 10,
    height   = 8,
    dpi      = 300
  )
  
  gp
}

## --------- 调用：CLVR / VLAR 的 OOB 散点图 ---------

p_scatter_clvr_oob <- plot_pred_vs_obs_oob(
  model       = rf_vlc,
  data_df     = data_vlc,
  y_name      = y_var,
  group_label = "CLVR",
  out_file    = file.path(scatter_dir, "Scatter_RF_CLVR_OOB.png")
)

p_scatter_vlar_oob <- plot_pred_vs_obs_oob(
  model       = rf_clv,
  data_df     = data_clv,
  y_name      = y_var,
  group_label = "VLAR",
  out_file    = file.path(scatter_dir, "Scatter_RF_VLAR_OOB.png")
)


############################################################
#############################################################
## ===============================================================
## SHAP interaction values（fastshap）
## ===============================================================


select_best_color_var <- function(shap_obj, var_x, candidates) {
  shap_vals <- shap_obj$shap[, var_x]
  X         <- shap_obj$X
  
  cors <- sapply(candidates, function(v) {
    if (v == var_x) return(NA_real_)
    xv <- X[[v]]
    if (is.null(xv)) return(NA_real_)
    
    if (is.numeric(xv)) {
      suppressWarnings(cor(xv, shap_vals, use = "complete.obs"))
    } else {
      # 类别变量：用组间均值差的 proxy
      tapply(shap_vals, xv, mean, na.rm = TRUE) |> sd(na.rm = TRUE)
    }
  })
  
  names(cors)[which.max(abs(cors))]
}

plot_shap_dep_auto <- function(shap_obj, var_x, var_color, group_label) {
  X <- shap_obj$X
  
  df <- data.frame(
    x     = X[[var_x]],
    shap  = shap_obj$shap[, var_x],
    color = X[[var_color]]
  )
  
  is_color_num <- is.numeric(df$color)
  
  p <- ggplot(df, aes(x = x, y = shap))
  
  if (is_color_num) {
    # 数值 × 数值
    p <- p +
      geom_point(aes(color = color), alpha = 0.45, size = 1.2) +
      scale_color_viridis_c()
  } else {
    # 数值 × 类别
    df$color <- as.factor(df$color)
    p <- p +
      geom_point(aes(color = color), alpha = 0.55, size = 1.4) +
      scale_color_brewer(palette = "Set1")
  }
  
  p +
    geom_smooth(
      method = "loess",
      se = FALSE,
      color = "black",
      linewidth = 1.4
    ) +
    labs(
      x = label_var(var_x),
      y = "Shapley value",
      color = label_var(var_color),
      title = paste0(
        "SHAP dependence: ",
        label_var(var_x),
        " (colored by ",
        label_var(var_color),
        ") — ",
        group_label
      )
    ) +
    theme_bw() +
    theme(
      plot.title   = element_text(hjust = 0.5, size = 26, colour = "black"),
      axis.text    = element_text(size = 22, colour = "black"),
      axis.title   = element_text(size = 24, colour = "black"),
      legend.title = element_text(size = 22, colour = "black"),
      legend.text  = element_text(size = 20, colour = "black"),
      panel.border = element_rect(colour = "black", linewidth = 2)
    )
}


out_dir <- file.path(shap_dir, "SHAP_Dependence_AutoColored")
dir.create(out_dir, showWarnings = FALSE)

vars_clvr <- shap_imp_clvr$variable[seq_len(6)]

for (v in vars_clvr) {
  best_color <- select_best_color_var(
    shap_obj   = shap_clvr,
    var_x      = v,
    candidates = vars_clvr
  )
  
  ggsave(
    filename = file.path(
      out_dir,
      paste0("SHAP_Dep_CLVR_", v, "_by_", best_color, ".png")
    ),
    plot = plot_shap_dep_auto(
      shap_obj    = shap_clvr,
      var_x       = v,
      var_color   = best_color,
      group_label = "CLVR"
    ),
    width  = 12,
    height = 6,
    dpi    = 300
  )
}

vars_vlar <- shap_imp_vlar$variable[seq_len(6)]

for (v in vars_vlar) {
  best_color <- select_best_color_var(
    shap_obj   = shap_vlar,
    var_x      = v,
    candidates = vars_vlar
  )
  
  ggsave(
    filename = file.path(
      out_dir,
      paste0("SHAP_Dep_VLAR_", v, "_by_", best_color, ".png")
    ),
    plot = plot_shap_dep_auto(
      shap_obj    = shap_vlar,
      var_x       = v,
      var_color   = best_color,
      group_label = "VLAR"
    ),
    width  = 12,
    height = 6,
    dpi    = 300
  )
}















































