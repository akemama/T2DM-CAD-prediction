# ======================================================
# 研究：胱抑素C与TyG指数对2型糖尿病患者冠脉多支病变的预测价值
# 作者：您的名字
# 日期：2026-06-06
# ======================================================

# ======================================================
# 第一部分：安装和加载包（首次运行需安装）
# ======================================================

# 安装包（只需要运行一次）
# install.packages(c("readxl", "dplyr", "pROC", "tableone", "openxlsx", "ggplot2"))

# 加载包
library(readxl)
library(dplyr)
library(pROC)
library(tableone)
library(openxlsx)
library(ggplot2)

# ======================================================
# 第二部分：读取原始数据
# ======================================================

# 方法1：手动选择文件（推荐）
cat("请选择原始Excel文件：胸痛最新版20200120.xlsx\n")
file_path <- file.choose()
data_raw <- read_excel(file_path, sheet = "Sheet1")

# 方法2：直接指定路径（取消注释并修改路径）
# data_raw <- read_excel("C:/Users/akemama/Desktop/胸痛最新版20200120.xlsx", sheet = "Sheet1")

# ======================================================
# 第三部分：数据清洗
# ======================================================

data_clean <- data_raw %>%
  mutate(
    # 转为数值
    年龄 = as.numeric(年龄),
    CysC = as.numeric(as.character(CysC)),
    TG = as.numeric(as.character(TG)),
    FBG = as.numeric(as.character(FBG)),
    HbA1c = as.numeric(as.character(HbA1c)),
    TC = as.numeric(as.character(TC)),
    身高 = as.numeric(身高),
    体重 = as.numeric(体重),
    BMI = 体重 / (身高 / 100)^2,
    # 性别、吸烟、高血压
    sex = ifelse(性别 == "男", 1, 0),
    smoking = ifelse(grepl("吸烟", 吸烟史), 1, 0),
    hypertension = ifelse(grepl("高血压", 出院诊断) | grepl("高血压", 既往及合并病史), 1, 0),
    hba1c = HbA1c,
    # 多支病变
    multi_vessel = ifelse(grepl("二支病变|三支病变|两支病变", 冠脉造影检查), 1, 0),
    # TyG指数
    TG_mgdl = TG * 88.57,
    FBG_mgdl = FBG * 18.02,
    TyG = log(TG_mgdl * FBG_mgdl / 2)
  ) %>%
  filter(!is.na(年龄), !is.na(CysC), !is.na(TG), !is.na(FBG), !is.na(multi_vessel))

# 处理 HDL-C 列名
if ("HDL-C" %in% names(data_clean)) {
  data_clean <- rename(data_clean, HDL.C = `HDL-C`)
}
data_clean$HDL.C <- as.numeric(as.character(data_clean$HDL.C))

# 处理 LDL-C 列名
if ("LDL-C" %in% names(data_clean)) {
  data_clean <- rename(data_clean, LDL.C = `LDL-C`)
}
data_clean$LDL.C <- as.numeric(as.character(data_clean$LDL.C))

# 剔除缺失值
data_clean <- data_clean %>% filter(!is.na(HDL.C), !is.na(LDL.C))

# ======================================================
# 第四部分：计算新增指标和分组
# ======================================================

data_clean <- data_clean %>%
  mutate(
    # 新增指标
    TG_HDL = TG / HDL.C,
    non_HDL = TC - HDL.C,
    TyG_BMI = TyG * BMI,
    # 年龄分组
    age_group = ifelse(年龄 >= 65, "Elderly", "Non_elderly")
  )

# ======================================================
# 第五部分：保存清洗后的数据
# ======================================================

saveRDS(data_clean, "data_clean.rds")
cat("数据已保存为 data_clean.rds\n")
cat("样本量:", nrow(data_clean), "\n")
cat("多支病变人数:", sum(data_clean$multi_vessel), "\n")

# ======================================================
# 第六部分：表1 基线资料
# ======================================================

vars_table1 <- c("年龄", "sex", "smoking", "hypertension", "hba1c", 
                 "CysC", "TyG", "TG", "FBG", "HDL.C", "LDL.C", "TC")
catVars <- c("sex", "smoking", "hypertension")
table1 <- CreateTableOne(vars = vars_table1, strata = "multi_vessel", 
                         data = data_clean, factorVars = catVars)
table1_df <- as.data.frame(print(table1, printToggle = FALSE))
write.csv(table1_df, "Table1_Baseline.csv", row.names = TRUE)

# ======================================================
# 第七部分：表2 单因素logistic回归
# ======================================================

markers <- c("CysC", "TyG", "TG_HDL", "non_HDL", "TyG_BMI")
univ_results <- data.frame()

for (m in markers) {
  form <- as.formula(paste("multi_vessel ~", m))
  model <- glm(form, data = data_clean, family = binomial)
  or <- exp(coef(model))[2]
  ci <- exp(confint(model))[2, ]
  p <- coef(summary(model))[2, 4]
  univ_results <- rbind(univ_results, 
                        data.frame(指标 = m, OR = or, 
                                   CI_low = ci[1], CI_high = ci[2], P值 = p))
}
write.csv(univ_results, "Table2_Univariable.csv", row.names = FALSE)

# ======================================================
# 第八部分：表3 多因素logistic回归
# ======================================================

covariates <- c("年龄", "sex", "smoking", "hypertension", "hba1c")
multiv_results <- data.frame()

for (m in markers) {
  form <- as.formula(paste("multi_vessel ~", paste(c(covariates, m), collapse = " + ")))
  model <- glm(form, data = data_clean, family = binomial)
  idx <- length(coef(model))
  or <- exp(coef(model))[idx]
  ci <- exp(confint(model))[idx, ]
  p <- coef(summary(model))[idx, 4]
  multiv_results <- rbind(multiv_results,
                          data.frame(指标 = m, OR = or,
                                     CI_low = ci[1], CI_high = ci[2], P值 = p))
}
write.csv(multiv_results, "Table3_Multivariable.csv", row.names = FALSE)

# ======================================================
# 第九部分：表4 AUC比较
# ======================================================

auc_df <- data.frame()
for (m in markers) {
  roc_obj <- roc(data_clean$multi_vessel, data_clean[[m]], quiet = TRUE)
  auc_val <- as.numeric(auc(roc_obj))
  ci_val <- as.numeric(ci.auc(roc_obj))
  auc_df <- rbind(auc_df, data.frame(指标 = m, AUC = auc_val,
                                     CI_low = ci_val[1], CI_high = ci_val[3]))
}
auc_df <- auc_df[order(-auc_df$AUC), ]
write.csv(auc_df, "Table4_AUC.csv", row.names = FALSE)

# ======================================================
# 第十部分：表5 年龄亚组
# ======================================================

data_elderly <- filter(data_clean, age_group == "Elderly")
data_non <- filter(data_clean, age_group == "Non_elderly")

subgroup_results <- data.frame()
for (sg in c("Elderly", "Non_elderly")) {
  data_sub <- if (sg == "Elderly") data_elderly else data_non
  roc_c <- roc(data_sub$multi_vessel, data_sub$CysC, quiet = TRUE)
  roc_t <- roc(data_sub$multi_vessel, data_sub$TyG, quiet = TRUE)
  auc_c <- as.numeric(auc(roc_c))
  auc_t <- as.numeric(auc(roc_t))
  p_val <- as.numeric(roc.test(roc_c, roc_t, method = "delong")$p.value)
  subgroup_results <- rbind(subgroup_results,
                            data.frame(亚组 = sg, 样本量 = nrow(data_sub), 
                                       多支病变数 = sum(data_sub$multi_vessel),
                                       CysC_AUC = auc_c, TyG_AUC = auc_t, P值 = p_val))
}
write.csv(subgroup_results, "Table5_Age_Subgroup.csv", row.names = FALSE)

# ======================================================
# 第十一部分：保存为单个Excel文件（可选）
# ======================================================

wb <- createWorkbook()
addWorksheet(wb, "表1_基线资料")
writeData(wb, "表1_基线资料", table1_df)
addWorksheet(wb, "表2_单因素回归")
writeData(wb, "表2_单因素回归", univ_results)
addWorksheet(wb, "表3_多因素回归")
writeData(wb, "表3_多因素回归", multiv_results)
addWorksheet(wb, "表4_AUC比较")
writeData(wb, "表4_AUC比较", auc_df)
addWorksheet(wb, "表5_年龄亚组")
writeData(wb, "表5_年龄亚组", subgroup_results)
saveWorkbook(wb, "Tables_1_to_5.xlsx", overwrite = TRUE)

# ======================================================
# 第十二部分：图1 全人群ROC曲线
# ======================================================

pdf("Figure1_Full_ROC.pdf", width = 6, height = 6)
roc_cysc <- roc(data_clean$multi_vessel, data_clean$CysC)
roc_tyg <- roc(data_clean$multi_vessel, data_clean$TyG)
plot(roc_cysc, col = "red", lwd = 2, main = "ROC Curves: CysC vs TyG",
     xlab = "1 - Specificity", ylab = "Sensitivity")
lines(roc_tyg, col = "blue", lwd = 2)
legend("bottomright", legend = c(paste("CysC AUC =", round(auc(roc_cysc), 3)),
                                 paste("TyG AUC =", round(auc(roc_tyg), 3))),
       col = c("red", "blue"), lwd = 2)
dev.off()

# ======================================================
# 第十三部分：图2 年龄亚组ROC曲线
# ======================================================

pdf("Figure2_Age_Subgroup_ROCs.pdf", width = 8, height = 10)
par(mfrow = c(2, 1))

plot(roc(data_elderly$multi_vessel, data_elderly$CysC), col = "red", lwd = 2.5,
     main = paste("Elderly Group (≥65y, n=", nrow(data_elderly), ", MVD=", sum(data_elderly$multi_vessel), ")"),
     xlab = "1 - Specificity", ylab = "Sensitivity", identity.lty = 2)
lines(roc(data_elderly$multi_vessel, data_elderly$TyG), col = "blue", lwd = 2.5)
legend("bottomright", legend = c("CysC", "TyG"), col = c("red", "blue"), lwd = 2.5)

plot(roc(data_non$multi_vessel, data_non$CysC), col = "red", lwd = 2.5,
     main = paste("Non-elderly Group (<65y, n=", nrow(data_non), ", MVD=", sum(data_non$multi_vessel), ")"),
     xlab = "1 - Specificity", ylab = "Sensitivity", identity.lty = 2)
lines(roc(data_non$multi_vessel, data_non$TyG), col = "blue", lwd = 2.5)
legend("bottomright", legend = c("CysC", "TyG"), col = c("red", "blue"), lwd = 2.5)

dev.off()

# ======================================================
# 完成提示
# ======================================================

cat("\n========== 全部完成！==========\n")
cat("保存位置:", getwd(), "\n\n")
cat("生成的文件:\n")
cat("  - data_clean.rds (清洗后的数据)\n")
cat("  - Tables_1_to_5.xlsx (5个表格)\n")
cat("  - Table1_Baseline.csv\n")
cat("  - Table2_Univariable.csv\n")
cat("  - Table3_Multivariable.csv\n")
cat("  - Table4_AUC.csv\n")
cat("  - Table5_Age_Subgroup.csv\n")
cat("  - Figure1_Full_ROC.pdf\n")
cat("  - Figure2_Age_Subgroup_ROCs.pdf\n")