df <- read.csv("~/Documents/individual_respondents_database_2018_2024.csv", header=TRUE)

library(logisticPCA)
library(dplyr)

years <- c(2018, 2020, 2022, 2024)
vars <- c("t2_enc", "t3_enc", "t4_enc", "t7_enc",
          "t8_enc", "t17_enc", "t11_enc", "t12_enc")
math_vars <- c("t7_enc", "t8_enc", "t17_enc", "t11_enc")

df_all_years <- data.frame()

for (year in years){
  df_year <- df %>% filter(id_w == year)
  logpca_cv <- cv.lpca(df_year[vars], ks = 3, ms = 1:10)
  optimal_m <- which.min(logpca_cv)
  
  lpca_1 <- logisticPCA(df_year[vars], k = 1, m = optimal_m, quiet = TRUE)
  lpca_1_dev <- lpca_1$prop_deviance_expl
  lpca_2 <- logisticPCA(df_year[vars], k = 2, m = optimal_m, quiet = TRUE)
  lpca_2_dev <- lpca_2$prop_deviance_expl
  lpca_3 <- logisticPCA(df_year[vars], k = 3, m = optimal_m, quiet = TRUE)
  lpca_3_dev <- lpca_3$prop_deviance_expl
  lpca_4 <- logisticPCA(df_year[vars], k = 4, m = optimal_m, quiet = TRUE)
  lpca_4_dev <- lpca_4$prop_deviance_expl
  
  get_loadings_df <- function(lpca_obj, var_names) {
    L <- as.data.frame(lpca_obj$U)
    L$variable <- var_names
    L
  }
  
  write.csv(get_loadings_df(lpca_1, vars),
            sprintf("lpca_loadings_year%d_k1.csv", year),
            row.names = FALSE)
  write.csv(get_loadings_df(lpca_2, vars),
            sprintf("lpca_loadings_year%d_k2.csv", year),
            row.names = FALSE)
  write.csv(get_loadings_df(lpca_3, vars),
            sprintf("lpca_loadings_year%d_k3.csv", year),
            row.names = FALSE)
  write.csv(get_loadings_df(lpca_4, vars),
            sprintf("lpca_loadings_year%d_k4.csv", year),
            row.names = FALSE)

  logpca_math_cv <- cv.lpca(df_year[math_vars], ks = 3, ms = 1:10)
  optimal_math_m <- which.min(logpca_math_cv)

  lpca_1_math <- logisticPCA(df_year[math_vars], k = 1, m = optimal_math_m, quiet = TRUE)
  lpca_1_math_dev <- lpca_1_math$prop_deviance_expl
  lpca_2_math <- logisticPCA(df_year[math_vars], k = 2, m = optimal_math_m, quiet = TRUE)
  lpca_2_math_dev <- lpca_2_math$prop_deviance_expl
  lpca_3_math <- logisticPCA(df_year[math_vars], k = 3, m = optimal_math_m, quiet = TRUE)
  lpca_3_math_dev <- lpca_3_math$prop_deviance_expl
  lpca_4_math <- logisticPCA(df_year[math_vars], k = 4, m = optimal_math_m, quiet = TRUE)
  lpca_4_math_dev <- lpca_4_math$prop_deviance_expl
  
  write.csv(get_loadings_df(lpca_1_math, math_vars),
            sprintf("lpca_math_loadings_year%d_k1.csv", year),
            row.names = FALSE)
  write.csv(get_loadings_df(lpca_2_math, math_vars),
            sprintf("lpca_math_loadings_year%d_k2.csv", year),
            row.names = FALSE)
  write.csv(get_loadings_df(lpca_3_math, math_vars),
            sprintf("lpca_math_loadings_year%d_k3.csv", year),
            row.names = FALSE)
  write.csv(get_loadings_df(lpca_4_math, math_vars),
            sprintf("lpca_math_loadings_year%d_k4.csv", year),
            row.names = FALSE)

  df_year$lpca_index_1 <- scale(lpca_1$PCs)

  first_score_2 <- scale(lpca_2$PCs[, 1])
  second_score_2 <- scale(lpca_2$PCs[, 2])
  df_year$lpca_index_2 <- lpca_1_dev/lpca_2_dev*first_score_2+(lpca_2_dev-lpca_1_dev)*second_score_2

  first_score_3 <- scale(lpca_3$PCs[, 1])
  second_score_3 <- scale(lpca_3$PCs[, 2])
  third_score_3 <- scale(lpca_3$PCs[, 3])
  df_year$lpca_index_3 <- lpca_1_dev/lpca_3_dev*first_score_3+(lpca_2_dev-lpca_1_dev)/lpca_3_dev*second_score_3+(lpca_3_dev-lpca_2_dev)/lpca_3_dev*third_score_3

  first_score_4 <- scale(lpca_4$PCs[, 1])
  second_score_4 <- scale(lpca_4$PCs[, 2])
  third_score_4 <- scale(lpca_4$PCs[, 3])
  fourth_score_4 <- scale(lpca_4$PCs[, 4])
  df_year$lpca_index_4 <- lpca_1_dev/lpca_4_dev*first_score_4+(lpca_2_dev-lpca_1_dev)/lpca_4_dev*second_score_4+(lpca_3_dev-lpca_2_dev)/lpca_4_dev*third_score_4+(lpca_4_dev-lpca_3_dev)/lpca_4_dev*fourth_score_4

  df_year$lpca_math_index_1 <- scale(lpca_1_math$PCs)

  first_score <- scale(lpca_4_math$PCs[, 1])
  second_score <- scale(lpca_4_math$PCs[, 2])
  third_score <- scale(lpca_4_math$PCs[, 3])
  fourth_score <- scale(lpca_4_math$PCs[, 4])
  df_year$lpca_math_index_4 <- lpca_1_math_dev/lpca_4_math_dev*first_score+(lpca_2_math_dev-lpca_1_math_dev)/lpca_4_math_dev*second_score+(lpca_3_math_dev-lpca_2_math_dev)/lpca_4_math_dev*third_score+(lpca_4_math_dev-lpca_3_math_dev)/lpca_4_math_dev*fourth_score
  df_all_years <- rbind(df_all_years, df_year)
}

df_all_years <- df_all_years[, c("id_w", "idind", "id_i", "id_h", "redidi", "lpca_index_1", "lpca_index_2", "lpca_index_3", "lpca_index_4", "lpca_math_index_1", "lpca_math_index_4")]
write.csv(df_all_years, "individual_respondents_2018_2024_lpca.csv")
