### 第9講 資料

library(tidymodels)

#| fig-width: 6
#' 東京の気象データによる判別分析
#' データの整理
tw_data <- read_csv("data/tokyo_weather.csv")
da_metrics <- read_csv("data/da_metrics.csv")
tw_subset  <- tw_data |> 
  filter(month %in% c(8,9)) |> # 8,9月のデータ
  select(temp, humid, month) |> # 気温・湿度・月を選択
  mutate(month = as_factor(month)) # 月を因子化
#' 線形判別関数の推定
tw_formula <- month ~ temp + humid
tw_lda <- lda(formula = tw_formula, data = tw_subset)
tw_lda_fitted <- predict(tw_lda) # 判別関数によるクラス分類結果の取得
#' 判別関数により予測されるラベルの図示
range_x <- range(tw_subset[["temp"]])  # 気温の値域
range_y <- range(tw_subset[["humid"]]) # 湿度の値域
grid_x <- pretty(range_x, 100) # 気温の値域の格子点を作成
grid_y <- pretty(range_y, 100) # 湿度の値域の格子点を作成
grid_xy <- expand.grid(temp = grid_x,
                       humid = grid_y) # 2次元の格子点を作成
tw_lda_grid <- predict(tw_lda, # 格子点上の判別関数値を計算
                       newdata = grid_xy)
as_tibble(grid_xy) |> 
  mutate(predict = tw_lda_grid[["class"]]) |>
  ggplot(aes(x = temp, y = humid)) +
  geom_tile(aes(fill = predict), alpha = 0.3) +
  geom_point(data = tw_subset,
             aes(x = temp, y = humid, colour = month)) +
  labs(x = "気温", y = "湿度",
       fill = "予測", colour = "真値",
       title = "線形判別")

#| fig-width: 6
#' 2次判別関数を推定
tw_qda <- qda(formula = tw_formula, data = tw_subset)
tw_qda_fitted <- predict(tw_qda) # 判別関数によるクラス分類結果の取得
#' 判別関数により予測されるラベルの図示
tw_qda_grid <- predict(tw_qda, # 格子点上の判別関数値を計算
                       newdata = grid_xy)
as_tibble(grid_xy) |> 
  mutate(predict = tw_qda_grid[["class"]]) |>
  ggplot(aes(x = temp, y = humid)) +
  geom_tile(aes(fill = predict), alpha = 0.3) +
  geom_point(data = tw_subset,
             aes(x = temp, y = humid, colour = month)) +
  labs(x = "温度", y = "湿度",
       fill = "予測", colour = "真値",
       title = "2次判別")

#| include: false
tw_lda_result <- tibble(true = tw_subset[["month"]],
                        fitted = tw_lda_fitted[["class"]])
tw_qda_result <- tibble(true = tw_subset[["month"]],
                        fitted = tw_qda_fitted[["class"]])

#| fig-cap: "線形判別の混同行列"
#' 線形判別関数の混同行列
tw_lda_cm <- tw_lda_result |>
  yardstick::conf_mat(truth = true, estimate = fitted)
tw_lda_cm |>
  autoplot(type = "heatmap") +
  labs(title = "Linear Discriminant")

#| fig-cap: "2次判別の混同行列"
#' 2次判別関数の混同行列
tw_qda_cm <- tw_qda_result |>
  yardstick::conf_mat(truth = true, estimate = fitted)
tw_qda_cm |>
  autoplot(type = "heatmap") +
  labs(title = "Quadratic Discriminant")

#| include: false
tw_lda_result <- tibble(true = tw_subset[["month"]],
                        fitted = tw_lda_fitted[["class"]])
tw_qda_result <- tibble(true = tw_subset[["month"]],
                        fitted = tw_qda_fitted[["class"]])

#' データの表示
tibble(##指標 = summary(tw_lda_cm)[[".metric"]],
  指標 = da_metrics[["name"]],
  値 = summary(tw_lda_cm)[[".estimate"]]) |>
  View()

#' データの表示
tibble(##指標 = summary(tw_qda_cm)[[".metric"]],
  指標 = da_metrics[["name"]],
  値 = summary(tw_qda_cm)[[".estimate"]]) |>
  View()

#| fig-cap: "線形判別のROC曲線"
#' 線形判別関数のROC曲線
foo <- tw_subset |>
  bind_cols(tw_lda_fitted[["posterior"]]) |>
  roc_auc(truth = month, `8`)
tw_subset |>
  bind_cols(tw_lda_fitted[["posterior"]]) |>
  roc_curve(truth = month, `8`) |> # 8月への判別を陽性とする
  autoplot() +
  labs(title = paste("Linear Discriminant : AUC =", signif(foo[3], digits = 3)))

#| fig-cap: "2次判別のROC曲線"
#' 2次判別関数のROC曲線
bar <- tw_subset |>
  bind_cols(tw_qda_fitted[["posterior"]]) |>
  roc_auc(truth = month, `8`)
tw_subset |>
  bind_cols(tw_qda_fitted[["posterior"]]) |>
  roc_curve(truth = month, `8`) |> # 8月への判別を陽性とする
  autoplot() +
  labs(title = paste("Quadratic Discriminant : AUC =", signif(bar[3], digits = 3)))

#| include: false
#' Wine Quality Data Set を用いた判別分析
wq_data <-
  read_delim("https://archive.ics.uci.edu/ml/machine-learning-databases/wine-quality/winequality-red.csv",
             delim = ";") |>
  mutate(grade = factor(case_when( # quality を A,B,C,D に割り当てる
           quality >= 7 ~ "A",
           quality >= 6 ~ "B",
           quality >= 5 ~ "C",
           .default = "D"
         )))
#' データを分割する
set.seed(987987) # 適宜シード値は設定する
wq_split <- initial_split(wq_data, prop = 0.8,
                          strata = grade)
#' 判別関数を作成 (gradeのもとになっているqualityは除く)
wq_formula <- grade ~ . - quality
wq_lda <- lda(formula = wq_formula, data = training(wq_split))
wq_qda <- qda(formula = wq_formula, data = training(wq_split))

#' データの表示
wq_data |> View()

#| fig-cap: "訓練誤差"
wq_lda_train_cm <- training(wq_split) |>
  bind_cols(fitted = predict(wq_lda)[["class"]]) |>
  conf_mat(truth = grade, estimate = fitted)
#' summary(wq_lda_train_cm) # 線形判別の評価
autoplot(wq_lda_train_cm, type = "heatmap") +
  labs(title = paste("LDA (training data) : acc =",
                     signif(summary(wq_lda_train_cm)[1,3], digits = 3)))

#| fig-cap: "予測誤差"
wq_lda_test_cm <- testing(wq_split) |>
  bind_cols(fitted = predict(wq_lda,
                             newdata = testing(wq_split))[["class"]]) |>
  conf_mat(truth = grade, estimate = fitted)
#' summary(wq_lda_test_cm) # 線形判別の評価
autoplot(wq_lda_test_cm, type = "heatmap") +
  labs(title = paste("LDA (test data) : acc =",
                     signif(summary(wq_lda_test_cm)[1,3], digits = 3)))

#| fig-cap: "訓練誤差"
wq_qda_train_cm <- training(wq_split) |>
  bind_cols(fitted = predict(wq_qda)[["class"]]) |>
  conf_mat(truth = grade, estimate = fitted)
#' summary(wq_qda_train_cm) # 2次判別の評価
autoplot(wq_qda_train_cm, type = "heatmap") +
  labs(title = paste("QDA (training data) : acc =",
                     signif(summary(wq_qda_train_cm)[1,3], digits = 3)))

#| fig-cap: "予測誤差"
wq_qda_test_cm <- testing(wq_split) |>
  bind_cols(fitted = predict(wq_qda,
                             newdata = testing(wq_split))[["class"]]) |>
  conf_mat(truth = grade, estimate = fitted)
#' summary(wq_qda_test_cm) # 2次判別の評価
autoplot(wq_qda_test_cm, type = "heatmap") +
  labs(title = paste("QDA (test data) : acc =",
                     signif(summary(wq_qda_test_cm)[1,3], digits = 3)))

#| fig-cap: "線形判別"
wq_lda_loo <- lda(formula = wq_formula, data = training(wq_split),
                  CV = TRUE)
wq_lda_loo_cm <- training(wq_split) |> # LOO CV 予測誤差による評価
  bind_cols(fitted = wq_lda_loo[["class"]]) |>
  conf_mat(truth = grade, estimate = fitted)
wq_lda_loo_cm |> autoplot(type = "heatmap") +
  labs(title = paste("LDA (loo cv error) : acc =",
                     signif(summary(wq_lda_loo_cm)[1,3], digits = 3)))
#' 線形判別の過学習は微小

#| fig-cap: "2次判別"
wq_qda_loo <- qda(formula = wq_formula, data = training(wq_split),
                  CV = TRUE)
wq_qda_loo_cm <- training(wq_split) |> # LOO CV 予測誤差による評価
  bind_cols(fitted = wq_qda_loo[["class"]]) |>
  conf_mat(truth = grade, estimate = fitted)
wq_qda_loo_cm |> autoplot(type = "heatmap") +
  labs(title = paste("QDA (loo cv error) : acc =",
                     signif(summary(wq_qda_loo_cm)[1,3], digits = 3)))
#' 2次判別は若干過学習している
