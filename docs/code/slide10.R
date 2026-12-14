### 第10講 資料

### 第10講 資料

#| include: false
#' @exercise 実データによるクラスタ分析の例
#' 以下の例で用いる分析のための関数の詳細は今回・次回で解説
#' データの読み込み
js_data <-
  read_csv("data/japan_social_jp.csv",
           col_types = list(地方区分 = col_factor()))

js_data |> View() # 左上ペインに表として表示

#| fig-width: 6.4
#' データの視覚化
js_data |> # 散布図．いくつかの変数は相関強いことがわかる
  ggpairs(columns = 3:7,
          legend = c(2,1), # 2行1列のグラフから凡例を作成
          upper = list(continuous = wrap("cor", size = 3.5)),
          diag = list(continuous = wrap("densityDiag", alpha = .5),
                      mapping = aes(colour = 地方区分)),
          lower = list(continuous = wrap("points", alpha = .5),
                       mapping = aes(colour = 地方区分))) +
  theme(strip.text = element_text(size = 8),
        axis.text = element_text(size = 5))

#| fig-width: 7
js_data |> 
  column_to_rownames(var = "都道府県名") |> 
  dplyr::select(where(is.double)) |> 
  pam(1) |> # クラスタリングしない
  autoplot(data = js_data,
           asp = 1,
           colour = "地方区分",
           label = TRUE,
           label.repel = TRUE,
           label.show.legend = FALSE) 

#| fig-width: 7
#' クラスタ分析
js_data |> 
  column_to_rownames(var = "都道府県名") |> 
  dplyr::select(where(is.double)) |> 
  pam(6) |>
  autoplot(asp = 1,
           frame = TRUE,
           frame.type = "convex",
           label = TRUE,
           label.repel = TRUE,
           label.show.legend = FALSE)

#| include: false
js_kanto <-
  js_data |>
  slice(8:14) |>
  dplyr::select(-地方区分)

js_kanto |> View() # 左上ペインに表として表示

#| fig-width: 6
#' 階層的クラスタリングの実行:
js_hclust <-
  js_data |>
  dplyr::select(-地方区分) |>
  column_to_rownames(var = "都道府県名") |>
  agnes(stand = TRUE)
js_hclust |>
  as.dendrogram() |>
  ggdendrogram(rotate = FALSE, theme_dendro = FALSE) +
  labs(title = "Euclid 距離 + 群平均法",
       x = "県名", y = "距離") +
  theme(axis.text.x = element_text(size = 9))

#| fig-width: 6
k <- 5 # 分割数を指定
js_clust <- cutree(js_hclust, k = k)  # クラスタを作成
js_dendr <- dendro_data(js_hclust, type="rectangle") # ggplot用に変換
js_rect <- left_join(label(js_dendr),
                     tibble(label = js_data[["都道府県名"]],
                            cluster = js_clust)) |>
  group_by(cluster) |>
  summarize(xmin = min(x)-0.3, xmax = max(x)+0.3)
js_ymax <- mean(sort(js_hclust$height, decreasing = TRUE)[k-0:1])
js_hclust |>
  as.dendrogram() |>
  ggdendrogram(rotate = FALSE, theme_dendro = FALSE) +
  labs(title = "クラスタの分割",
       x = "県名", y = "距離") +
  theme(axis.text.x = element_text(size = 9)) +
  geom_rect(data = js_rect,
            aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = js_ymax,
                fill = as_factor(cluster)),
            alpha = 0.3, show.legend = FALSE)
## segment(js_dendr) |>
##   ggplot() +
##   geom_segment(aes(x = x, y = y, xend = xend, yend = yend)) +
##   geom_text(data = label(js_dendr),
##             aes(x, y, label = label, hjust = 0, color = js_clust),
##             size = 3)

#| include: false
#' データの読み込み("omusubi.csv"を用いる)
om_data <- bind_cols(
  read_csv(file="data/omusubi.csv"),
  read_csv(file="data/prefecture.csv"))

#| fig-width: 6
#' 県別の人気比率:
om_data |>
  dplyr::select(ume:etc,jp) |>
  set_names(c("梅","鮭","昆布","鰹","明太子","鱈子","ツナ","その他","県名")) |>
  pivot_longer(-県名) |>
  mutate(県名 = fct_rev(as_factor(県名)),
         name = as_factor(name)) |> # ggplot(aes(x = 県名, y = value)) +
  ggplot(aes(y = 県名, x = value)) +
  geom_bar(aes(fill = name),
           stat = "identity",
           position = position_stack(reverse=TRUE)) +
  labs(title = "おむすびの具 県別人気アンケート (2009)",
       x = "人気比率", fill = "具材") +
  theme(legend.position = "top",
        axis.text.y = element_text(size = 9))

#| fig-width: 6
#' データの散布図:
om_data |>
  dplyr::select(ume:etc,jp,area_jp) |>
  set_names(c("梅","鮭","昆布","鰹","明太子","鱈子","ツナ","その他","県名","地方")) |>
  GGally::ggpairs(columns = 1:8,
                  upper = list(continuous = wrap("cor", size = 4.0)),
                  diag = list(continuous = "barDiag"),
                  lower = list(continuous = wrap("points", size = 0.5),
                               ## wrap("smooth", se = FALSE, size = 0.5),
                               mapping = aes(colour = 地方)))

#| fig-width: 6
#' 距離計算
om_data |>
  dplyr::select(ume:etc,jp) |>
  set_names(c("梅","鮭","昆布","鰹","明太子","鱈子","ツナ","その他","県名")) |>
  column_to_rownames(var = "県名") |>
  sqrt() |>
  daisy() |>
  agnes() |>
  as.dendrogram() |>
  ggdendrogram(rotate = TRUE, theme_dendro = FALSE) +
  labs(title = "おむすびの具人気アンケートによるクラスタ分析",
       x = "県名", y = "距離") +
  theme(axis.text.y = element_text(size = 9))
