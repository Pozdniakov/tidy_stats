# Генератор картинки для 370-multivariate: k-means по шагам, алгоритм Ллойда
# Шесть панелей: случайные начальные центры, затем два круга "точки идут к центрам,
# центры идут к точкам" и остановка. Это демонстрация, поэтому данных немного:
# случайная выборка пингвинов, две стандартизованные колонки (длина и глубина
# клюва), три кластера.
#
# Результат: images/370-multivariate_kmeans_lloyd.png
# Запускать из корня репозитория книги: Rscript figures/370-multivariate_kmeans_lloyd.R

library(tidyverse)
library(patchwork)  # сборка панелей

# ── Шрифт ────────────────────────────────────────────────────────────────────
# Golos Text — шрифт картинок книги. Если он не установлен в систему,
# регистрируем файлы напрямую из assets/ (см. figures/210-desc_stats_kurtosis_tails.R)
fam <- "Golos Text"
if (!fam %in% systemfonts::system_fonts()$family) {
  systemfonts::register_font(
    fam,
    plain = "assets/fonts/golos-text/golos-text-v7-cyrillic_latin-regular.ttf",
    bold  = "assets/fonts/golos-text/golos-text-v7-cyrillic_latin-700.ttf"
  )
}

out <- "images/370-multivariate_kmeans_lloyd.png"

# ── Данные ───────────────────────────────────────────────────────────────────
penguins <- palmerpenguins::penguins %>%
  drop_na()
n_demo <- 20   # сколько пингвинов берем для демонстрации
k <- 3

set.seed(42)
rows <- sample.int(nrow(penguins), n_demo)
xs <- penguins[rows, ] %>%
  select(bill_length_mm, bill_depth_mm) %>%
  scale() %>%
  unname()

# Те же три строки возьмет kmeans(xs, centers = 3) после set.seed(42)
set.seed(42)
start <- sample.int(n_demo, k)

# ── Алгоритм Ллойда с журналом ───────────────────────────────────────────────
nearest <- function(cen) {       # номер ближайшего центра для каждой точки
  d2 <- sapply(seq_len(k), function(l) colSums((t(xs) - cen[l, ])^2))
  max.col(-d2, ties.method = "first")
}
means <- function(cl) {          # центры как средние своих точек
  t(sapply(seq_len(k), function(l) colMeans(xs[cl == l, , drop = FALSE])))
}
wss <- function(cl, cen) sum((xs - cen[cl, ])^2)   # сумма квадратов расстояний до центров

rounds <- list()                 # состояние после каждого круга
cen <- xs[start, ]
cl <- rep(0L, n_demo)
repeat {
  new <- nearest(cen)            # точки идут к центрам
  if (all(new == cl)) break      # ни одна точка не сменила кластер: конец
  rounds[[length(rounds) + 1]] <- list(cl = new, changed = which(new != cl & cl != 0L),
                                       cen_before = cen, cen_after = means(new))
  cl <- new
  cen <- means(cl)               # центры идут к точкам
}

# Сверка: kmeans() с алгоритмом Ллойда и тем же зерном дает то же разбиение
set.seed(42)
km <- kmeans(xs, centers = k, algorithm = "Lloyd")
stopifnot(identical(km$cluster, cl), km$iter == length(rounds) + 1)
stopifnot(length(rounds) == 2)   # панели ниже рассчитаны на два круга с изменениями

# ── Цвета и знаки ────────────────────────────────────────────────────────────
pal <- c("#257de0", "#f47230", "#00b894")     # кластеры 1, 2, 3; тройка проверена на различимость
shp <- c(21, 24, 22)                           # круг, треугольник, квадрат: запасной канал к цвету
ink <- "#191919"; ink2 <- "#666666"; grid_col <- "#e7e7e7"; mute <- "#b5b5b5"

# ── Общие части панелей ──────────────────────────────────────────────────────
pts <- tibble(x = xs[, 1], y = xs[, 2])
lab_x <- "Длина клюва"; lab_y <- "Глубина клюва"   # подписываем только левые и нижние панели

base <- function(title, subtitle, xlab = NULL, ylab = NULL) {
  list(
    scale_x_continuous(limits = range(xs[, 1]) + c(-0.3, 0.3), breaks = -3:3),
    scale_y_continuous(limits = range(xs[, 2]) + c(-0.3, 0.3), breaks = -3:3),
    scale_fill_manual(values = pal, name = "Кластер", drop = FALSE),
    scale_shape_manual(values = shp, name = "Кластер", drop = FALSE),
    scale_colour_manual(values = pal, drop = FALSE, guide = "none"),
    guides(fill = guide_legend(override.aes = list(size = 3.2, stroke = 0.4))),
    coord_equal(),
    labs(title = title, subtitle = subtitle, x = xlab, y = ylab),
    theme_minimal(base_size = 11, base_family = fam),
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = grid_col, linewidth = 0.3),
      axis.text = element_blank(),
      axis.title = element_text(colour = ink2, size = 9),
      plot.title = element_text(face = "bold", size = 11, colour = ink, margin = margin(b = 3)),
      plot.subtitle = element_text(size = 8.8, colour = ink2, lineheight = 1.15, margin = margin(b = 5)),
      plot.title.position = "plot"
    )
  )
}

# Точки, раскрашенные по кластерам; changed - точки, сменившие кластер (обводим)
cluster_points <- function(cl, changed = integer(), legend = FALSE) {
  d <- pts %>% mutate(cl = factor(cl, levels = seq_len(k)))
  list(
    geom_point(data = d, aes(x, y, shape = cl, fill = cl),
               colour = "white", size = 2.7, stroke = 0.35, show.legend = legend),
    geom_point(data = d[changed, ], aes(x, y, shape = cl, fill = cl),
               colour = ink, size = 3.3, stroke = 0.9, show.legend = FALSE)
  )
}

# Центры: кружки с номером кластера
center_marks <- function(mat) {
  d <- tibble(x = mat[, 1], y = mat[, 2], cl = factor(seq_len(k)))
  list(
    geom_point(data = d, aes(x, y, fill = cl), shape = 21, colour = "white",
               size = 5.4, stroke = 1, show.legend = FALSE),
    geom_text(data = d, aes(x, y, label = cl), colour = "white", fontface = "bold",
              size = 3, family = fam)
  )
}

# Прежние места центров (кольца) и стрелки к новым; gap - радиус кружка центра в единицах осей
center_moves <- function(from, to, gap = 0.2) {
  d <- map_dfr(seq_len(k), function(l) {
    v <- to[l, ] - from[l, ]
    len <- sqrt(sum(v^2))
    if (len < 0.05) return(NULL)               # центр остался на месте
    end <- from[l, ] + v * max(len - gap, 0) / len
    tibble(x = from[l, 1], y = from[l, 2], xend = end[1], yend = end[2],
           cl = factor(l, levels = seq_len(k)),
           arrow = len > gap + 0.12)           # при коротком сдвиге стрелку не видно под кружком
  })
  if (nrow(d) == 0) return(NULL)
  list(
    geom_point(data = d, aes(x, y, colour = cl), shape = 21, fill = NA,
               size = 5.4, stroke = 0.9, show.legend = FALSE),
    geom_segment(data = filter(d, arrow), aes(x = x, y = y, xend = xend, yend = yend),
                 colour = ink, linewidth = 0.45,
                 arrow = arrow(length = unit(4, "pt"), type = "closed"))
  )
}

r1 <- rounds[[1]]; r2 <- rounds[[2]]
word_points <- function(n) {     # "1 точка", "2 точки", "5 точек"
  paste(n, if (n %% 10 == 1 && n %% 100 != 11) "точка" else
    if (n %% 10 %in% 2:4 && !n %% 100 %in% 12:14) "точки" else "точек")
}

# ── Панель 1: случайные начальные центры ─────────────────────────────────────
p1 <- ggplot() +
  geom_point(data = pts, aes(x, y), shape = 21, fill = mute, colour = "white",
             size = 2.7, stroke = 0.35) +
  center_marks(r1$cen_before) +
  base("1. Случайные центры",
       "Три случайные точки становятся\nцентрами кластеров 1, 2 и 3",
       ylab = lab_y)

# ── Панель 2: точки идут к центрам ───────────────────────────────────────────
p2 <- ggplot() +
  cluster_points(r1$cl) +
  center_marks(r1$cen_before) +
  base("2. Точки идут к центрам",
       sprintf("Каждая точка — в кластер ближайшего\nцентра. Сумма квадратов: %.1f",
               wss(r1$cl, r1$cen_before)))

# ── Панель 3: центры идут к точкам ───────────────────────────────────────────
p3 <- ggplot() +
  cluster_points(r1$cl) +
  center_moves(r1$cen_before, r1$cen_after) +
  center_marks(r1$cen_after) +
  base("3. Центры идут к точкам",
       sprintf("Каждый центр — в среднее своих\nточек. Сумма квадратов: %.1f",
               wss(r1$cl, r1$cen_after)))

# ── Панель 4: снова точки идут к центрам ─────────────────────────────────────
p4 <- ggplot() +
  cluster_points(r2$cl, changed = r2$changed) +
  center_marks(r2$cen_before) +
  base("4. Снова точки идут к центрам",
       sprintf("Теперь %s (обведены) ближе\nк другому центру. Сумма квадратов: %.1f",
               word_points(length(r2$changed)), wss(r2$cl, r2$cen_before)),
       xlab = lab_x, ylab = lab_y)

# ── Панель 5: снова центры идут к точкам ─────────────────────────────────────
p5 <- ggplot() +
  cluster_points(r2$cl) +
  center_moves(r2$cen_before, r2$cen_after) +
  center_marks(r2$cen_after) +
  base("5. Снова центры идут к точкам",
       sprintf("Центры опять переезжают в средние.\nСумма квадратов: %.1f",
               wss(r2$cl, r2$cen_after)),
       xlab = lab_x)

# ── Панель 6: остановка ──────────────────────────────────────────────────────
p6 <- ggplot() +
  cluster_points(cl, legend = TRUE) +
  center_marks(cen) +
  base("6. Ничего не меняется — конец",
       "Все точки уже у ближайших центров,\nпереезжать некому",
       xlab = lab_x)

# ── Сборка ───────────────────────────────────────────────────────────────────
p <- wrap_plots(p1, p2, p3, p4, p5, p6, ncol = 3) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "k-means по шагам: алгоритм Ллойда",
    theme = theme(plot.title = element_text(family = fam, face = "bold", size = 14, colour = ink,
                                            margin = margin(b = 8)))
  ) &
  theme(legend.position = "bottom",
        legend.title = element_text(size = 9.5, colour = ink2),
        legend.text = element_text(size = 9.5, colour = ink2),
        legend.margin = margin(t = 0))

ggsave(out, p, width = 8.4, height = 7.6, dpi = 300, device = ragg::agg_png)

# Предпросмотр в панели Plots (требует AGG-бэкенда, см. блок "Шрифт" выше)
if (interactive()) print(p)
