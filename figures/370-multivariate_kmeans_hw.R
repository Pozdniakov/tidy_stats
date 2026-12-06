# Генератор картинки для 370-multivariate: алгоритм Хартигана-Вонга по шагам
# Четыре панели: случайные начальные центры, начальное разбиение, проверка одной
# точки (переносить или нет) и итог. Данные: пингвины, две стандартизованные
# колонки (длина и глубина клюва), три кластера.
#
# Алгоритм переписан на R с исходника kmns.f из пакета stats, чтобы записать
# каждый перенос; результат сверяется с kmeans() ниже.
#
# Результат: images/370-multivariate_kmeans_hw.png
# Запускать из корня репозитория книги: Rscript figures/370-multivariate_kmeans_hw.R

library(tidyverse)
library(ggtext)     # geom_richtext(): подписи на белой подложке
library(patchwork)  # сборка четырех панелей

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

out <- "images/370-multivariate_kmeans_hw.png"

# ── Данные ───────────────────────────────────────────────────────────────────
penguins <- palmerpenguins::penguins %>%
  drop_na()
xs <- penguins %>%
  select(bill_length_mm, bill_depth_mm) %>%
  scale()
k <- 3

# Те же три строки возьмет kmeans(xs, centers = 3) после set.seed(42)
set.seed(42)
start <- sample.int(nrow(xs), k)

# ── Алгоритм Хартигана-Вонга с журналом переносов ────────────────────────────
# Имена переменных как в kmns.f: ic1 - кластер точки, ic2 - запасной кластер,
# nc - размеры кластеров, an1 = n / (n - 1), an2 = n / (n + 1),
# live, ncp, itran - учет того, какие кластеры недавно менялись
hw_trace <- function(a, cen, iter.max = 10L) {
  m <- nrow(a); n <- ncol(a); k <- nrow(cen)
  big <- 1e30
  dist2 <- function(i, l) {
    s <- 0
    for (j in seq_len(n)) s <- s + (a[i, j] - cen[l, j])^2
    s
  }

  # Для каждой точки находим ближайший центр (ic1) и второй по близости (ic2)
  ic1 <- integer(m); ic2 <- integer(m)
  for (i in seq_len(m)) {
    dt <- vapply(seq_len(k), function(l) dist2(i, l), numeric(1))
    ord <- order(dt)
    ic1[i] <- ord[1]; ic2[i] <- ord[2]
  }
  cluster_init <- ic1

  # Центры переезжают в средние своих точек
  nc <- tabulate(ic1, k)
  for (l in seq_len(k)) cen[l, ] <- colMeans(a[ic1 == l, , drop = FALSE])
  an1 <- ifelse(nc > 1, nc / (nc - 1), big)
  an2 <- nc / (nc + 1)
  centers_start <- cen

  itran <- rep(1L, k); ncp <- rep(-1L, k); live <- integer(k)
  d <- numeric(m)
  moves <- list()

  # Перенос точки i из кластера l1 в кластер l2: оба центра пересчитываются сразу
  transfer <- function(i, l1, l2, r1, r2, stage, pass) {
    al1 <- nc[l1]; alw <- al1 - 1
    al2 <- nc[l2]; alt <- al2 + 1
    cen[l1, ] <<- (cen[l1, ] * al1 - a[i, ]) / alw
    cen[l2, ] <<- (cen[l2, ] * al2 + a[i, ]) / alt
    nc[l1] <<- nc[l1] - 1L
    nc[l2] <<- nc[l2] + 1L
    an2[l1] <<- alw / al1
    an1[l1] <<- if (alw > 1) alw / (alw - 1) else big
    an1[l2] <<- alt / al2
    an2[l2] <<- alt / (alt + 1)
    ic1[i] <<- l2
    ic2[i] <<- l1
    moves[[length(moves) + 1L]] <<- list(i = i, from = l1, to = l2, r1 = r1, r2 = r2,
                                          stage = stage, pass = pass, centers = cen)
  }

  indx <- 0L   # сколько проверок подряд обошлось без переноса
  for (pass in seq_len(iter.max)) {
    # Этап оптимальных переносов (OPTRA): один проход по всем точкам
    live[itran == 1L] <- m + 1L
    for (i in seq_len(m)) {
      indx <- indx + 1L
      l1 <- ic1[i]; l2 <- ic2[i]; ll <- l2
      if (nc[l1] != 1L) {
        # r1: на столько уменьшится сумма квадратов кластера l1, если точку убрать
        d[i] <- dist2(i, l1) * an1[l1]
        # r2: на столько вырастет сумма квадратов другого кластера, если точку добавить
        r2 <- dist2(i, l2) * an2[l2]
        for (l in seq_len(k)) {
          if ((i >= live[l1] && i >= live[l]) || l == l1 || l == ll) next
          dc <- dist2(i, l)
          if (dc >= r2 / an2[l]) next
          r2 <- dc * an2[l]
          l2 <- l
        }
        if (r2 >= d[i]) {
          ic2[i] <- l2
        } else {
          indx <- 0L
          live[c(l1, l2)] <- m + i
          ncp[c(l1, l2)] <- i
          transfer(i, l1, l2, d[i], r2, "optra", pass)
        }
      }
      if (indx == m) break
    }
    if (indx == m) break   # за целый проход ни одного переноса: конец
    itran[] <- 0L
    live <- live - m

    # Этап быстрых переносов (QTRAN): только между кластером точки и запасным
    icoun <- 0L; istep <- 0L
    repeat {
      for (i in seq_len(m)) {
        icoun <- icoun + 1L
        istep <- istep + 1L
        l1 <- ic1[i]; l2 <- ic2[i]
        if (nc[l1] != 1L) {
          if (istep <= ncp[l1]) d[i] <- dist2(i, l1) * an1[l1]
          if (istep < ncp[l1] || istep < ncp[l2]) {
            dd <- dist2(i, l2)
            if (dd < d[i] / an2[l2]) {
              icoun <- 0L; indx <- 0L
              itran[c(l1, l2)] <- 1L
              ncp[c(l1, l2)] <- istep + m
              transfer(i, l1, l2, d[i], dd * an2[l2], "qtran", pass)
            }
          }
        }
        if (icoun == m) break
      }
      if (icoun == m) break
    }
    if (k == 2L) break
    ncp[] <- 0L
  }

  list(cluster = ic1, centers = cen, iter = pass,
       cluster_init = cluster_init, centers_start = centers_start, moves = moves)
}

hw <- hw_trace(xs, xs[start, ])

# Сверка: kmeans() с тем же зерном дает то же разбиение за то же число итераций
set.seed(42)
km <- kmeans(xs, centers = k)
stopifnot(identical(unname(km$cluster), hw$cluster), km$iter == hw$iter)

# ── Состояния для четырех панелей ────────────────────────────────────────────
wss <- function(cl) sum((xs - apply(xs, 2, function(v) ave(v, cl)))^2)  # сумма квадратов
moves <- hw$moves
example <- 2                                   # какой по счету перенос показываем крупно
ex <- moves[[example]]

cl_before_ex <- hw$cluster_init                # разбиение перед показанным переносом
for (mv in moves[seq_len(example - 1)]) cl_before_ex[mv$i] <- mv$to
cen_before_ex <- if (example == 1) hw$centers_start else moves[[example - 1]]$centers
changed <- which(hw$cluster != hw$cluster_init)   # точки, сменившие кластер в итоге

pts <- tibble(x = xs[, 1], y = xs[, 2])
as_centers <- function(mat) tibble(x = mat[, 1], y = mat[, 2], cl = factor(seq_len(k)))

# ── Цвета и знаки ────────────────────────────────────────────────────────────
pal <- c("#257de0", "#f47230", "#00b894")     # кластеры 1, 2, 3; тройка проверена на различимость
shp <- c(21, 24, 22)                           # круг, треугольник, квадрат: запасной канал к цвету
ink <- "#191919"; ink2 <- "#666666"; grid_col <- "#e7e7e7"; mute <- "#bdbdbd"
tint <- function(col, f = 0.6) {               # цвет, разбавленный белым
  v <- col2rgb(col) / 255
  rgb(t(v + (1 - v) * f))
}

# ── Общие части панелей ──────────────────────────────────────────────────────
mm <- list(                                    # засечки в миллиметрах на стандартизованных осях
  x = c(35, 40, 45, 50, 55), y = c(14, 16, 18, 20)
)
z <- function(v, col) (v - attr(xs, "scaled:center")[col]) / attr(xs, "scaled:scale")[col]
lab_x <- "Длина клюва, мм"; lab_y <- "Глубина клюва, мм"   # подписываем только левые и нижние панели

base <- function(title, subtitle, xlab = NULL, ylab = NULL) {
  list(
    scale_x_continuous(breaks = z(mm$x, 1), labels = mm$x, limits = range(xs[, 1]) + c(-0.15, 0.15)),
    scale_y_continuous(breaks = z(mm$y, 2), labels = mm$y, limits = range(xs[, 2]) + c(-0.15, 0.15)),
    scale_fill_manual(values = pal, name = "Кластер", drop = FALSE),
    scale_shape_manual(values = shp, name = "Кластер", drop = FALSE),
    guides(fill = guide_legend(override.aes = list(size = 3.2, stroke = 0.4))),
    coord_equal(),
    labs(title = title, subtitle = subtitle, x = xlab, y = ylab),
    theme_minimal(base_size = 12, base_family = fam),
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = grid_col, linewidth = 0.3),
      axis.text = element_text(colour = ink2, size = 9),
      axis.title = element_text(colour = ink2, size = 10),
      plot.title = element_text(face = "bold", size = 12, colour = ink, margin = margin(b = 3)),
      plot.subtitle = element_text(size = 9.5, colour = ink2, lineheight = 1.15, margin = margin(b = 6)),
      plot.title.position = "plot"
    )
  )
}

# Точки, раскрашенные по кластерам
cluster_points <- function(cl, faded = FALSE, legend = FALSE) {
  d <- pts %>% mutate(cl = factor(cl, levels = seq_len(k)))
  if (faded) {
    geom_point(data = d, aes(x, y, shape = cl, fill = I(tint(pal)[cl])),
               colour = "white", size = 1.9, stroke = 0.25, show.legend = FALSE)
  } else {
    geom_point(data = d, aes(x, y, shape = cl, fill = cl),
               colour = "white", size = 1.9, stroke = 0.25, show.legend = legend)
  }
}

# Центры: крупные кружки с номером кластера
center_marks <- function(mat) {
  d <- as_centers(mat)
  list(
    geom_point(data = d, aes(x, y, fill = cl), shape = 21, colour = "white",
               size = 6.4, stroke = 1.1, show.legend = FALSE),
    geom_text(data = d, aes(x, y, label = cl), colour = "white", fontface = "bold",
              size = 3.5, family = fam)
  )
}

# Отрезок от точки from до центра to, не доходящий до кружка центра
shorten <- function(from, to, gap = 0.19) {
  v <- to - from
  len <- sqrt(sum(v^2))
  from + v * (len - gap) / len
}

# ── Панель 1: случайные начальные центры ─────────────────────────────────────
p1 <- ggplot() +
  geom_point(data = pts, aes(x, y), shape = 21, fill = mute, colour = "white",
             size = 1.9, stroke = 0.25) +
  center_marks(xs[start, ]) +
  base("1. Три случайные точки — начальные центры",
       "Номер в кружке — номер кластера.\nОстальные точки пока ничьи",
       ylab = lab_y)

# ── Панель 2: начальное разбиение ────────────────────────────────────────────
arrows <- map_dfr(seq_len(k), function(l) {
  end <- shorten(xs[start[l], ], hw$centers_start[l, ])
  tibble(x = xs[start[l], 1], y = xs[start[l], 2], xend = end[1], yend = end[2])
})
p2 <- ggplot() +
  cluster_points(hw$cluster_init) +
  geom_segment(data = arrows, aes(x = x, y = y, xend = xend, yend = yend),
               colour = ink, linewidth = 0.45,
               arrow = arrow(length = unit(4.5, "pt"), type = "closed")) +
  geom_point(data = arrows, aes(x, y), shape = 21, fill = "white", colour = ink,
             size = 2.2, stroke = 0.7) +
  center_marks(hw$centers_start) +
  base("2. Каждая точка идет к ближайшему центру",
       sprintf("Центры переезжают в средние своих точек (стрелки).\nСумма квадратов расстояний до центров: %.1f",
               wss(hw$cluster_init)))

# ── Панель 3: проверка одной точки ───────────────────────────────────────────
pt <- xs[ex$i, ]
segs <- bind_rows(
  tibble(l = ex$from, label = sprintf("−%.2f", ex$r1)),
  tibble(l = ex$to,   label = sprintf("+%.2f", ex$r2))
) %>%
  mutate(x = pt[1], y = pt[2],
         xend = map_dbl(l, ~ shorten(pt, cen_before_ex[.x, ])[1]),
         yend = map_dbl(l, ~ shorten(pt, cen_before_ex[.x, ])[2]),
         xc = cen_before_ex[l, 1] + 0.28 * sign(cen_before_ex[l, 1] - x),   # подпись над центром,
         yc = cen_before_ex[l, 2] + 0.38)                                    # со сдвигом от точки
p3 <- ggplot() +
  cluster_points(cl_before_ex, faded = TRUE) +
  geom_segment(data = segs, aes(x = x, y = y, xend = xend, yend = yend),
               colour = ink, linewidth = 0.45) +
  center_marks(cen_before_ex) +
  geom_point(data = tibble(x = pt[1], y = pt[2], cl = factor(ex$from, levels = seq_len(k))),
             aes(x, y, shape = cl, fill = cl), colour = ink, size = 3.4, stroke = 0.9,
             show.legend = FALSE) +
  geom_richtext(data = segs, aes(xc, yc, label = label), family = fam, size = 3.3,
                fontface = "bold", colour = ink, fill = "white", label.colour = NA,
                label.padding = unit(c(1.5, 2.5, 1.5, 2.5), "pt")) +
  base("3. Точки проверяются по одной",
       sprintf(paste0("Обведенная точка уйдет из кластера %d в кластер %d:\n",
                      "сумма квадратов кластера %d уменьшится на %.2f,\n",
                      "кластера %d вырастет на %.2f. Выгодно — переносим"),
               ex$from, ex$to, ex$from, ex$r1, ex$to, ex$r2),
       xlab = lab_x, ylab = lab_y)

# ── Панель 4: итог ───────────────────────────────────────────────────────────
p4 <- ggplot() +
  cluster_points(hw$cluster, legend = TRUE) +
  geom_point(data = pts[changed, ] %>% mutate(cl = factor(hw$cluster[changed], levels = seq_len(k))),
             aes(x, y, shape = cl, fill = cl), colour = ink, size = 2.8, stroke = 0.8,
             show.legend = FALSE) +
  center_marks(hw$centers) +
  base("4. Больше переносить нечего — конец",
       sprintf(paste0("После каждого переноса два центра пересчитываются.\n",
                      "В итоге кластер сменили %d точек (обведены),\n",
                      "сумма квадратов расстояний до центров: %.1f"),
               length(changed), wss(hw$cluster)),
       xlab = lab_x)

# ── Сборка ───────────────────────────────────────────────────────────────────
p <- wrap_plots(p1, p2, p3, p4, ncol = 2) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "k-means: алгоритм Хартигана-Вонга по шагам",
    theme = theme(plot.title = element_text(family = fam, face = "bold", size = 14, colour = ink,
                                            margin = margin(b = 8)))
  ) &
  theme(legend.position = "bottom",
        legend.title = element_text(size = 10, colour = ink2),
        legend.text = element_text(size = 10, colour = ink2),
        legend.margin = margin(t = 0))

ggsave(out, p, width = 8.4, height = 9.1, dpi = 300, device = ragg::agg_png)

# Предпросмотр в панели Plots (требует AGG-бэкенда, см. блок "Шрифт" выше)
if (interactive()) print(p)
