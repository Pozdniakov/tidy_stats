# Генератор картинки для 370-multivariate: алгоритм Хартигана-Вонга, перенос точек по одной
# Три панели: три переноса подряд, после каждого сразу пересчитываются два центра.
# Данные и начальные центры те же, что на картинке про алгоритм Ллойда
# (figures/370-multivariate_kmeans_lloyd.R): 20 случайных пингвинов, две
# стандартизованные колонки (длина и глубина клюва), три кластера.
#
# Алгоритм переписан на R с исходника kmns.f из пакета stats, чтобы записать
# каждый перенос; результат сверяется с kmeans() ниже.
#
# Результат: images/370-multivariate_kmeans_hw.png
# Запускать из корня репозитория книги: Rscript figures/370-multivariate_kmeans_hw.R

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

out <- "images/370-multivariate_kmeans_hw.png"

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
moves <- hw$moves

# Сверка: kmeans() с тем же зерном дает то же разбиение за то же число итераций
set.seed(42)
km <- kmeans(xs, centers = k)
stopifnot(identical(km$cluster, hw$cluster), km$iter == hw$iter)
# Алгоритм Ллойда из тех же центров приходит к тому же разбиению (об этом подпись третьей панели)
stopifnot(identical(kmeans(xs, centers = xs[start, ], algorithm = "Lloyd")$cluster, hw$cluster))
stopifnot(length(moves) == 3)    # панели ниже рассчитаны на три переноса

# ── Цвета и знаки ────────────────────────────────────────────────────────────
pal <- c("#257de0", "#f47230", "#00b894")     # кластеры 1, 2, 3; тройка проверена на различимость
shp <- c(21, 24, 22)                           # круг, треугольник, квадрат: запасной канал к цвету
ink <- "#191919"; ink2 <- "#666666"; grid_col <- "#e7e7e7"

# ── Общие части панелей ──────────────────────────────────────────────────────
pts <- tibble(x = xs[, 1], y = xs[, 2])
lab_x <- "Длина клюва"; lab_y <- "Глубина клюва"
wss <- function(cl) sum((xs - apply(xs, 2, function(v) ave(v, cl)))^2)   # сумма квадратов расстояний до центров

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

# Точки, раскрашенные по кластерам; moved - перенесенная точка (обводим)
cluster_points <- function(cl, moved, legend = FALSE) {
  d <- pts %>% mutate(cl = factor(cl, levels = seq_len(k)))
  list(
    geom_point(data = d, aes(x, y, shape = cl, fill = cl),
               colour = "white", size = 2.7, stroke = 0.35, show.legend = legend),
    geom_point(data = d[moved, ], aes(x, y, shape = cl, fill = cl),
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

# ── Три панели: состояние после каждого переноса ─────────────────────────────
titles <- c("1. Первый перенос", "2. Второй перенос", "3. Третий перенос — и конец")
cl <- hw$cluster_init
panels <- map(seq_along(moves), function(s) {
  mv <- moves[[s]]
  cl[mv$i] <<- mv$to
  cen_before <- if (s == 1) hw$centers_start else moves[[s - 1]]$centers
  last <- s == length(moves)
  ggplot() +
    cluster_points(cl, moved = mv$i, legend = last) +
    center_moves(cen_before, mv$centers) +
    center_marks(mv$centers) +
    base(titles[s],
         sprintf("Кластер %d: −%.2f, кластер %d: +%.2f.\nСумма квадратов: %.1f%s",
                 mv$from, mv$r1, mv$to, mv$r2, wss(cl), if (last) ", как у Ллойда" else ""),
         xlab = lab_x, ylab = if (s == 1) lab_y)
})

# ── Сборка ───────────────────────────────────────────────────────────────────
p <- wrap_plots(panels, ncol = 3) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Алгоритм Хартигана-Вонга: точки переносятся по одной",
    subtitle = paste(
      "Начало как у алгоритма Ллойда: случайные центры, точки идут к центрам, центры идут к точкам.",
      sprintf("Сумма квадратов в этот момент: %.1f. Дальше точки проверяются по одной: точку (обведена) переносят", wss(hw$cluster_init)),
      "в другой кластер, если сумма квадратов ее кластера уменьшится сильнее, чем вырастет у нового.",
      "Центры двух кластеров пересчитываются сразу после переноса (кольца — их прежние места).",
      sep = "\n"),
    theme = theme(plot.title = element_text(family = fam, face = "bold", size = 14, colour = ink,
                                            margin = margin(b = 6)),
                  plot.subtitle = element_text(family = fam, size = 9.5, colour = ink2, lineheight = 1.2,
                                               margin = margin(b = 10)))
  ) &
  theme(legend.position = "bottom",
        legend.title = element_text(size = 9.5, colour = ink2),
        legend.text = element_text(size = 9.5, colour = ink2),
        legend.margin = margin(t = 0))

ggsave(out, p, width = 8.4, height = 5, dpi = 300, device = ragg::agg_png)

# Предпросмотр в панели Plots (требует AGG-бэкенда, см. блок "Шрифт" выше)
if (interactive()) print(p)
