devtools::load_all(".", quiet = TRUE)
library(ggplot2)
library(patchwork)

## Use R's built-in iris dataset - real data published by
## Fisher RA (1936). Annals of Eugenics 7:179-188.
real <- iris[, c("Sepal.Length", "Sepal.Width", "Petal.Length",
                  "Petal.Width", "Species")]

syn_obj <- synthesize(real, method = "parametric", seed = 2024)
val <- validate_synthetic(syn_obj)
syn <- syn_obj$synthetic

cat("Validation:\n"); print(val)

od <- "man/figures"

## Okabe-Ito colour-blind-safe palette, applied by position: real data
## blue (5), synthetic data vermilion (6), neutral marks black (8)
okabe_ito <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
               "#0072B2", "#D55E00", "#CC79A7", "#000000")
pub_family <- function() {
    families <- systemfonts::system_fonts()$family
    for (f in c("Helvetica", "Arial")) if (f %in% families) return(f)
    "sans"
}
## Every text element at 7 pt or more at the printed width of 180 mm
theme_pub <- function(base = 7) {
    theme_minimal(base_size = base, base_family = pub_family()) +
        theme(text = element_text(colour = "black"),
              axis.text = element_text(size = base, colour = "grey15"),
              axis.title = element_text(size = base + 0.5),
              panel.grid.minor = element_blank(),
              panel.grid.major = element_line(linewidth = 0.25, colour = "grey90"),
              axis.line = element_line(linewidth = 0.35, colour = "grey30"),
              axis.ticks = element_line(linewidth = 0.3, colour = "grey30"),
              strip.text = element_text(size = base, face = "bold"),
              legend.text = element_text(size = base),
              legend.key.size = unit(3, "mm"),
              plot.tag = element_text(size = base + 2, face = "bold"))
}
## Panel letters follow the patchwork order at the end
fig_number_map <- c(a = "marginal densities", b = "pairwise correlations",
                    c = "nearest-neighbor distances")

num_cols <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
col_label <- c(Sepal.Length = "Sepal length", Sepal.Width = "Sepal width",
               Petal.Length = "Petal length", Petal.Width = "Petal width")
col_abbr <- c(Sepal.Length = "SL", Sepal.Width = "SW",
              Petal.Length = "PL", Petal.Width = "PW")

## ============================================================
## a: marginal densities, with the two-sample KS statistic of each column
## ============================================================
ks_d <- vapply(num_cols, function(col) {
    z <- sort(unique(c(real[[col]], syn[[col]])))
    max(abs(stats::ecdf(real[[col]])(z) - stats::ecdf(syn[[col]])(z)))
}, numeric(1))
cat(sprintf("KS statistic by column: %s; mean %.3f\n",
            paste(sprintf("%s %.3f", num_cols, ks_d), collapse = ", "),
            mean(ks_d)))

density_df <- do.call(rbind, lapply(num_cols, function(col) {
    data.frame(variable = col_label[[col]],
               value = c(real[[col]], syn[[col]]),
               source = rep(c("Real", "Synthetic"), c(nrow(real), nrow(syn))))
}))
density_df$variable <- factor(density_df$variable, levels = col_label[num_cols])
ks_df <- data.frame(variable = factor(col_label[num_cols], levels = col_label[num_cols]),
                    label = sprintf("KS = %.2f", ks_d))

## Density values carry no meaning of their own here, so the y axis keeps
## only its title; the KS statistic gives the size of each difference.
pa <- ggplot(mapping = aes(x = value)) +
    geom_density(data = density_df[density_df$source == "Real", ],
                 aes(fill = source), colour = NA, alpha = 0.35,
                 key_glyph = "rect", show.legend = c(fill = TRUE, colour = FALSE)) +
    geom_density(data = density_df[density_df$source == "Synthetic", ],
                 aes(colour = source), linewidth = 0.6, key_glyph = "path",
                 show.legend = c(fill = FALSE, colour = TRUE)) +
    geom_text(data = ks_df, aes(x = -Inf, y = Inf, label = label),
              hjust = -0.12, vjust = 1.5, size = 7 / .pt,
              family = pub_family()) +
    facet_wrap(~ variable, scales = "free", nrow = 1) +
    scale_fill_manual(values = okabe_ito[5], name = NULL) +
    scale_colour_manual(values = okabe_ito[6], name = NULL) +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 4)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.28))) +
    labs(x = "Measurement (cm)", y = "Density") +
    theme_pub() +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          axis.line.y = element_blank(), panel.grid.major.y = element_blank(),
          panel.spacing.x = unit(4, "mm"),
          legend.position = "top", legend.justification = "right",
          legend.key.width = unit(5, "mm"),
          legend.margin = margin(0, 0, -2, 0, "mm"))

## ============================================================
## b: correlation of each pair of columns, real against synthetic
## ============================================================
cor_real <- cor(real[, num_cols])
cor_syn <- cor(syn[, num_cols])
pairs <- which(lower.tri(cor_real), arr.ind = TRUE)
cor_df <- data.frame(
    real_cor = cor_real[pairs],
    syn_cor = cor_syn[pairs],
    pair = paste0(col_abbr[num_cols[pairs[, 2]]], "\u2013", col_abbr[num_cols[pairs[, 1]]]))
frob <- sqrt(sum((cor_real - cor_syn)^2)) / length(cor_real)
cat(sprintf("Frobenius diff: %.4f; largest pair difference %.3f\n",
            frob, max(abs(cor_df$real_cor - cor_df$syn_cor))))

pb <- ggplot(cor_df, aes(x = real_cor, y = syn_cor)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                colour = "grey55", linewidth = 0.3) +
    geom_point(size = 1.6, colour = okabe_ito[8]) +
    ggrepel::geom_text_repel(aes(label = pair), size = 7 / .pt,
        family = pub_family(), seed = 1, box.padding = 0.45,
        point.padding = 0.25, min.segment.length = 0, segment.size = 0.2) +
    annotate("text", x = 1, y = -0.5, hjust = 1, vjust = 0, size = 7 / .pt,
             family = pub_family(), lineheight = 1.1,
             label = sprintf("Frobenius\ndiff = %.4f", frob)) +
    coord_equal(xlim = c(-0.5, 1), ylim = c(-0.5, 1)) +
    scale_x_continuous(labels = scales::label_number(style_negative = "minus")) +
    scale_y_continuous(labels = scales::label_number(style_negative = "minus")) +
    labs(x = "Real correlation", y = "Synthetic correlation") +
    theme_pub()

## ============================================================
## c: nearest-neighbor distances, on the numeric columns scaled by the
## standard deviations of the real table, as validate_synthetic() measures
## them. With 150 records in each table its sample of 200 takes every
## record, so the ratio of the two medians is the one it reports.
## ============================================================
real_mat <- as.matrix(real[, num_cols])
syn_mat <- as.matrix(syn[, num_cols])
sds <- apply(real_mat, 2, sd)
real_sc <- scale(real_mat, center = TRUE, scale = sds)
syn_sc <- scale(syn_mat, center = colMeans(real_mat), scale = sds)
nearest <- function(v, ref) min(sqrt(colSums((t(ref) - v)^2)))
d_sr <- apply(syn_sc, 1, nearest, ref = real_sc)
d_rr <- vapply(seq_len(nrow(real_sc)), function(i) {
    nearest(real_sc[i, ], real_sc[-i, , drop = FALSE])
}, numeric(1))
nn_ratio <- median(d_sr) / median(d_rr)
privacy_ratio <- val$value[val$metric == "nn_distance_ratio"]
cat(sprintf("Nearest-neighbor ratio from all records %.4f; validate_synthetic() %.4f\n",
            nn_ratio, privacy_ratio))
stopifnot(isTRUE(all.equal(nn_ratio, privacy_ratio)))
cat(sprintf("Synthetic records at distance 0: %d; real records at distance 0: %d\n",
            sum(d_sr == 0), sum(d_rr == 0)))

nn_levels <- c("Real to the nearest other real record",
               "Synthetic to the nearest real record")
nn_df <- data.frame(distance = c(d_rr, d_sr),
                    pair = factor(rep(nn_levels, c(length(d_rr), length(d_sr))),
                                  levels = nn_levels))
med_df <- data.frame(pair = factor(nn_levels, levels = nn_levels),
                     median = c(median(d_rr), median(d_sr)))

pc <- ggplot(nn_df, aes(x = distance, colour = pair)) +
    geom_vline(data = med_df, aes(xintercept = median, colour = pair),
               linetype = "dashed", linewidth = 0.3, show.legend = FALSE) +
    stat_ecdf(geom = "step", linewidth = 0.6) +
    annotate("text", x = max(nn_df$distance), y = 0.42, hjust = 1,
             size = 7 / .pt, family = pub_family(),
             label = sprintf("Ratio of the medians = %.3f", nn_ratio)) +
    scale_colour_manual(values = okabe_ito[c(5, 6)], name = NULL) +
    scale_y_continuous(labels = scales::label_percent(),
                       expand = expansion(mult = c(0.01, 0.02))) +
    labs(x = "Nearest-neighbor distance (standardized units)",
         y = "Cumulative share of records") +
    theme_pub() +
    theme(legend.position = "inside", legend.position.inside = c(0.98, 0.04),
          legend.justification = c(1, 0),
          legend.background = element_rect(fill = "white", colour = NA))

fig1 <- pa / (pb | pc) +
    plot_layout(heights = c(1, 1.25)) +
    plot_annotation(tag_levels = "a")
## Drawn 150 mm wide and saved at 360 dpi, so the PNG keeps its pixel width
## while the text stays readable at the width a README is shown
ggsave(file.path(od, "fig1_synthetic_validation.png"),
       fig1, width = 150, height = 112, units = "mm",
       dpi = 360, bg = "white", device = ragg::agg_png)
cat("fig1 saved\n")
