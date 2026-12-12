source("r/01_cleaning.R")

dir.create("figures", showWarnings = FALSE)

# ==== helpers ====

skewness = function(x) mean((x - mean(x))^3) / sd(x)^3

# checks if the items measure the same thing
cronbach_alpha = function(items) {
    items = as.matrix(items)
    k = ncol(items)
    k / (k - 1) * (1 - sum(apply(items, 2, var)) / var(rowSums(items)))
}

describe = function(x, lo, hi) {
    tibble(
        n = length(x),
        mean = mean(x),
        median = median(x),
        sd = sd(x),
        q1 = quantile(x, 0.25),
        q3 = quantile(x, 0.75),
        min = min(x),
        max = max(x),
        skew = skewness(x),
        pct_floor = 100 * mean(x == lo),  # % at lowest possible score
        pct_ceiling = 100 * mean(x == hi)  # % at highest possible score
    )
}

# ==== summary statistics ====

summary_table = bind_rows(
    BDI = describe(mobile$bdi_Sum, 0, 63),  # BDI goes from 0 to 63
    STAI_State = describe(mobile$stai_SUM_State_Anxiety, 20, 80),  # each STAI half goes from 20 to 80
    STAI_Trait = describe(mobile$stai_SUM_Trait_Anxiety, 20, 80),
    .id = "scale"
)
summary_table |>
    mutate(across(where(is.double), \(x) round(x, 2))) |>
    as.data.frame() |>
    print()

# trait is the outcome in 04_anxiety.Rmd
# state is the robustness check
anxiety_levels = mobile |>
    select(
        trait = stai_Result_Level_Trait_Anxiety,
        state = stai_Result_Level_State_Anxiety
    ) |>
    pivot_longer(everything(), names_to = "scale", values_to = "level") |>
    count(scale, level = factor(level, levels = c("Low", "Moderate", "High"))) |>
    mutate(pct = 100 * n / sum(n), .by = scale)
print(anxiety_levels)

# count students close to a cutoff
# a few points would change their category
for (scale in c("Trait", "State")) {
    x = mobile[[paste0("stai_SUM_", scale, "_Anxiety")]]
    cat(sprintf(
        "%s within 3 points of low/moderate cutoff: %d\n%s within 3 points of moderate/high cutoff: %d\n",
        scale, sum(abs(x - 37.5) <= 3),
        scale, sum(abs(x - 44.5) <= 3)
    ))
}

cat(sprintf(
    "cronbach's alpha\n  state: %.2f\n  trait: %.2f\n",
    cronbach_alpha(select(mobile, num_range("stai_item_", 1:20))),
    cronbach_alpha(select(mobile, num_range("stai_item_", 21:40)))
))

# use spearman so we don't assume the scales share units
cat(sprintf(
    "spearman rho\n  BDI vs state: %.2f\n  BDI vs trait: %.2f\n  state vs trait: %.2f\n",
    cor(mobile$bdi_Sum, mobile$stai_SUM_State_Anxiety, method = "spearman"),
    cor(mobile$bdi_Sum, mobile$stai_SUM_Trait_Anxiety, method = "spearman"),
    cor(mobile$stai_SUM_State_Anxiety, mobile$stai_SUM_Trait_Anxiety, method = "spearman")
))

# ==== figures ====

level_colors = c(Low = "#4C9F70", Moderate = "#E0A030", High = "#C8553D")

# anxiety histogram colored by category
# scale is "Trait" or "State"
anxiety_hist = function(scale) {
    score = paste0("stai_SUM_", scale, "_Anxiety")
    level = paste0("stai_Result_Level_", scale, "_Anxiety")

    mobile |>
        mutate(level = factor(.data[[level]], levels = c("Low", "Moderate", "High"))) |>
        ggplot(aes(.data[[score]], fill = level)) +
        geom_histogram(binwidth = 1, color = "white", linewidth = 0.2) +
        geom_vline(xintercept = c(37.5, 44.5), linetype = "dashed") +  # cutoffs
        geom_vline(xintercept = mean(mobile[[score]])) +  # mean
        scale_fill_manual(values = level_colors) +
        coord_cartesian(xlim = c(20, 80)) +
        labs(
            x = sprintf("STAI %s anxiety score (possible range 20-80)", tolower(scale)),
            y = "Number of students",
            fill = "Category"
        ) +
        theme_minimal()
}

ggsave("figures/stai_trait_hist.png", anxiety_hist("Trait"), width = 7, height = 4, dpi = 300)
ggsave("figures/stai_state_hist.png", anxiety_hist("State"), width = 7, height = 4, dpi = 300)

# depression and anxiety histograms
scale_ranges = tibble(
    scale = c("BDI depression (0-63)", "STAI state anxiety (20-80)", "STAI trait anxiety (20-80)"),
    lo = c(0, 20, 20),
    hi = c(63, 80, 80)
)

fig_compare = mobile |>
    transmute(
        `BDI depression (0-63)`      = bdi_Sum,
        `STAI state anxiety (20-80)` = stai_SUM_State_Anxiety,
        `STAI trait anxiety (20-80)` = stai_SUM_Trait_Anxiety
    ) |>
    pivot_longer(everything(), names_to = "scale", values_to = "score") |>
    ggplot(aes(score)) +
    geom_histogram(bins = 30, fill = "grey40", color = "white") +
    # stretch each panel to the full possible range of its scale
    geom_blank(data = pivot_longer(scale_ranges, c(lo, hi), values_to = "score")) +
    facet_wrap(~ scale, scales = "free", ncol = 1) +  # own axis per scale so we compare shapes and not values
    labs(x = "Score", y = "Number of students") +
    theme_minimal()

ggsave("figures/scale_comparison.png", fig_compare, width = 7, height = 6, dpi = 300)

# depression vs state anxiety
fig_scatter = ggplot(mobile, aes(stai_SUM_State_Anxiety, bdi_Sum)) +
    geom_jitter(width = 0.3, height = 0.3, alpha = 0.3) +  # both are whole numbers so jitter
    labs(x = "STAI state anxiety score", y = "BDI depression score") +
    theme_minimal()

ggsave("figures/bdi_vs_state.png", fig_scatter, width = 6, height = 4, dpi = 300)
