#!/usr/bin/env Rscript
# ==============================================================================
# CS 591 – Tools & Techniques for Data Science
# Assignment 3: Git & R (data.table + ggplot2)
# Author: Muhammad Anwar Raza
# Date : 2025-11-16
# ==============================================================================

# -------------------------------------------------
# 0. Packages
# -------------------------------------------------
pkgs <- c("data.table", "ggplot2")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE))
    install.packages(p, repos = "https://cloud.r-project.org")
}
library(data.table)
library(ggplot2)

# -------------------------------------------------
# 0. Directory setup
# -------------------------------------------------
if (!dir.exists("data")) dir.create("data")
if (!dir.exists("results")) dir.create("results")
if (!dir.exists("visualizations")) dir.create("visualizations")

# -------------------------------------------------
# 0. Helper: stop if a CSV is missing
# -------------------------------------------------
check <- function(f) {
  if (!file.exists(f))
    stop(sprintf("\nFile not found: %s\nPut it inside the 'data/' folder.\n", f))
}
csvs <- c("data/film.csv","data/language.csv","data/customer.csv",
          "data/store.csv","data/payment.csv","data/staff.csv",
          "data/rental.csv")
invisible(lapply(csvs, check))

# -------------------------------------------------
# 0. Load data
# -------------------------------------------------
film     <- fread("data/film.csv")
lang     <- fread("data/language.csv")
cust     <- fread("data/customer.csv")
store    <- fread("data/store.csv")
pay      <- fread("data/payment.csv")
staff    <- fread("data/staff.csv")
rental   <- fread("data/rental.csv")

# -------------------------------------------------
# 1. PG films, rental_duration > 5 days
# -------------------------------------------------
q1 <- film[rating == "PG" & rental_duration > 5]
fwrite(q1, "results/q1_pg_films.csv")
cat("Task 1 → results/q1_pg_films.csv (", nrow(q1), " rows )\n")

# -------------------------------------------------
# 2. Avg rental rate by rating
# -------------------------------------------------
q2 <- film[, .(avg_rental_rate = mean(rental_rate, na.rm = TRUE)), by = rating]
fwrite(q2, "results/q2_avg_rental_by_rating.csv")
cat("Task 2 → results/q2_avg_rental_by_rating.csv (", nrow(q2), " rows )\n")

# -------------------------------------------------
# 3. Films per language
# -------------------------------------------------
q3 <- merge(film, lang, by = "language_id")[, .N, by = name]
setnames(q3, "N", "total_films")
fwrite(q3, "results/q3_film_count_by_language.csv")
cat("Task 3 → results/q3_film_count_by_language.csv (", nrow(q3), " rows )\n")

# -------------------------------------------------
# 4. Customer + store_id
# -------------------------------------------------
q4 <- cust[, .(first_name, last_name, store_id)]
fwrite(q4, "results/q4_customers_store.csv")
cat("Task 4 → results/q4_customers_store.csv (", nrow(q4), " rows )\n")

# -------------------------------------------------
# 5. Payment + staff member
# -------------------------------------------------
q5 <- merge(pay, staff, by = "staff_id")[
  , .(amount,
      payment_date,
      staff_first_name = first_name,
      staff_last_name  = last_name)]
fwrite(q5, "results/q5_payment_staff.csv")
cat("Task 5 → results/q5_payment_staff.csv (", nrow(q5), " rows )\n")

# -------------------------------------------------
# 6. Films never rented  (NO inventory.csv needed)
# -------------------------------------------------
rented_ids <- unique(rental$film_id)               # film_id appears only when rented
q6 <- film[!film_id %in% rented_ids]
fwrite(q6, "results/q6_unrented_films.csv")
cat("Task 6 → results/q6_unrented_films.csv (", nrow(q6), " rows )\n")

# -------------------------------------------------
# 7. Five visualisations
# -------------------------------------------------

# ---- 1. Counts & percentages by rating (used by several plots) ----
film_summary <- film[, .N, by = rating]
setnames(film_summary, "N", "count")
film_summary[, pct := round(count / sum(count) * 100, 1)]

# ---- 2. Average rental rate (already computed in Task 2) ----
avg_rate <- film[, .(avg_rental_rate = mean(rental_rate, na.rm = TRUE)), by = rating]

# ---- 3. Merge count + avg rate for the grouped-bar plot ----
q2_long <- merge(avg_rate, film_summary[, .(rating, count)], by = "rating")
q2_long <- melt(q2_long, id.vars = "rating",
                variable.name = "metric",
                value.name   = "value")

# -------------------------------------------------
# 7.1 LOLLIPOP CHART – Number of Films per Rating
# -------------------------------------------------
p_lollipop <- ggplot(film_summary,
                     aes(x = reorder(rating, count), y = count)) +
  geom_segment(aes(xend = reorder(rating, count), yend = 0),
               colour = "grey70", size = 1) +
  geom_point(size = 9, colour = "#E63946") +
  geom_text(aes(label = count), colour = "white", size = 3.5, fontface = "bold") +
  coord_flip() +
  theme_minimal(base_size = 13) +
  labs(title = "Number of Films by Rating (Lollipop)",
       x = "Rating", y = "Count",
       caption = "Red circles = total films") +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", colour = "#1D3557"))

ggsave("visualizations/q7_lollipop_films_by_rating.png",
       p_lollipop, width = 8, height = 5)
cat("Plot 7.1 → q7_lollipop_films_by_rating.png\n")

# -------------------------------------------------
# 7.2 DONUT CHART – Share of Films by Rating
# -------------------------------------------------
p_donut <- ggplot(film_summary,
                  aes(x = 2, y = count, fill = rating)) +
  geom_col(width = 1, colour = "white") +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  theme_void() +
  geom_text(aes(label = paste0(pct, "%")),
            position = position_stack(vjust = .5),
            colour = "white", size = 4, fontface = "bold") +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Film Distribution by Rating (Donut)",
       caption = "Colour-coded by rating") +
  theme(legend.position = "right",
        plot.title = element_text(hjust = .5, face = "bold", colour = "#2A9D8F"))

ggsave("visualizations/q7_donut_share_by_rating.png",
       p_donut, width = 7, height = 6)
cat("Plot 7.2 → q7_donut_share_by_rating.png\n")

# -------------------------------------------------
# 7.3 VIOLIN + DOT PLOT – Rental Rate Distribution
# -------------------------------------------------
p_violin <- ggplot(film,
                   aes(x = rating, y = rental_rate, fill = rating)) +
  geom_violin(alpha = .7, trim = FALSE, colour = "grey30") +
  geom_boxplot(width = .2, outlier.shape = NA, fill = "white") +
  geom_jitter(width = .12, size = 1.3, alpha = .6, colour = "#F4A261") +
  scale_fill_brewer(palette = "Pastel1") +
  theme_minimal() +
  labs(title = "Rental Rate Distribution by Rating (Violin + Dots)",
       x = "Rating", y = "Rental Rate ($)",
       caption = "Orange dots = individual films") +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", colour = "#E76F51"))

ggsave("visualizations/q7_violin_rental_rate.png",
       p_violin, width = 8, height = 5)
cat("Plot 7.3 → q7_violin_rental_rate.png\n")

# -------------------------------------------------
# 7.4 GROUPED BAR – Count vs Avg Rental Rate
# -------------------------------------------------
p_grouped <- ggplot(q2_long,
                    aes(x = rating, y = value, fill = metric)) +
  geom_col(position = "dodge", width = .7) +
  geom_text(aes(label = round(value, 2)),
            position = position_dodge(width = .7),
            vjust = -0.5, size = 3.2) +
  scale_fill_manual(values = c("count" = "#8ECAE6",
                               "avg_rental_rate" = "#219EBC"),
                    labels = c("Count", "Avg Rate ($)")) +
  theme_minimal() +
  labs(title = "Count vs Avg Rental Rate by Rating",
       x = "Rating", y = "Value",
       fill = "Metric") +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold", colour = "#023047"))

ggsave("visualizations/q7_grouped_count_vs_rate.png",
       p_grouped, width = 8, height = 5)
cat("Plot 7.4 → q7_grouped_count_vs_rate.png\n")

# -------------------------------------------------
# 7.5 HEATMAP – Film Count by Rating & Rental Duration
# -------------------------------------------------
heat_dt <- film[, .N, by = .(rating, rental_duration)]
setnames(heat_dt, "N", "films")

p_heatmap <- ggplot(heat_dt,
                    aes(x = rental_duration, y = rating, fill = films)) +
  geom_tile(colour = "white", size = .5) +
  geom_text(aes(label = films), colour = "white",
            size = 3, fontface = "bold") +
  scale_fill_gradient(low = "#F8EDEB", high = "#D00000") +
  theme_minimal() +
  labs(title = "Film Count by Rating & Rental Duration (Heatmap)",
       x = "Rental Duration (days)", y = "Rating",
       fill = "Number of Films") +
  theme(plot.title = element_text(face = "bold", colour = "#9B2226"))

ggsave("visualizations/q7_heatmap_rating_duration.png",
       p_heatmap, width = 8, height = 5)
cat("Plot 7.5 → q7_heatmap_rating_duration.png\n")