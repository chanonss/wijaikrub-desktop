# Penalty (mean drop) analysis of 3-point JAR data: 1 = too little, 2 = JAR, 3 = too much.
# Mean drop uses all products together; % of consumers is computed within each product.
jar_codes <- lapply(data[settings$jar], function(x) x)
computed <- penalty_compute(
  consumer = data[[settings$panelist]], product = data[[settings$product]],
  overall = data[[settings$overall]], jar = jar_codes,
  low = settings$low, high = settings$high, model = settings$model,
  alpha = settings$alpha, pct_threshold = settings$pct, drop_threshold = settings$drop)
analyses[["Penalty analysis (mean drop)"]] <- computed$penalty
analyses[["JAR frequency by product"]] <- computed$frequency
usage[["Penalty analysis (mean drop)"]] <- c(rows = nrow(data),
  used = sum(is.finite(data[[settings$overall]])))
usage[["JAR frequency by product"]] <- c(products = length(computed$products))
# One mean-drop plot per product, then the stacked bar chart of JAR percentages.
for (product_name in computed$products) {
  plot_penalty_drop(computed$penalty, product_name, settings$pct, settings$drop)
}
plot_penalty_stacked(computed$frequency, computed$products, computed$attributes)
