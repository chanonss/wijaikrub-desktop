# Penalty (mean drop) analysis of JAR data: 1 = too little, 2 = JAR, 3 = too much.
# A 5-point scale is first collapsed: 1-2 = too little, 3 = JAR, 4-5 = too much.
# Mean drop uses all products together, or each product alone when settings$basis is "product"; % of consumers is computed within each product.
jar_codes <- lapply(data[settings$jar], function(x) if (settings$scale == "5") jar_collapse5(x) else x)
computed <- penalty_compute(
  consumer = data[[settings$panelist]], product = data[[settings$product]],
  overall = data[[settings$overall]], jar = jar_codes,
  low = settings$low, high = settings$high, model = settings$model,
  alpha = settings$alpha, pct_threshold = settings$pct, drop_threshold = settings$drop)
if (settings$basis == "product") computed$penalty <- penalty_by_product(
  data[[settings$panelist]], data[[settings$product]], data[[settings$overall]], jar_codes,
  low = settings$low, high = settings$high, alpha = settings$alpha,
  pct_threshold = settings$pct, drop_threshold = settings$drop)
analyses[["Penalty analysis (mean drop)"]] <- computed$penalty
analyses[["JAR frequency by product"]] <- computed$frequency
usage[["Penalty analysis (mean drop)"]] <- c(rows = nrow(data),
  used = sum(is.finite(data[[settings$overall]])))
usage[["JAR frequency by product"]] <- c(products = length(computed$products))
# Too little against too much within each product (exact sign test).
if (settings$direction) {
  analyses[["Too little vs too much (sign test)"]] <- jar_direction(data[[settings$product]],
    data[[settings$overall]], jar_codes, settings$alpha)
}
# Percentage of JAR answers between products, consumers with every product only (Cochran's Q).
if (settings$between) {
  between <- jar_between(data[[settings$panelist]], data[[settings$product]], data[[settings$overall]],
    jar_codes, settings$alpha, settings$pairwise)
  analyses[["JAR between products (Cochran's Q)"]] <- between$tests
  if (!is.null(between$pairs)) analyses[["Pairwise McNemar tests (Holm)"]] <- between$pairs
}
# One mean-drop plot per product, then the stacked bar chart of JAR percentages.
for (product_name in computed$products) {
  plot_penalty_drop(computed$penalty, product_name, settings$pct, settings$drop)
}
plot_penalty_stacked(computed$frequency, computed$products, computed$attributes)
