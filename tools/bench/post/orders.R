set.seed(42)

# 300 small daily files, bound into one table one at a time
orders <- data.frame()
for (day in 1:300) {
  orders <- rbind(orders, data.frame(
    day    = day,
    region = sample(c("north", "south", "east"), 200, replace = TRUE),
    units  = rpois(200, 4),
    price  = round(rlnorm(200, 3, 0.4), 2)
  ))
}
orders$sales <- orders$units * orders$price

by_region <- aggregate(sales ~ region, data = orders, FUN = mean)
print(by_region, digits = 15)

fit <- lm(sales ~ units + price + region, data = orders)
print(summary(fit))
print(coef(fit), digits = 17)
