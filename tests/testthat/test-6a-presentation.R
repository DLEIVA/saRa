test_that("6A uses rho for the rank correlation and retains the stored option IDs", {
    data <- data.frame(x=c(1,2,2,4,5), y=c(4,1,3,2,5))
    result <- saRa::bivnum(data, xvar="x", yvar="y", spearmanR=TRUE, spearmanR2=TRUE)
    table <- result$asocind
    rho <- stats::cor(data$x, data$y, method="spearman")
    expect_identical(table$getCell(rowNo=1, col="t[spearmanR]")$value, "Spearman's ρ")
    expect_identical(table$getCell(rowNo=1, col="t[spearmanR2]")$value, "Squared Spearman's ρ")
    expect_identical(table$getCell(rowNo=1, col="v[spearmanR]")$value, rho)
    expect_identical(table$getCell(rowNo=1, col="v[spearmanR2]")$value, rho^2)
})

test_that("6A identifies Mann–Whitney f without changing the rank statistic", {
    data <- data.frame(x=c(1,2,4,2,3,5), group=factor(rep(c("A","B"), each=3)))
    result <- saRa::umw(data, vars="x", group="group", fstat=TRUE)
    table <- result$mwutest
    expect_identical(table$title, "Mann-Whitney U Test and Effect Sizes")
    expect_identical(table$getCell(rowNo=1, col="name[fstat]")$value, "Mann–Whitney f statistic")
    u <- unname(stats::wilcox.test(x ~ group, data=data, exact=FALSE)$statistic)
    expect_identical(table$getCell(rowNo=1, col="stat[fstat]")$value, max(u, 9-u)/9)
})
