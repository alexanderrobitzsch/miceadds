library(miceadds)

if (requireNamespace("sandwich", quietly=TRUE)){
    set.seed(18)
    dat <- data.frame(x=rnorm(40), y=rbinom(40, 1, 0.5),
                      cluster=rep(1:10, each=4))
    w <- rep(1:4, 10)

    fit_nested <- function(data, formula){
        fit <- glm.cluster(data, formula, "cluster", family=stats::binomial())
        stopifnot(! exists("wgt__", inherits=FALSE))
        fit
    }
    unweighted <- fit_nested(dat, "y ~ x")
    unweighted_ref <- stats::glm(y ~ x, data=dat, family=stats::binomial())
    stopifnot(isTRUE(all.equal(coef(unweighted), coef(unweighted_ref))))

    model <- local({
        transform_x <- function(x) x^2
        y ~ transform_x(x)
    })
    dat$wgt__ <- 5
    wgt__ <- "caller binding"
    rows <- seq_len(nrow(dat)) > 4
    selected <- dat[rows, ]
    selected_weights <- w[rows]
    glm_fit <- glm.cluster(dat, model, "cluster", weights=w, subset=rows,
                           family=stats::binomial())
    glm_ref <- stats::glm(model, data=selected, weights=selected_weights,
                          family=stats::binomial())
    lm_fit <- lm.cluster(dat, model, dat$cluster, weights=w, subset=rows)
    lm_ref <- stats::lm(model, data=selected, weights=selected_weights)

    stopifnot(isTRUE(all.equal(coef(glm_fit), coef(glm_ref))))
    stopifnot(isTRUE(all.equal(coef(lm_fit), coef(lm_ref))))
    stopifnot(isTRUE(all.equal(vcov(glm_fit), sandwich::vcovCL(glm_ref, cluster=selected$cluster))))
    stopifnot(isTRUE(all.equal(vcov(lm_fit), sandwich::vcovCL(lm_ref, cluster=selected$cluster))))
    stopifnot(identical(wgt__, "caller binding"))
}
