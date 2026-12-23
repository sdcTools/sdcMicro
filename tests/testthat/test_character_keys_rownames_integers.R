context("character keys, exact individual risk, row names and integer columns")

test_that("character key variables give the same frequencies and suppressions as factors", {
  d <- data.frame(region = c("north", "south", "south", "east", "east", "east"),
                  sex = c("m", "f", "f", "m", "m", "f"))
  f_chr <- freqCalc(d, keyVars = c("region", "sex"))$fk
  f_fac <- freqCalc(as.data.frame(lapply(d, factor)), keyVars = c("region", "sex"))$fk
  expect_equal(f_chr, f_fac)

  data(testdata, envir = environment())
  kv <- c("urbrur", "roof", "walls", "water", "electcon", "relat", "sex")
  fac <- testdata; fac[kv] <- lapply(fac[kv], factor)
  chr <- testdata; chr[kv] <- lapply(chr[kv], function(v) ifelse(is.na(v), NA, paste0("cat_", v)))
  a <- kAnon(fac, keyVars = kv, k = 3)
  b <- kAnon(chr, keyVars = kv, k = 3)
  expect_equal(sum(is.na(b$xAnon[kv])), sum(is.na(a$xAnon[kv])))
  expect_true(all(freqCalc(as.data.frame(lapply(b$xAnon[kv], factor)), keyVars = kv)$fk >= 3))
})

test_that("exact individual risk stays within (0, 1] and matches the posterior mean for larger fk", {
  brute <- function(f, p) {
    j <- 0:20000
    sum(dnbinom(j, size = f, prob = p) / (f + j))
  }
  for (fp in list(c(15, 0.9), c(40, 0.5), c(60, 0.3), c(10, 0.95))) {
    x <- list(freqCalc = data.frame(a = 1), keyVars = 1, fk = fp[1], Fk = fp[1] / fp[2])
    r <- indivRisk(x, method = "exact")$rk
    expect_equal(r, brute(fp[1], fp[2]), tolerance = 1e-4)
  }
})

test_that("dRiskRMD does not depend on row names", {
  data(Tarragona, envir = environment())
  x <- Tarragona[, 5:7]
  set.seed(1); y <- as.data.frame(addNoise(x, noise = 150)$xm)
  set.seed(9); r1 <- dRiskRMD(x, xm = y)
  xs <- x; ys <- y
  rownames(xs) <- rownames(ys) <- as.character(rev(seq_len(nrow(x))))
  set.seed(9); r2 <- dRiskRMD(xs, xm = ys)
  expect_equal(r2$wrisk2, r1$wrisk2)
  expect_equal(r2$indexRisk2, r1$indexRisk2)
})

test_that("IL_variables accepts integer columns and IL_correl leaves its inputs alone", {
  data(Tarragona, envir = environment())
  x <- Tarragona[, 1:3]
  xm <- x; xm[, 1] <- pmin(xm[, 1], 100000L)
  xd <- as.data.frame(lapply(x, as.numeric)); xmd <- as.data.frame(lapply(xm, as.numeric))
  expect_equal(as.numeric(IL_variables(x, xm)), as.numeric(IL_variables(xd, xmd)))
  d <- data.frame(a = rnorm(50), b = rnorm(50)); dm <- d + 0.1
  invisible(IL_correl(d, dm))
  expect_false(inherits(d, "data.table"))
})
