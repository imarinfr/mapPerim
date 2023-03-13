source("modules/spatUtils.r")

bscx <- 15
bscy <- -2

for(i in 1:100000) {
  fit <- data.frame(phi0 = 360 * (runif(1) - 0.5), sl = 1000 * (runif(1) - 0.5))
  r <- seq(0, RMAX, by = RES)
  jrphi <- data.frame(r = r, phi = jfphi(r, fit$phi0, fit$sl))
  pathMaker(fit, bscx, bscy)(seq(RES, RMAX, by = RES))
}
plot(jcart2cart(cart(jrphi), bscx, bscy), typ = "l", xlim = c(-30, 30), ylim = c(-30, 30))
lines(pathMaker(fit, bscx, bscy)(seq(RES, RMAX, by = RES)), col = "red")