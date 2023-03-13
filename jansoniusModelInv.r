source("modules/spatUtils.r")

bscx <- 15
bscy <- -2

refLines <- function() {
  rcircles <- c(2, seq(10, 30, by = 10))
  phi <- seq(-180, 180, by = 0.1)
  # horizontal and vertical
  xaxis <- data.frame(x = seq(-30, 30, length.out = 100), y = rep(0, 100))
  yaxis <- data.frame(x = rep(0, 100), y = seq(-30, 30, length.out = 100))
  # diagonals
  xdiag45 <- data.frame(x = seq(-30, 30, length.out = 100) * cos(pi / 4), y = seq(-30, 30, length.out = 100) * cos(pi / 4))
  xdiag135 <- data.frame(x = seq(-30, 30, length.out = 100) * cos(pi / 4), y = -seq(-30, 30, length.out = 100) * cos(pi / 4))
  # concentric circles
  circles <- lapply(rcircles, function(r) return(cart(data.frame(r = rep(r, length(phi)), phi = phi))))
  return(list(xaxis = xaxis, yaxis = yaxis, xdiag45 = xdiag45, xdiag135 = xdiag135, circles = circles))
}

plotRefLines <- function(refs) {
  lines(refs$xaxis, col = "gray")
  lines(refs$yaxis, col = "gray")
  lines(refs$xdiag45, col = "gray")
  lines(refs$xdiag135, col = "gray")
  lapply(refs$circles, function(circle) lines(circle, col = "gray"))
}

plotInvJRefLines <- function(refs, bscx, bscy) {
  lines(jcart2cart(refs$xaxis, bscx, bscy), col = "blue")
  lines(jcart2cart(refs$yaxis, bscx, bscy), col = "blue")
  lines(jcart2cart(refs$xdiag45, bscx, bscy), col = "blue")
  lines(jcart2cart(refs$xdiag135, bscx, bscy), col = "blue")
  lapply(refs$circles, function(circle) lines(jcart2cart(circle, bscx, bscy), col = "blue"))
}

plotInvJRefLinesInv <- function(refs, bscx, bscy) {
  lines(cart2jcart(jcart2cart(refs$xaxis, bscx, bscy), bscx, bscy), col = "gray")
  lines(cart2jcart(jcart2cart(refs$yaxis, bscx, bscy), bscx, bscy), col = "gray")
  lines(cart2jcart(jcart2cart(refs$xdiag45, bscx, bscy), bscx, bscy), col = "gray")
  lines(cart2jcart(jcart2cart(refs$xdiag135, bscx, bscy), bscx, bscy), col = "gray")
  lapply(refs$circles, function(circle) lines(cart2jcart(jcart2cart(circle, bscx, bscy), bscx, bscy), col = "gray"))
}

lim <- 60
plot(0, 0, typ = "n", xlim = c(-lim, lim), ylim = c(-lim, lim), asp = 1, xlab = "degrees", ylab = "degrees")
refs <- refLines()
plotRefLines(refs)
plotInvJRefLinesInv(refs, bscx, bscy)
plotInvJRefLines(refs, bscx, bscy)

sl <- 1
rfits <- seq(0, 30, by = 0.1)
phi0s <- seq(-180, 180, by = 90)
for(phi0 in phi0s) {
  rphif <- data.frame(r = rfits, phi = phi0 + sl * rfits)
  rphif$phi[rphif$phi > 180] <- rphif$phi[rphif$phi > 180] - 360
  xy <- jcart2cart(cart(rphif), bscx, bscy)
  lines(xy, col = "purple", lwd = 2)
}
