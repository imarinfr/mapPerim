# convert from polar coordinates centered at the blind spot to Cartesian coordinates
cart <- function(rphi)
  return(data.frame(x = rphi$r * cos(pi / 180 * rphi$phi), y = rphi$r * sin(pi / 180 * rphi$phi)))
# Modified Cartesian coordinate following Jansonius
modcart <- function(xy) {
  xy$y <- xy$y + 2
  xy$y[xy$x > -15] <- xy$y[xy$x > -15] - 2 * (xy$x[xy$x > -15] / 15 + 1)^2
  return(xy)
}
# Cartesian to Jansonius Cartesian
modcartinv <- function(xy) {
  xy$y[xy$x > -15] <- xy$y[xy$x > -15] + 2 * (xy$x[xy$x > -15] / 15 + 1)^2
  xy$y <- xy$y - 2
  return(xy)
}
# convert from Cartesian coordinates to polar coordinates centered at the blind spot
polar <- function(xy)
  return(data.frame(r = sqrt(xy$x^2 + xy$y^2), phi = 180 / pi * atan2(xy$y, xy$x)))
# convert to modified polar coordinates
jpolar <- function(xy)
  return(polar(modcart(xy)))

rcircles <- seq(5, 25, by = 5)
phi <- seq(-180, 180, by = 0.1)
xaxis <- data.frame(x = seq(-30, 30, length.out = 100), y = rep(0, 100))
yaxis <- data.frame(x = rep(0, 100), y = seq(-30, 30, length.out = 100))
plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1)
lines(xaxis, col = "gray")
lines(yaxis, col = "gray")
for(r in rcircles) {
  rphi <- data.frame(r = rep(r, length(phi)), phi = phi)
  lines(cart(rphi), col = "gray")
}
lines(cart(jpolar(xaxis)), col = "purple")
lines(cart(jpolar(yaxis)), col = "purple")
for(r in rcircles) {
  rphi <- data.frame(r = rep(r, length(phi)), phi = phi)
  lines(cart(jpolar(cart(rphi))), col = "purple", pch = ".")
}

sl <- -5
rfits <- seq(0, 20, by = 0.1)
phi0s <- seq(-180, 180, by = 90)
for(phi0 in phi0s) {
  rphif <- data.frame(r = rfits, phi = phi0 + sl * rfits)
  rphif$phi[rphif$phi > 180] <- rphif$phi[rphif$phi > 180] - 360
  lines(cart(rphif), col = "gray", lwd = 3)
}
for(phi0 in phi0s) {
  rphif <- data.frame(r = rfits, phi = phi0 + sl * rfits)
  rphif$phi[rphif$phi > 180] <- rphif$phi[rphif$phi > 180] - 360
  lines(modcartinv(cart(rphif)), col = "purple", lwd = 2)
}