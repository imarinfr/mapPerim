library(spatstat.geom)
library(plotrix)
library(deldir)
source("modules/utils.r")
source("modules/spatUtils.r")

rmin <- 6
rmax <- 30
offset <- 0.5
score <- 0
resolution <- 2
scotomaCol <- "#FF000040"

subj <- read.csv("/Users/imarinfr/06.optocom/03.software/mapPerim/results/test02_circle.csv")[5,]

locs <- getPriorTestLocations(subj, "circle")
r <- max(sqrt((locs$x - subj$bscx)^2 + (locs$y - subj$bscy)^2)) + offset
points <- ppp(locs$x, locs$y,
              setminus.owin(owin(poly = circularHull(subj$bscx, subj$bscy, r)),
                            owin(poly = innerHull(subj$bscx, subj$bscy))))
tess <- dirichlet(points)
tiles <- tess$tiles

locs <- filterScotomata(scotomata(locs, subj$bscx, subj$bscy, tiles), score)

if(max(locs$scotoma) > 0) {
  paths <- lapply(1:max(locs$scotoma), function(scotoma)
    return(scotomaPaths(locs, subj$bscx, subj$bscy, scotoma, resolution)))
  paths <- paths[!sapply(paths, is.null)]
}
rpath <- seq(RMIN, RMAX, by = RES)
rnpath <- seq(RMIN, RMAX, by = RESN)
plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1, cex = 0.6)
lines(c(-30, 30), c(0, 0), col = "gray")
lines(c(0, 0), c(-30, 30), col = "gray")

xaxis <- data.frame(x = -subj$bscx + seq(-30, subj$bscx, length.out = 100), y = rep(0, 100))
lines(jcart2cart(xaxis, subj$bscx, subj$bscy), col = "black", lwd = 2)
lines(c(subj$bscx, 30), c(subj$bscy, subj$bscy), col = "black", lwd = 2)

lines(jcart2cart(data.frame(x = seq(0, 100, by = 1) * cos(60 * pi / 180), y = seq(0, 100, by = 1) * sin(60 * pi / 180)), subj$bscx, subj$bscy))
lines(jcart2cart(data.frame(x = seq(0, 100, by = 1) * cos(60 * pi / 180), y = -seq(0, 100, by = 1) * sin(60 * pi / 180)), subj$bscx, subj$bscy))

draw.circle(subj$bscx, subj$bscy, 6, border = "green", lwd = 5)
points(locs$x[locs$scotoma == 0], locs$y[locs$scotoma == 0], pch = 19, cex = 0.2)
plot(points$window, add = TRUE, border = "gray50")
if(max(locs$scotoma) > 0) {
  for(scotoma in 1:max(locs$scotoma)) {
    path <- paths[[scotoma]]
    plot(path$poly, add = TRUE, col = scotomaCol, border = scotomaCol)
    xyn <- path$maxnorm(rnpath)
    for(i in 1:nrow(xyn))
      lines(c(xyn$x[i], xyn$x[i] + xyn$nx[i]), c(xyn$y[i], xyn$y[i] + xyn$ny[i]), col = "blue")
    xyn <- path$minnorm(rnpath)
    for(i in 1:nrow(xyn))
      lines(c(xyn$x[i], xyn$x[i] - xyn$nx[i]), c(xyn$y[i], xyn$y[i] - xyn$ny[i]), col = "blue")
    lines(path$min(rpath), col = "black", lwd = 1)
    lines(path$max(rpath), col = "black", lwd = 1)
    lines(path$mid(rpath), col = "blue", lwd = 3)
  }
}
if(max(locs$scotoma) > 0)
  text(locs$x[locs$scotoma > 0], locs$y[locs$scotoma > 0], locs$scotoma[locs$scotoma > 0], cex = 1, col = "red")