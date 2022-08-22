library(spatstat.geom)
library(plotrix)
source("modules/spatUtils.r")
rmin <- 6
rmax <- 30
offset <- 0.5
score <- 2
scotomaCol <- "#FF000040"

# get locations from prior test
getPriorTestLocations <- function(subj, prior) {
  fname <- paste0("results/logs/", paste(subj$id, prior, "locs",
                                         gsub("-", "", subj$date),
                                         gsub(":", "", subj$time), sep = "_"), ".csv")
  return(read.csv(fname, stringsAsFactors = FALSE))
}

subj <- read.csv("/Users/imarinfr/06.optocom/03.software/compassApp/results/test02_map.csv")[24,]
locs <- getPriorTestLocations(subj, "map")
max(sqrt(locs$x^2 + locs$y^2))
points <- ppp(locs$x, locs$y,
              setminus.owin(owin(poly = circularHull(0, 0, max(sqrt(locs$x^2 + locs$y^2)) + OFFSET)),
                            owin(poly = innerHull(subj$bscx, subj$bscy))))
tess <- dirichlet(points)
tiles <- tess$tiles
locs <- filterScotomata(scotomata(locs, subj$bscx, subj$bscy, tiles), score)
if(max(locs$scotoma) > 0) {
  paths <- lapply(1:max(locs$scotoma), function(scotoma) return(scotomaPaths(locs, subj$bscx, subj$bscy, scotoma, subj$resolution)))
  paths <- paths[!sapply(paths, is.null)]
}

rpath <- seq(RMIN, RMAX, by = RES)
rnpath <- seq(RMIN, RMAX, by = RESN)
plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1, cex = 0.6)
lines(c(-30, 30), c(0, 0), col = "gray")
lines(c(0, 0), c(-30, 30), col = "gray")
plot(points$window, add = TRUE, border = "gray50")
draw.circle(subj$bscx, subj$bscy, 6, border = "green", lwd = 5)
points(locs$x[locs$scotoma == 0], locs$y[locs$scotoma == 0], pch = ".")
points(locs$x[locs$scotoma > 0], locs$y[locs$scotoma > 0], col = "red", pch = 19, cex = 0.5)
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
    lines(path$min(rpath), col = "red", lwd = 1)
    lines(path$max(rpath), col = "red", lwd = 1)
    lines(path$mid(rpath), col = "blue", lwd = 3)
  }
}