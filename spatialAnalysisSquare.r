library(spatstat.geom)
library(plotrix)
source("modules/spatUtils.r")
rmin <- 6
rmax <- 30
offset <- 0.5
resolution <- 2

# get locations from prior test
getPriorTestLocations <- function(subj, prior) {
  fname <- paste0("results/logs/", paste(subj$id, prior, "locs",
                                         gsub("-", "", subj$date),
                                         gsub(":", "", subj$time), sep = "_"), ".csv")
  return(read.csv(fname, stringsAsFactors = FALSE))
}

subj <- read.csv("/Users/imarinfr/06.optocom/03.software/compassApp/results/test02_map.csv")[2,]
locs <- getPriorTestLocations(subj, "map")

r <- max(sqrt((locs$x - subj$bscx)^2 + (locs$y - subj$bscy)^2)) + offset
points <- ppp(locs$x - subj$bscx, locs$y - subj$bscy,
              setminus.owin(owin(poly = circularHull(r)), owin(poly = innerHull())))
tess <- dirichlet(points)
tiles <- tess$tiles
locs <-scotomata(locs, subj$bscx, subj$bscy, tiles)

if(max(locs$scotoma) > 0) {
  paths <- lapply(1:max(locs$scotoma), function(scotoma) return(scotomaPaths(locs, subj$bscx, subj$bscy, scotoma, resolution)))
  paths <- paths[!sapply(paths, is.null)]
}

rpath <- seq(RMIN, RMAX, by = RES)
rnpath <- seq(RMIN, RMAX, by = RESN)
plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1, cex = 0.6)
lines(c(-30, 30), c(0, 0), col = "gray")
lines(c(0, 0), c(-30, 30), col = "gray")
plot(points$window, add = TRUE, border = "gray50")
draw.circle(0, 0, r + resolution, border = "blue")
if(max(locs$scotoma) > 0) {
  for(scotoma in 1:max(locs$scotoma)) {
    path <- paths[[scotoma]]
    plot(path$poly, add = TRUE, col = "red", border = "red")
    xyn <- path$maxnorm(rnpath)
    for(i in 1:nrow(xyn))
      lines(c(xyn$x[i], xyn$x[i] + xyn$nx[i]), c(xyn$y[i], xyn$y[i] + xyn$ny[i]), col = "blue")
    xyn <- path$minnorm(rnpath)
    for(i in 1:nrow(xyn))
      lines(c(xyn$x[i], xyn$x[i] - xyn$nx[i]), c(xyn$y[i], xyn$y[i] - xyn$ny[i]), col = "blue")
    lines(path$min(rpath), col = "black", lwd = 1)
    lines(path$max(rpath), col = "black", lwd = 1)
  }
}
draw.circle(0, 0, 6, border = "green", lwd = 5)