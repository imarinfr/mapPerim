library(spatstat.geom)

source("modules/utils.r")
source("modules/spatUtils.r")

rmin <- 6
rmax <- 30
offset <- 2
score <- 0
resolution <- 2
scotomaCol <- "#FF000040"

subj <- read.csv("/Users/imarinfr/06.optocom/03.software/mapPerim/results/test02_circle.csv")[6,]
bscx <- 15
bscy <- -2
locs <- getPriorTestLocations(subj, "circle")
locs$x <- locs$x + (bscx - subj$bscx)
locs$y <- locs$y + (bscy - subj$bscy)
r <- max(sqrt((locs$x - bscx)^2 + (locs$y - bscy)^2)) + offset
points <- ppp(locs$x, locs$y,
              setminus.owin(owin(poly = circularHull(bscx, bscy, r)),
                            owin(poly = innerHull(bscx, bscy))))
rpath <- seq(RMIN, RMAX, by = RES)
rnpath <- seq(RMIN, RMAX, by = RESN)
plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1, cex = 0.6)
lines(c(-30, 30), c(0, 0), col = "gray")
lines(c(0, 0), c(-30, 30), col = "gray")
plot(points$window, add = TRUE)

# horizontal line separating Jansonius superior and inferior hemifields
jxaxis <- rbind(data.frame(x = c(bscx, RMAX), y = c(bscy, bscy)),
                pathMaker(list(phi0 = 180, sl = 0, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)))
lines(jxaxis, col = "black", lwd = 3)
# lines separating Jansonius nasal from temporal regions
lines(pathMaker(list(phi0 = 60, sl = 0, rmax = 100), bscx, bscy)(seq(0, RMAX, by = RES)), col = "black", lwd = 3)
lines(pathMaker(list(phi0 = -60, sl = 0, rmax = 100), bscx, bscy)(seq(0, RMAX, by = RES)), col = "black", lwd = 3)

# sample fits: superior hemifield
for(sl in seq(2, 10, by = 4))
  lines(pathMaker(list(phi0 = 135, sl = sl, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)), col = "red", lwd = 2)
lines(pathMaker(list(phi0 = 61, sl = 3, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)), col = "red", lwd = 2)
lines(pathMaker(list(phi0 = 45, sl = 0, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)), col = "chartreuse4", lwd = 2)
# sample fits: inferior hemifield
for(sl in seq(2, 10, by = 4))
  lines(pathMaker(list(phi0 = -145, sl = -sl, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)), col = "blue", lwd = 2)
lines(pathMaker(list(phi0 = -65, sl = -3, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)), col = "blue", lwd = 2)
lines(pathMaker(list(phi0 = -45, sl = 0, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)), col = "brown", lwd = 2)

regions <- getRegion(locs, bscx, bscy)

points(locs$x[regions == JREGION[1]], locs$y[regions == JREGION[1]], pch = 19, col = "red")
points(locs$x[regions == JREGION[2]], locs$y[regions == JREGION[2]], pch = 19, col = "blue")
points(locs$x[regions == JREGION[3]], locs$y[regions == JREGION[3]], pch = 19, col = "chartreuse4")
points(locs$x[regions == JREGION[4]], locs$y[regions == JREGION[4]], pch = 19, col = "brown")