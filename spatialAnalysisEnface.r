library(visualFields)
library(spatstat.geom)
library(plotrix)
library(deldir)
source("modules/utils.r")
source("modules/spatUtils.r")
source("modules/enfaceUtils.r")
nreps <- 2
refRelPos <- 0.5
refOffset <- 2
refPoints <- 3
ddb <- 5
resolution <- 4
extent <- 10
size <- 0.43
rmin <- 6
rmax <- 30
xmin <- -30
xmax <- 30
ymin <- -30
ymax <- 30

scotomaCol <- "#FF000030"

fpath <- "/Users/imarinfr/06.optocom/01.projects/02.Swanson/05.OCT2Perimetry/00.data/original/SA2 CSV files PWG/"
fnames <- c("1023_1_OS Defect Locs.txt", "1024_2_OS Defect Locs.txt", "1034_1_OS Defect Locs.txt", "1042_1_OD Defect Locs.txt", "1055_1_OD Defect Locs.txt", "1056_1_OD Defect Locs.txt", "1056_1_OS Defect Locs.txt", "1062_1_OD Defect Locs.txt")
fname <- fnames[4]

runParams <- list(eye = NA, bs = list(x = 15, y = -2))
age <- 45

runParams$eye <- ifelse(substr(fname, 8, 9) == "OD", "R", "L")
bscx <- runParams$bs$x
bscy <- runParams$bs$y
ihull <- owin(poly = innerHull(bscx, bscy))
alg <- initAlgorithmEnface(runParams, age, paste0(fpath, fname), nreps, refRelPos, refOffset, refPoints, ddb, resolution, extent, size, rmin, rmax, xmin, xmax, ymin, ymax)

# horizontal line separating Jansonius superior and inferior hemifields
jxaxis <- rbind(data.frame(x = c(bscx, RMAX), y = c(bscy, bscy)),
                pathMaker(list(phi0 = 180, sl = 0, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)))
if(runParams$eye == "L") {
  bscx <- -bscx
  jxaxis$x <- -jxaxis$x
  ihull <- affine(ihull, mat = diag(c(-1, 1)))
}

plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1, cex = 0.6,
     xlab = "degrees of visual angle", ylab = "degrees of visual angle",
     main = fname)
lines(c(xmin, xmax, xmax, xmin, xmin), c(ymin, ymin, ymax, ymax, ymin), col = "gray50")
draw.circle(0, 0, alg$rmax, border = "gray50")
r <- seq(RMIN, RMAX, by = RES)
lines(jxaxis, col = "black", lwd = 3)
lines(c(-30, 30), c(0, 0), col = "gray")
lines(c(0, 0), c(-30, 30), col = "gray")
draw.circle(bscx, bscy, 6, border = "green", lwd = 5)
plot(ihull, add = TRUE)
rpath <- seq(RMIN, RMAX, by = RES)
for(region in unique(alg$locs$region)) {
  enfaceLocs <- alg$enfaceLocs[alg$enfaceLocs$scotoma == region,]
  locs <- alg$locs[alg$locs$region == region,]
  path <- alg$paths[[region]]
  pathpoly <- path$poly
  idxhull <- convexHull(enfaceLocs, runParams$bs$x, runParams$bs$y)
  poly <- owin(xrange = c(min(enfaceLocs$x), max(enfaceLocs$x)), c(-1000, 1000))
  xymid <- path$mid(rpath)
  if(runParams$eye == "L") {
    locs$x <- -locs$x
    enfaceLocs$x <- -enfaceLocs$x
    xymid$x <- -xymid$x
    pathpoly <- affine(pathpoly, mat = diag(c(-1, 1)))
    poly <- affine(poly, mat = diag(c(-1, 1)))
  }
  plot(pathpoly, add = TRUE, col = scotomaCol, border = scotomaCol)
  plot(intersect.owin(poly, pathpoly), add = TRUE, col = scotomaCol, border = scotomaCol)
  lines(xymid, col = "blue", lwd = 1)
  points(enfaceLocs$x, enfaceLocs$y, pch = 19, col = "red", cex = 1)
  points(locs$x, locs$y, pch = 21, col = "gray50", bg = "white", cex = 2)
  text(locs$x, locs$y, locs$type, cex = 0.4)
}