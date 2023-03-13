library(visualFields)
library(spatstat.geom)
library(plotrix)
library(deldir)
source("modules/utils.r")
source("modules/spatUtils.r")
source("modules/fileUtils.r")
nreps <- 2
refRelPos <- 1 / 4
refRadius <- 2
refPoints <- 3
resolution <- 4
extent <- 8
size <- 0.43
rmin <- 6
rmax <- 30
xmin <- -30
xmax <- 30
ymin <- -30
ymax <- 30

scotomaCol <- "#FF000030"

path <- "/Users/imarinfr/06.optocom/01.projects/02.Swanson/05.OCT2Perimetry/00.data/original/SA2 CSV files PWG/"
fname <- "1023_1_OS Defect Locs.txt"
#fname <- "1024_2_OS Defect Locs.txt"
#fname <- "1034_1_OS Defect Locs.txt"
#fname <- "1042_1_OD Defect Locs.txt"
#fname <- "1055_1_OD Defect Locs.txt"
#fname <- "1056_1_OD Defect Locs.txt"
#fname <- "1056_1_OS Defect Locs.txt"
#fname <- "1062_1_OD Defect Locs.txt"

runParams <- list(eye = NA, bs = list(x = 15, y = -2))
runParams$eye <- ifelse(substr(fname, 8, 9) == "OD", "R", "L")
age <- 45
bscx <- runParams$bs$x
bscy <- runParams$bs$y

ihull <- owin(poly = innerHull(bscx, bscy))

alg <- initAlgorithmFile(runParams, age, paste0(path, fname), nreps, refRelPos, refRadius, refPoints, resolution, extent, size, rmin, rmax, xmin, xmax, ymin, ymax)

if(runParams$eye == "L") {
  bscx <- -bscx
  ihull <- affine(ihull, mat = diag(c(-1, 1)))
}

plot(0, 0, typ = "n", xlim = c(-30, 30), ylim = c(-30, 30), asp = 1, cex = 0.6,
     xlab = "degrees of visual angle", ylab = "degrees of visual angle",
     main = fname)
lines(c(xmin, xmax, xmax, xmin, xmin), c(ymin, ymin, ymax, ymax, ymin), col = "gray50")
draw.circle(0, 0, alg$rmax, border = "gray50")
lines(c(bscx, 0), c(bscy, 0), lty = 3, lwd = 1.5, col = "green")
lines(c(-30, 30), c(0, 0), col = "gray")
lines(c(0, 0), c(-30, 30), col = "gray")
draw.circle(bscx, bscy, 6, border = "green", lwd = 5)
plot(ihull, add = TRUE)
rpath <- seq(RMIN, RMAX, by = RES)
for(region in unique(alg$locs$region)) {
  fileLocs <- alg$fileLocs[alg$fileLocs$scotoma == region,]
  locs <- alg$locs[alg$locs$region == region,]
  path <- alg$paths[[region]]
  pathpoly <- path$poly
  idxhull <- convexHull(fileLocs, runParams$bs$x, runParams$bs$y)
  poly <- owin(xrange = c(min(fileLocs$x), max(fileLocs$x)), c(-1000, 1000))
  xymid <- path$mid(rpath)
  if(runParams$eye == "L") {
    locs$x <- -locs$x
    fileLocs$x <- -fileLocs$x
    xymid$x <- -xymid$x
    pathpoly <- affine(pathpoly, mat = diag(c(-1, 1)))
    poly <- affine(poly, mat = diag(c(-1, 1)))
  }
  plot(pathpoly, add = TRUE, col = scotomaCol, border = scotomaCol)
  plot(intersect.owin(poly, pathpoly), add = TRUE, col = scotomaCol, border = scotomaCol)
  lines(xymid, col = "blue", lwd = 1)
  points(fileLocs$x, fileLocs$y, pch = 19, col = "red", cex = 1)
  points(locs$x, locs$y, pch = 21, col = "gray50", bg = "white", cex = 2)
  #text(locs$x, locs$y, round(locs$th), cex = 0.4)
  text(locs$x, locs$y, locs$type, cex = 0.4)
}