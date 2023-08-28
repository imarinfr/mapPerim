RMIN <- 4 # minimum angle in Jansonius modified polar coordinates
RMAX <- 100 # maximum angle
RES <- 0.1 # resolution for rendering the scotoma paths
RESN <- 0.5 # resolution for getting the normal vectors to a scotoma path
NLOCS <- 50 # points for inner and outer circular hulls
OFFSET <- 0.1
MINFITPOINTS <- 3 # minimum number of fits to carry out the fit at least of phi0
DPHI <- 10 # for default edge fit, the difference in phi0
REFRAD  <- 6 # reference radius to check when there is a change of sign in the path fits
JREGION <- c("sn", "in", "st", "it") # Superior, inferior, nasal, and temporal regions 
TYPE <- c("ref", "oct", "nas", "seg") # type of test point for OCT confirmation perimetry
ENFLEN <- 4 # segment length for reference enface test locations
NASALPTS <- 2 # where to start the nasal test location
NASALRAD <- 5 # where to start the nasal test location
# convert from polar coordinates centered at the blind spot to Cartesian coordinates
cart <- function(rphi)
  return(data.frame(x = rphi$r * cos(pi / 180 * rphi$phi), y = rphi$r * sin(pi / 180 * rphi$phi)))
# Cartesian to modified Cartesian coordinate following Jansonius
cart2jcart <- function(xy, bscx, bscy) {
  xy$y[xy$x > 0] <- xy$y[xy$x > 0] - bscy * (xy$x[xy$x > 0] / bscx)^2
  xy$x <- xy$x - bscx
  return(xy)
}
# Modified Cartesian to regular Cartesian coordinates
jcart2cart <- function(xy, bscx, bscy) {
  xy$x <- xy$x + bscx
  xy$y[xy$x > 0] <- xy$y[xy$x > 0] + bscy * (xy$x[xy$x > 0] / bscx)^2
  return(xy)
}
# gets the region from the angle in the Jansonius polar space
getRegion <- function(locs, bscx, bscy) {
  phi <- round(jpolar(locs, bscx, bscy)$phi, 1)
  if(any(abs(phi) > 180)) stop("Angles must be between -180 and 180")
  regions <- rep(NA, length(phi))
  regions[phi >= 60] <- JREGION[1] # superior nasal
  regions[phi <= -60] <- JREGION[2] # inferior nasal
  regions[phi >-60 & phi < 60 & locs$y >= bscy] <- JREGION[3] # superior temporal
  regions[phi >-60 & phi < 60 & locs$y < bscy] <- JREGION[4] # inferior temporal
  return(regions)
}
# convert from Cartesian coordinates to polar coordinates
polar <- function(xy)
  return(data.frame(r = sqrt(xy$x^2 + xy$y^2), phi = 180 / pi * atan2(xy$y, xy$x)))
# convert to modified polar coordinates
jpolar <- function(xy, bscx, bscy)
  return(polar(cart2jcart(xy, bscx, bscy)))
# circular hull
circularHull <- function(cx, cy, r) {
  theta <- seq(-pi, pi, length.out = NLOCS + 1)[1:NLOCS]
  return(list(x = cx + r * cos(theta), y = cy + r * sin(theta)))
}
# inner hull
innerHull <- function(cx, cy) {
  theta <- seq(-pi, pi, length.out = NLOCS + 1)[1:NLOCS]
  xy <- jcart2cart(data.frame(x = RMIN * cos(theta), y = RMIN * sin(theta)), cx, cy)
  return(list(x = xy$x, y = xy$y))
}
# neighbors of a specific location
neighbors <- function(loc, locs, tiles, bscx, bscy) {
  region <- getRegion(locs, bscx, bscy)
  lpoly <- as.data.frame(tiles[[loc]])
  nn <- which(sapply(tiles, function(t) {
    tpoly <- as.data.frame(t)
    for(idx in 1:nrow(lpoly))
      if(any((tpoly$x - lpoly$x[idx])^2 + (tpoly$y - lpoly$y[idx])^2 < 1e-3))
        return(TRUE)
    return(FALSE)
  }))
  nn <- nn[nn != loc]
  return(as.numeric(nn[region[nn] == region[loc]]))
}
# Checks if a location is part of a scotoma: either none of the trials presented were seen or
# at least one trial was not seen and it is connected to another location with not seen trials
isScotoma <- function(loc, locs, tiles, bscx, bscy) {
  if(locs$level[loc] == 1) return(FALSE)
  if(locs$level[loc] == 0) return(TRUE)
  return(any(locs$level[neighbors(loc, locs, tiles, bscx, bscy)] < 1))
}
# returns all scotomata and their score
scotomaScore <- function(locs, score) {
  if(max(locs$scotoma) == 0) return(data.frame(scotoma = NULL, level = NULL))
  scores <- aggregate(level ~ scotoma, data = locs[locs$scotoma > 0,], function(level) return(sum(1 - level)))
  return(scores[scores$level >= score,])
}
# filter out scotomata that do not reach the threshold score
filterScotomata <- function(locs, score) {
  # filter out the scotomata that do not score high enough
  scores <- scotomaScore(locs, score)
  if(nrow(scores) == 0) locs$scotoma <- 0
  else {
    locs$scotoma[!(locs$scotoma %in% scores$scotoma)] <- 0
    for (idx in 1:nrow(scores))
      locs$scotoma[locs$scotoma == scores$scotoma[idx]] <- idx
  }
  return(locs)
}
# identify and number scotomata and score them
scotomata <- function(locs, bscx, bscy, tiles) {
  # center around the blind spot and sort by radius
  # then sort locations by angle in counter-clockwise
  rphi <- polar(data.frame(x = locs$x - bscx, y = locs$y - bscy))
  idxpos <- which(rphi$phi > 0)
  idxpos <- idxpos[order(rphi$phi[rphi$phi > 0])]
  idxneg <- which(rphi$phi < 0)
  idxneg <- idxneg[order(rphi$phi[rphi$phi < 0])]
  idx <- c(idxpos, idxneg)
  locs <- locs[idx,]
  locs$scotoma <- 0
  tiles <- tiles[idx]
  locidxs <- which(sapply(1:nrow(locs), function(loc) return(isScotoma(loc, locs, tiles, bscx, bscy))))
  if(length(locidxs) == 0) return(locs)
  nscotoma <- 0
  for(loc in locidxs) {
    # if any of its neighbors have already been assigned, then this location and neighbors belong to the same scotoma
    nn <- neighbors(loc, locs, tiles, bscx, bscy)
    nn <- nn[nn %in% locidxs] # keep only damaged locations
    if(length(nn) > 0)
      nnscotoma <- ifelse(max(locs$scotoma[nn]) == 0, 0, min(locs$scotoma[nn][locs$scotoma[nn] > 0]))
    else nnscotoma <- 0
    if(nnscotoma != 0) locs$scotoma[c(loc, nn)] <- nnscotoma
    else { # otherwise it is a new scotoma and all neighbors should be assigned that scotoma number
      nscotoma <- nscotoma + 1
      locs$scotoma[c(loc, nn)] <- nscotoma
    }
  }
  # return back to original position
  locs[idx,] <- locs
  # renumber scotomata if necessary
  sc <- sort(unique(locs$scotoma[locs$scotoma > 0]))
  ss <- 0
  for(s in sc) {
    ss <- ss + 1
    locs$scotoma[locs$scotoma == s] <- ss
  }
  return(locs)
}
# gets the scotoma paths from a prior circle or map test
priorScotomaPaths <- function(subj, locs, score) {
  r <- max(sqrt((locs$x - subj$bscx)^2 + (locs$y - subj$bscy)^2))
  locs$scotoma <- 0
  tiles <- dirichlet(ppp(locs$x, locs$y, setminus.owin(
    owin(poly = circularHull(subj$bscx, subj$bscy, r + OFFSET)),
    owin(poly = innerHull(subj$bscx, subj$bscy)))))$tiles
  locs <- filterScotomata(scotomata(locs, subj$bscx, subj$bscy, tiles), score)
  if(sum(locs$scotoma) == 0) return(NULL)
  paths <- lapply(unique(locs$scotoma[locs$scotoma > 0]), function(scotoma)
    scotomaPaths(locs, subj$bscx, subj$bscy, scotoma))
  paths[sapply(paths, is.null)] <- NULL
  return(list(r = r, paths = paths))
}
# generate the space of test locations
buildSpace <- function(bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, res) {
  if(rmax <= rmin | xmax <= xmin | ymax <= ymin | res <= 0) return(NULL)
  x <- round(seq(xmin, xmax, by = res), 1)
  y <- round(seq(ymax, ymin, by = -res), 1)
  # remove all points in the y axis
  y <- y[y != 0]
  locs <- data.frame(x = rep(x, times = length(y)), y = rep(y, each = length(x)))
  locs$r <- sqrt((locs$x - bscx)^2 + (locs$y - bscy)^2)
  r <- sqrt(locs$x^2 + locs$y^2)
  idx <- locs$r >= rmin & r <= rmax
  if(sum(idx) == 0) return(NULL)
  locs$scotoma <- 0
  return(locs[idx,])
}
# general functions to fit in Jansonius space ...
jfphi <- function(r, phi0, sl) {
  phi <- (phi0 + sl * r) %% 360
  phi[phi > 180] <- phi[phi > 180] - 360
  return(phi)
}
# and its inverse
jfphiinv <- function(phi, phi0, sl) {
  phi[sign(phi0) * phi < 0] <- phi[sign(phi0) * phi < 0] + sign(phi0) * 360
  while(any(diff(sign(sl) * phi) < 0)) {
    idx <- which(diff(sign(sl) * phi) < 0)[1]
    phi[(idx + 1):length(phi)] <- phi[(idx + 1):length(phi)] + sign(sl) * 360
  }
  return((phi - phi0) / sl)
}
# helper to create bundle paths
pathMaker <- function(fit, bscx, bscy) {
  interpolate <- function(jrphi, r) {
    xy <- jcart2cart(cart(jrphi), bscx, bscy)
    xy$x <- xy$x - bscx
    xy$y <- xy$y - bscy
    rphi <- polar(xy)
    jr <- approx(rphi$r, jrphi$r, r, rule = 2)$y
    jr <- jr[!is.na(jr)]
    jr <- jr[jr < fit$rmax]
    rphi <- jcart2cart(cart(data.frame(r = jr, phi = jfphi(jr, fit$phi0, fit$sl))), bscx, bscy)
    return(rphi)
  }
  jr <- seq(RES, RMAX, by = RES)
  jrphi <- data.frame(r = jr, phi = jfphi(jr, fit$phi0, fit$sl))
  regions <- getRegion(cart(jrphi), bscx, bscy)
  idx <- which(regions != regions[1])[1]
  if(!is.na(idx)) jrphi <- jrphi[1:idx,]
  return(function(r) return(interpolate(jrphi, r)))
}
# finds the radius at which a path first changes sign
regionLimit <- function(phi0, sl, bscx, bscy) {
  jr <- seq(RES, RMAX, by = RES)
  xy <- jcart2cart(cart(data.frame(r = jr, phi = jfphi(jr, phi0, sl))), bscx, bscy)
  regions <- getRegion(xy, bscx, bscy)
  idx <- which(regions != regions[1])[1] # take 6 degrees from blind spot as reference
  if(is.na(idx)) return(RMAX)
  else return(jr[idx - 2])
}
# fit in the Jansonius space from points
jfit <- function(xy, bscx, bscy, type, midfit) {
  region <- getRegion(xy, bscx, bscy)[1] # all points should be on the same region
  rphi <- jpolar(xy, bscx, bscy)
  if(region == JREGION[1]) { # superior nasal
    if(type == "mid") sllims <- c(0, Inf)
    if(type == "min") sllims <- c(0, midfit$sl)
    if(type == "max") sllims <- c(midfit$sl, Inf)
    if(type == "mid") philims <- c(60, 180)
    if(type == "min") philims <- c(60, midfit$phi0)
    if(type == "max") philims <- c(midfit$phi0, 180)
  }
  if(region == JREGION[2]) { # inferior nasal
    if(type == "mid") sllims <- c(-Inf, 0)
    if(type == "min") sllims <- c(-Inf, midfit$sl)
    if(type == "max") sllims <- c(midfit$sl, 0)
    if(type == "mid") philims <- c(-179.9, -60)
    if(type == "min") philims <- c(-60, midfit$phi0)
    if(type == "max") philims <- c(midfit$phi0, -60)
  }
  if(region == JREGION[3]) { # superior temporal
    sllims <- c(0, 0)
    if(type == "mid") philims <- c(0, 59.9)
    if(type == "min") philims <- c(0, midfit$phi0)
    if(type == "max") philims <- c(midfit$phi0, 59.9)
  }
  if(region == JREGION[4]) { # inferior temporal
    sllims <- c(0, 0)
    if(type == "mid") philims <- c(-59.9, 0)
    if(type == "min") philims <- c(-59.9, midfit$phi0)
    if(type == "max") philims <- c(midfit$phi0, 0)
  }
  if(nrow(xy) >= MINFITPOINTS) {
    fit <- lm(phi ~ r, data = rphi)$coefficients
    phi0 <- as.numeric(fit[1])
    sl <- as.numeric(fit[2])
  } else {
    fit <- defaultFit(xy, bscx, bscy, type, NULL)
    phi0 <- fit$phi0
    sl <- fit$sl
  }
  if(sl < sllims[1] | sl > sllims[2]) {
    # if wrong slope, then slope = 0
    sl <- sllims[which.min(abs(sl - sllims))]
    phi0 <- mean(rphi$phi) - sl * mean(rphi$r)
  }
  if(phi0 < philims[1] | phi0 > philims[2]) {
    # if wrong phi0, then fall to the closest inside the range and fit slope
    phi0 <- philims[which.min(abs(philims - phi0))]
    sl <- as.numeric(lm(I(phi - phi0) ~ 0 + r, data = rphi)$coefficients)
    if(sl < sllims[1] | sl > sllims[2]) sl <- sllims[which.min(abs(sl - sllims))]
  }
  if(phi0 <= -180 & phi0 > 180) stop(paste("wrong phi:", phi0))
  # set maximum r to where the path crosses the y-axis
  rmax <- regionLimit(phi0, sl, bscx, bscy)
  return(list(phi0 = phi0, sl = sl, rmax = rmax, diff = rphi$phi - jfphi(rphi$r, phi0, sl)))
}
# return fits when there are not enough boundary points for a reasonable estimate
defaultFit <- function(xy, bscx, bscy, type, sl) {
  region <- getRegion(xy, bscx, bscy)[1] # all regions must be equal
  rphi <- jpolar(xy, bscx, bscy)
  if(region == JREGION[1]) { # superior nasal
    sl <- 2
    philims <- c(60, 180)
  }
  if(region == JREGION[2]) { # inferior nasal
    sl <- -2
    philims <- c(-179.9, -60)
  }
  if(region == JREGION[3]) { # superior temporal
    sl <- 0
    philims <- c(0, 59.9)
  }
  if(region == JREGION[4]) { # inferior temporal
    sl <- 0
    philims <- c(-59.9, 0)
  }
  if(nrow(xy) < MINFITPOINTS) {
    if(type == "mid") phi0 <- mean(rphi$phi) - sl * mean(rphi$r)
    if(type == "min") phi0 <- mean(rphi$phi) - sl * mean(rphi$r) - DPHI
    if(type == "max") phi0 <- mean(rphi$phi) - sl * mean(rphi$r) + DPHI
  } else {
    if(type == "mid") phi0 <- mean(rphi$phi) - sl * mean(rphi$r)
    if(type == "min") phi0 <- rphi$phi[which.min(rphi$phi)] - sl * rphi$r[which.min(rphi$phi)]
    if(type == "max") phi0 <- rphi$phi[which.max(rphi$phi)] - sl * rphi$r[which.max(rphi$phi)]
  }
  if(phi0 < philims[1]) phi0 <- philims[1]
  if(phi0 > philims[2]) phi0 <- philims[2]
  fitmax <- regionLimit(phi0, sl, bscx, bscy)
  idx <- which(sign(phi0) != sign(jfphi(rphi$r, phi0, sl)))
  if(length(idx) > 0) {
    if(fitmax < RMIN && any(rphi$r[idx] > fitmax)) {
      sl <- 0
      phi0 <- philims[which.min(abs(philims - phi0))]
      fitmax <- regionLimit(phi0, sl, bscx, bscy)
    }
  }
  fit <- list(phi0 = phi0, sl = sl, rmax = fitmax)
  if(fit$rmax > RMAX) fit$rmax <- RMAX
  fit$diff <- rphi$phi - jfphi(rphi$r, fit$phi0, fit$sl)
  return(fit)
}
# obtain alpha hull for a scotoma
outerPoints <- function(xy) {
  # find endpoints of the Voronoi edges; i.e., boundless extremes
  if(length(unique(xy$x)) == 1 | length(unique(xy$y)) == 1) return(1:nrow(xy))
  dd <- deldir(xy)
  return(unique(c(dd$dirsgs$ind1[dd$dirsgs$bp1], dd$dirsgs$ind2[dd$dirsgs$bp2])))
}
# initial point is the one closest to the center of the blind spot, then
# sort anti-clockwise with respect to the mean of the cloud of points
outerHull <- function(xy, bscx, bscy) {
  rphi <- jpolar(xy, bscx, bscy)
  region <- getRegion(xy, bscx, bscy)[1]
  idxhull <- outerPoints(xy)
  # get points in the perimetry
  xy <- xy[idxhull,]
  xy <- xy[order(atan2(xy$x - mean(xy$x), xy$y - mean(xy$y)), decreasing = TRUE),]
  if(region == JREGION[1] || region == JREGION[2]) idxStart <- which(xy$x == max(xy$x))
  else idxStart <- which(xy$x == min(xy$x))
  idxStart <- idxStart[which.min(rphi$r[idxStart])]
  if(idxStart != 1) xy <- xy[c(idxStart:nrow(xy), 1:(idxStart - 1)),]
  rphi <- jpolar(xy, bscx, bscy)
  w <- as.data.frame(owin(poly = xy)$bdry)
  if(is.empty(w)) w <- xy
  rphih <- jpolar(w, bscx, bscy)
  coeff <- lm(phi ~ r, data = rphih)$coefficients
  idxmin <- rphi$phi - (coeff[1] + coeff[2] * rphi$r) < 0
  idxmax <- rphi$phi - (coeff[1] + coeff[2] * rphi$r) >= 0
  xymin <- xy[idxmin,]
  rphimin <- rphi[idxmin,]
  xymax <- xy[idxmax,]
  rphimax <- rphi[idxmax,]
  if(region == JREGION[1] || region == JREGION[3]) {
    idx <- which(xymax$y == min(xymax$y))
    idx <- sort(c(which(xymax$y > min(xymax$y)), idx[which.min(rphimax$r[idx])]))
    xymax <- xymax[idx,]
    rphimax <- rphimax[idx,]
  } else {
    idx <- which(xymin$y == max(xymin$y))
    idx <- sort(c(which(xymin$y < max(xymin$y)), idx[which.min(rphimin$r[idx])]))
    xymin <- xymin[idx,]
    rphimin <- rphimin[idx,]
  }
  return(list(xymin = xymin, xymax = xymax))
}
# initial point is the one closest to the center of the blind spot, then
# sort anti-clockwise with respect to the mean of the cloud of points
convexHull <- function(locs, bscx, bscy) {
  idxhull <- chull(locs)
  if(sum(lm(y ~ x, data = locs)$residuals^2) < 1e-12) idxhull <- which(!duplicated(locs)) # if they form a straight line
  locs <- locs[idxhull,]
  idxhull <- idxhull[order(atan2(locs$x - mean(locs$x), locs$y - mean(locs$y)), decreasing = TRUE)]
  idxStart <- which.min((locs$x[idxhull] - bscx)^2 + (locs$y[idxhull] - bscy)^2)
  return(c(tail(idxhull, -idxStart), head(idxhull, idxStart)))
}
# returns the minimum and maximum boundary points of the scotoma
boundaryFits <- function(xy, bscx, bscy) {
  if(nrow(xy) < MINFITPOINTS) {
    fitmid <- defaultFit(xy, bscx, bscy, "mid", 0)
    fitmin <- defaultFit(xy, bscx, bscy, "min", 0)
    fitmax <- defaultFit(xy, bscx, bscy, "max", 0)
  } else {
    fitmid <- jfit(xy, bscx, bscy, "mid", NULL) # fit the middle scotoma path
    # find the indices of the locations forming part of the outer hull
    bdry <- outerHull(xy, bscx, bscy)
    fitmin <- jfit(bdry$xymin, bscx, bscy, "min", fitmid)
    fitmax <- jfit(bdry$xymax, bscx, bscy, "max", fitmid)
  }
  fitmid <- averagePath(fitmin, fitmax, bscx, bscy, xy)
  return(list(fitmin = fitmin, fitmid = fitmid, fitmax = fitmax))
}
# Build a polygon delimiting the scotoma
scotomaPolygon <-function(minpath, maxpath, bscx, bscy) {
  r <- seq(RES, RMAX, by = RES)
  xymin <- minpath(r)
  xymax <- maxpath(r)
  polywin <- tryCatch(owin(poly = rbind(xymax[nrow(xymax):1,], xymin)), error = function(e) NULL)
  if(is.null(polywin)) polwiny <- owin(poly = rbind(xymin[nrow(xymin):1,], xymax))
  return(setminus.owin(polywin, owin(poly = innerHull(bscx, bscy))))
}
# returns four functions, one for the average path of the scotoma, one
# each for the edges, and one to generate normal vectors at each point
# of the mid path
scotomaPaths <- function(locs, bscx, bscy, scotoma) {
  # returns a function that computes the linear model of the normal at a point r
  normal <- function(path) {
    r <- seq(RES, RMAX, by = RES)
    nxy <- path(r)
    nxy$r <- sqrt(nxy$x^2 + nxy$y^2)
    nxy$nx <- NA
    nxy$ny <- NA
    for(i in 2:(nrow(nxy) - 1)) {
      dx <- nxy$x[i + 1] - nxy$x[i - 1]
      dy <- nxy$y[i + 1] - nxy$y[i - 1]
      sl <- dy / dx
      nxy$nx[i] <- -sign(dx) * sl / sqrt(1 + sl^2)
      nxy$ny[i] <- sign(dx) / sqrt(1 + sl^2)
    }
    nxy <- nxy[2:(nrow(nxy) - 1),]
    return(function(r) {
      xy <- path(r)
      r <- polar(xy)$r
      nx <- approx(nxy$r, nxy$nx, r, rule = 2)$y
      ny <- approx(nxy$r, nxy$ny, r, rule = 2)$y
      return(data.frame(x = xy$x, y = xy$y, nx = nx, ny = ny))
    })
  }
  # fit minimum and maximum paths
  bdry <- boundaryFits(locs[locs$scotoma == scotoma, c("x", "y")], bscx, bscy)
  fitmin <- bdry$fitmin
  fitmid <- bdry$fitmid
  fitmax <- bdry$fitmax
  if(fitmax$sl != fitmin$sl) rcross <- (fitmin$phi0 - fitmax$phi0) / (fitmax$sl - fitmin$sl)
  else rcross <- 0
  # if min and max paths cross, then set rmax of all paths to the cross point
  if(rcross > 0) {
    fitmid$phi0 <- (fitmin$phi0 + fitmax$phi0) / 2
    fitmid$sl <- (fitmin$sl + fitmax$sl) / 2
    xy <- locs[locs$scotoma == scotoma, c("x", "y")]
    xy$x <- xy$x - bscx
    xy$y <- xy$y - bscy
    rphi <- jpolar(xy, bscx, bscy)
    fitmid$diff <- mean(rphi$phi - jfphi(rphi$r, fitmid$phi0, fitmid$sl))
    fitmid$rmax <- rcross
    if(fitmin$rmax > rcross) fitmin$rmax <- rcross
    if(fitmax$rmax > rcross) fitmax$rmax <- rcross
  }
  minpath <- pathMaker(fitmin, bscx, bscy)
  midpath <- pathMaker(fitmid, bscx, bscy)
  maxpath <- pathMaker(fitmax, bscx, bscy)
  fits <- list(min = fitmin, mid = fitmid, max = fitmax)
  return(list(min = minpath, minnorm = normal(minpath),
              mid = midpath, midnorm = normal(midpath),
              max = maxpath, maxnorm = normal(maxpath),
              fits = fits, poly = scotomaPolygon(minpath, maxpath, bscx, bscy)))
}
# average path between a maximum and a minimum paths
averagePath <- function(fitmin, fitmax, bscx, bscy, xy) {
  fit <- list(phi0 = (fitmin$phi0 + fitmax$phi0) / 2, sl = (fitmin$sl + fitmax$sl) / 2)
  rphi <- jpolar(xy, bscx, bscy)
  fit$rmax <- regionLimit(fit$phi0, fit$sl, bscx, bscy)
  fit$diff <- rphi$phi - jfphi(rphi$r, fit$phi0, fit$sl)
  return(fit)
}
# returns a polygon delimiting the region for each scotoma
extendScotoma <- function(locs, path, bscx, bscy, rmax, resolution, extent) {
  r <- seq(RES, RMAX, by = RES)
  xymin <- path$minnorm(r)
  xymax <- path$maxnorm(r)
  xmin <- xymin$x - extent * xymin$nx
  ymin <- xymin$y - extent * xymin$ny
  xmax <- xymax$x + extent * xymax$nx
  ymax <- xymax$y + extent * xymax$ny
  # if change of sign, then remove
  ymin[sign(xymin$y[which(r >= REFRAD)[1]] * ymin) < 0] <- 0
  ymax[sign(xymax$y[which(r >= REFRAD)[1]] * ymax) < 0] <- 0
  points <- data.frame(x = c(xmin, xmax[length(xmax):1]), y = c(ymin, ymax[length(ymax):1]))
  region <- tryCatch(setminus.owin(intersect.owin(owin(poly = points),
                                                  owin(poly = circularHull(bscx, bscy, rmax + OFFSET))),
                                   owin(poly = innerHull(bscx, bscy))),
                     error = function(e) return(NULL))
  if(is.null(region)) return(rep(FALSE, nrow(locs)))
  return(inside.owin(locs$x, locs$y, region))
}
# get locations within the scotoma + outside but near the edges
locsRegions <- function(locs, paths, bscx, bscy, resolution, extent, rmax) {
  region <- rep(0, nrow(locs))
  regions <- lapply(paths, function(path)
    return(extendScotoma(locs, path, bscx, bscy, rmax, resolution, extent)))
  if(is.null(regions)) return(locs)
  for(reg in 1:length(regions))
    region[regions[[reg]]] <- reg
  return(region)
}
# enface locations: the initial end points for testing segments
enfIniLocs <- function(bscx, bscy, refcx, offset, npts, region) {
  jxaxis <- unique(pathMaker(list(phi0 = 180, sl = 0, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)))
  if(npts == 1) x <- refcx
  else x <- seq(refcx - ENFLEN / 2, refcx + ENFLEN / 2, length.out = npts)
  y <- approx(jxaxis[2:nrow(jxaxis),], xout = x, rule = 2)$y
  if(region == JREGION[1]) y <- y + offset
  else y <- y - offset
  return(data.frame(x = x, y = y))
}
enfEndLocs <- function(bscx, bscy, refcx, fitmid, poly, npts) {
  midpath <- fitmid(seq(RMIN, RMAX, by = RES))
  midpath <- midpath[inside.owin(midpath$x, midpath$y, poly),]
  x <- data.frame(x = midpath$x - refcx, y = midpath$y)$x
  idx <- sapply(seq(min(x), max(x), length.out = npts + 2)[2:(npts + 1)], function(xx) return(which.min(abs(x - xx))))
  return(midpath[idx,])
}
# locations to test nasal step
nasIniLocs <- function(region) {
  angles <- pi / 180 * seq(175, 165, length.out = NASALPTS)
  if(region == "in" | region == "it") angles <- -angles
  return(data.frame(x = NASALRAD * cos(angles), y = NASALRAD * sin(angles)))
}
nasEndLocs <- function(fitmid, region) {
  angles <- seq(175, 165, length.out = NASALPTS)
  if(region == "in" | region == "it") angles <- -angles
  midpath <- fitmid(seq(RES, RMAX, by = RES))
  phi <- polar(data.frame(x = midpath$x, y = midpath$y))$phi
  return(midpath[sapply(angles, function(angle) return(which.min(abs(phi - angle)))),])
}
segmentLocs <- function(region, type, npts, pts0, pts1, resolution, extent)
  return(lapply(1:npts, function(i) {
    by <- resolution / sqrt((pts1$x[i] - pts0$x[i])^2 + (pts1$y[i] - pts0$y[i])^2)
    to <- 1 + extent / sqrt((pts1$x[i] - pts0$x[i])^2 + (pts1$y[i] - pts0$y[i])^2)
    t <- seq((1 - by * floor(1 / by)) / 2, 1, by = by)
    if(length(t) == 1) t <- c(0, 1)
    else {
      t[1] <- 0
      t[length(t)] <- 1
    }
    if(extent >= resolution) t <- c(t, seq(1 + by, to, by = by))
    locs <- data.frame(x = (1 - t) * pts0$x[i] + t * pts1$x[i],
                       y = (1 - t) * pts0$y[i] + t * pts1$y[i],
                       region = region, type = TYPE[4], segment = rep(i, length(t)))
    if(type == TYPE[2]) locs$type[t == 0] <- TYPE[1]
    locs$type[t == 1] <- type
    return(locs)
  }))
# select test locations from segments
enfaceTestLocs <- function(bscx, bscy, priorLocs, paths, refcx, offset, npts, resolution, extent,
                           rmin, rmax, xmin, xmax, ymin, ymax) {
  # for each scotoma
  locs <- do.call(rbind, lapply(1:length(paths), function(scotoma) {
    # gather locations on segments connecting the OCT scotoma to the papillomacular bundle
    locsScotoma <- priorLocs[priorLocs$scotoma == scotoma,]
    region <- getRegion(locsScotoma, bscx, bscy)[1]
    # get the polygon defining the testing region
    # get the mean path
    fitmid <- pathMaker(averagePath(paths[[scotoma]]$fits$min, paths[[scotoma]]$fits$max, bscx, bscy,
                                     priorLocs[priorLocs$scotoma == scotoma,]), bscx, bscy)
    poly <- intersect.owin(paths[[scotoma]]$poly,
                           owin(xrange = c(min(locsScotoma$x), max(locsScotoma$x)),
                                yrange = c(min(locsScotoma$y), max(locsScotoma$y))))
    poly <- union.owin(poly, owin(xrange = c(min(locsScotoma$x), max(locsScotoma$x)), yrange = c(-1000, 1000)))
    pts0 <- enfIniLocs(bscx, bscy, refcx, offset, npts, region)
    pts1 <- enfEndLocs(bscx, bscy, refcx, fitmid, poly, npts)
    locsEnf <- do.call(rbind, segmentLocs(scotoma, TYPE[2], npts, pts0, pts1, resolution, extent))
    # next, gather locations to test nasal step damage
    pts0 <- nasIniLocs(region)
    pts1 <- nasEndLocs(fitmid, region)
    locsNas <- do.call(rbind, segmentLocs(scotoma, TYPE[3], NASALPTS, pts0, pts1, resolution, extent))
    locsNas$segment <- locsNas$segment + max(locsEnf$segment)
    locs <- rbind(locsEnf, locsNas)
    locs$stage <- TYPE[2]
    locs$stage[locs$segment %in% unique(locs$segment[locs$type == TYPE[3]])] <- TYPE[3]
    locs$x <- round(locs$x, 1)
    locs$y <- round(locs$y, 1)
    locs$r <- sqrt((locs$x - bscx)^2 + (locs$y - bscy)^2)
    r <- sqrt(locs$x^2 + locs$y^2)
    idx <- locs$r >= rmin & r <= rmax &
           locs$x >= xmin & locs$x <= xmax &
           locs$y >= ymin & locs$y <= ymax
    return(locs[idx,])
  }))
  return(locs)
}
# computes the area of a test region
regionArea <- function(locs, resolution, region)
  return(ifelse(region == 0, 0, resolution^2 * sum(locs$region == region)))
# computes the area of a scotoma
scotomaArea <- function(locs, resolution, scotoma)
  return(ifelse(scotoma == 0, 0, resolution^2 * sum(locs$scotoma == scotoma)))