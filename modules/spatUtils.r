RMIN <- 4 # minimum angle in Jansonius modified polar coordinates
RMAX <- 100 # maximum angle
RES <- 0.1 # resolution for rendering the scotoma paths
RESN <- 0.5 # resolution for getting the normal vectors to a scotoma path
NLOCS <- 50 # points for inner and outer circular hulls
# convert from polar coordinates centered at the blind spot to Cartesian coordinates
cart <- function(rphi)
  return(data.frame(x = rphi$r * cos(pi / 180 * rphi$phi), y = rphi$r * sin(pi / 180 * rphi$phi)))
# Cartesian to modified Cartesian coordinate following Jansonius
modcart <- function(xy) {
  xy$y <- xy$y + 2
  xy$y[xy$x > -15] <- xy$y[xy$x > -15] - 2 * (xy$x[xy$x > -15] / 15 + 1)^2
  return(xy)
}
# Modified Cartesian to Cartesian coordinate following Jansonius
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
# circular hull
circularHull <- function(r) {
  theta <- seq(-pi, pi, length.out = NLOCS + 1)[1:NLOCS]
  return(list(x = r * cos(theta), y = r * sin(theta)))
}
# inner hull
innerHull <- function() {
  theta <- seq(-pi, pi, length.out = NLOCS + 1)[1:NLOCS]
  xy <- modcartinv(data.frame(x = RMIN * cos(theta), y = RMIN * sin(theta)))
  return(list(x = xy$x, y = xy$y))
}
#
# neighbors of a specific location
neighbors <- function(loc, locs, tiles) {
  lpoly <- as.data.frame(tiles[[loc]])
  nn <- which(sapply(tiles, function(t) {
    tpoly <- as.data.frame(t)
    for(idx in 1:nrow(lpoly))
      if(any((tpoly$x - lpoly$x[idx])^2 + (tpoly$y - lpoly$y[idx])^2 < 1e-3))
        return(TRUE)
    return(FALSE)
  }))
  nn <- nn[nn != loc]
  return(as.numeric(nn[sign(locs$y[nn]) == sign(locs$y[loc])]))
}
# Checks if a location is part of a scotoma: either none of the trials presented were seen or
# at least one trial was not seen and it is connected to another location with not seen trials
isScotoma <- function(loc, locs, tiles) {
  if(locs$level[loc] == 1) return(FALSE)
  if(locs$level[loc] == 0) return(TRUE)
  return(any(locs$level[neighbors(loc, locs, tiles)] < 1))
}
# returns all scotomata and their score
scotomaScore <- function(locs, score) {
  if(max(locs$scotoma) == 0) return(data.frame(scotoma = NULL, level = NULL))
  scores <- aggregate(level ~ scotoma, data = locs[locs$scotoma > 0,], function(level) return(sum(1 - level)))
  return(scores[scores$level > score,])
}
# filter out scotomata that do not reach the threshold score
filterScotomata <- function(locs, score) {
  # filter out the scotomata that do not score high enough
  scores <- scotomaScore(locs, score)
  if(nrow(scores) == 0) locs$scotoma <- 0
  else {
    locs$scotoma[locs$scotoma < min(scores$scotoma)] <- 0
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
  tiles <- tiles[idx]
  locs$scotoma <- 0
  locidxs <- which(sapply(1:nrow(locs), function(loc) return(isScotoma(loc, locs, tiles))))
  if(length(locidxs) == 0) return(locs)
  nscotoma <- 0
  for(loc in locidxs) {
    if(locs$scotoma[loc] != 0) next # already assigned to a scotoma
    # if any of its neighbors have already been assigned, then this location and neighbors belong to the same scotoma
    nn <-  neighbors(loc, locs, tiles)
    nn <- nn[nn %in% locidxs] # keep only damaged locations
    if(length(nn) > 0) nnscotoma <- max(locs$scotoma[nn])
    else nnscotoma <- 0
    if(nnscotoma != 0) locs$scotoma[c(loc, nn)] <- nnscotoma
    else { # otherwise it is a new scotoma and all neighbors should be assigned that scotoma number
      nscotoma <- nscotoma + 1
      locs$scotoma[c(loc, nn)] <- nscotoma
    }
  }
  # count scotomata, if less than 4 points, then remove
  locs$scotoma[locs$scotoma %in% which(table(locs$scotoma[locs$scotoma > 0]) < 4)] <- 0
  # renumber if required
  uscotoma <- unique(locs$scotoma[locs$scotoma > 0])
  if(length(uscotoma) > 0) for(scotoma in 1:length(uscotoma))
    locs$scotoma[locs$scotoma == uscotoma[scotoma]] <- scotoma
  # sort back to top-down left-right criterion
  locs <- locs[order(locs$x),]
  locs <- locs[order(locs$y, decreasing = TRUE),]
  return(locs)
}
# gets the scotoma paths from a prior circle or maptest
priorScotomaPaths <- function(subj, locs, score, resolution) {
  locs$x <- locs$x - subj$bscx
  locs$y <- locs$y - subj$bscy
  r <- max(sqrt(locs$x^2 + locs$y^2))
  locs$scotoma <- 0
  tiles <- dirichlet(ppp(locs$x, locs$y, setminus.owin(
    owin(poly = circularHull(r + resolution)), owin(poly = innerHull()))))$tiles
  locidxs <- which(sapply(1:nrow(locs), function(loc) return(isScotoma(loc, locs, tiles))))
  if(length(locidxs) == 0) return(NULL)
  nscotoma <- 0
  for(loc in locidxs) {
    if(locs$scotoma[loc] != 0) next # already assigned to a scotoma
    # if any of its neighbors have already been assigned, then this location and neighbors belong to the same scotoma
    nn <-  neighbors(loc, locs, tiles)
    nn <- nn[nn %in% locidxs] # keep only damaged locations
    if(length(nn) > 0) nnscotoma <- max(locs$scotoma[nn])
    else nnscotoma <- 0
    if(nnscotoma != 0) locs$scotoma[c(loc, nn)] <- nnscotoma
    else { # otherwise it is a new scotoma and all neighbors should be assigned that scotoma number
      nscotoma <- nscotoma + 1
      locs$scotoma[c(loc, nn)] <- nscotoma
    }
  }
  locs <- filterScotomata(scotomata(locs, 0, 0, tiles), score)
  if(sum(locs$scotoma) == 0) return(NULL)
  paths <- lapply(1:max(locs$scotoma), function(scotoma) scotomaPaths(locs, 0, 0, scotoma, resolution))
  paths[sapply(paths, is.null)] <- NULL
  return(list(r = r, paths = paths))
}
# generate the space of test locations
buildSpace <- function(bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, res) {
  if(rmax <= rmin | xmax <= xmin | ymax <= ymin | res <= 0) return(NULL)
  x <- seq(xmin, xmax, by = res)
  y <- seq(ymax, ymin, by = -res)
  # remove all points in the y axis
  y <- y[y != 0]
  locs <- data.frame(x = rep(x, times = length(y)), y = rep(y, each = length(x)))
  locs$r <- sqrt((locs$x - bscx)^2 + (locs$y - bscy)^2)
  idx <- locs$r >= rmin & locs$r <= rmax
  if(sum(idx) == 0) return(NULL)
  locs$scotoma <- 0
  return(locs[idx,])
}
# general function to fit in Jansonius space
jfphi <- function(r, phi0, sl) {
  r <- r - RMIN
  r[r < 0] <- 0
  return(phi0 + sl * r)
}
# interpolate angles
interpolate <- function(rphi, r) {
  rphi <- rphi[order(rphi$r),]
  phi <- sapply(r, function(rr) {
    idx <- c(tail(which(rphi$r <= rr), 1), head(which(rphi$r >= rr), 1))
    if(length(idx) == 1) return(NA)
    if(prod(rphi$phi[idx]) < 0) {
      rphi$phi[idx[2]] <- rphi$phi[idx[2]] - 360 * sign(rphi$phi[idx[2]])
    }
    return(rphi$phi[idx[1]] + diff(rphi$phi[idx]) / diff(rphi$r[idx]) * (rr - rphi$r[idx[1]]))
  })
  return(data.frame(r = r[!is.na(phi)], phi = phi[!is.na(phi)]))
}
# get fit in regular polar coordinates
fphi <- function(r, fit) {
  jr <- seq(RMIN, fit$rmax, by = 0.1)
  xy <- modcartinv(cart(data.frame(r = jr, phi = jfphi(jr, fit$phi0, fit$sl))))
  return(interpolate(polar(xy), r))
}
# finds the radius at which a path first changes sign
zeroCross <- function(phi0, sl, bscy) {
  r <- seq(RMIN, RMAX, by = 0.1)
  xy <- modcartinv(cart(data.frame(r = r, phi = jfphi(r, phi0, sl))))
  xy$y <- xy$y + bscy
  idx <- which(sign(xy$y[1] * xy$y) < 0)[1]
  if(is.na(idx)) return(RMAX)
  if(idx == 1) return(r[1])
  return(jpolar(data.frame(x = approx(xy$y[(idx - 1):idx], xy$x[(idx - 1):idx], xout = 0)$y, y = 0))$r)
}
# fit in the Jansonius space from points
jfit <- function(xy, mphi0, bscy) {
  rphi <- jpolar(xy)
  # get hemifield
  if(mean(xy$y) > 0) {
    phi0 <- 90
    philims <- c(mphi0, 180)
    rphi$phi[rphi$phi < 0] <- rphi$phi[rphi$phi < 0] + 360
  } else {
    phi0 <- -90
    philims <- c(-180, mphi0)
    rphi$phi[rphi$phi > 0] <- rphi$phi[rphi$phi > 0] - 360
  }
  cost <- function(par) sum((rphi$phi - jfphi(rphi$r, par[1], par[2]))^2)
  fit <- optim(c(phi0, 0), cost, method = "L-BFGS-B",
               lower = c(philims[1], -Inf), upper = c(philims[2], Inf))$par
  phi0 <- fit[1]
  sl <- fit[2]
  return(list(phi0 = phi0, sl = sl, rmax = zeroCross(phi0, sl, bscy),
              diff = rphi$phi - jfphi(rphi$r, phi0, sl)))
}
# returns the minimum and maximum boundary points of the scotoma
boundaryFits <-function(xy, bscy, resolution) {
  poly <- convexhull(ppp(xy$x, xy$y,
                         owin(xrange = c(min(xy$x), max(xy$x)),
                              yrange = c(min(xy$y), max(xy$y)))))
  fit <- jfit(xy, 0, bscy)
  xymin <- xy[fit$diff < 0,]
  xymax <- xy[fit$diff > 0,]
  minbdry <- which(abs(bdist.points(ppp(xymin$x, xymin$y, poly))) < resolution)
  maxbdry <- which(abs(bdist.points(ppp(xymax$x, xymax$y, poly))) < resolution)
  # patch: if only one point is selected add the previous one
  if(length(minbdry) == 1 && minbdry > 1) minbdry <- c(minbdry - 1, minbdry)
  if(length(maxbdry) == 1 && maxbdry > 1) maxbdry <- c(maxbdry - 1, maxbdry)
  return(list(fitmin = jfit(xymin[minbdry,], fit$phi0, bscy),
              fitmax = jfit(xymax[maxbdry,], fit$phi0, bscy)))
}
# Build a polygon delimiting the scotoma
scotomaPolygon <-function(minpath, maxpath) {
  r <- seq(RMIN, RMAX, by = RES)
  xymin <- minpath(r)
  xymax <- maxpath(r)
  xymax <- xymax[order(xymax$x),]
  poly <- data.frame(x = c(xymin$x, xymax$x), y = c(xymin$y, xymax$y))
  return(owin(poly = poly))
}
# returns four functions, one for the average path of the scotoma, one
# each for the edges, and one to generate normal vectors at each point
# of the mid path
scotomaPaths <- function(locs, bscx, bscy, scotoma, resolution) {
  # helper to create mean and edge paths
  pathMaker <- function(fit)
    return(function(r) return(cart(fphi(r, fit))))
  # returns a function that computes the linear model of the normal at a point r
  normal <- function(fit, path) {
    r <- seq(RMIN, RMAX, by = RES)
    nxy <- cart(fphi(r, fit))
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
      nx <- approx(nxy$r, nxy$nx, r, yleft = nxy$nx[1], yright = nxy$nx[length(nxy$nx)])$y
      ny <- approx(nxy$r, nxy$ny, r, yleft = nxy$ny[1], yright = nxy$ny[length(nxy$ny)])$y
      return(data.frame(x = xy$x, y = xy$y, nx = nx, ny = ny))
    })
  }
  locs <- locs[locs$scotoma == scotoma, c("x", "y")]
  locs$x <- locs$x - bscx
  locs$y <- locs$y - bscy
  # fit minimum and maximum paths
  bdry <- boundaryFits(locs, bscy, resolution)
  fitmin <- bdry$fitmin
  fitmax <- bdry$fitmax
  rcross <- (fitmin$phi0 - fitmax$phi0) / (fitmax$sl - fitmin$sl) + RMIN
  if(rcross <= RMIN) rcross <- RMAX
  # now, derive the mid path as the one that passes through the center of the scotoma
  # and reaches the point where fitmin and fitmax meet.
  if(rcross > 0) {
    if(fitmin$rmax > rcross) fitmin$rmax <- rcross
    if(fitmax$rmax > rcross) fitmax$rmax <- rcross
  }
  minpath <- pathMaker(fitmin)
  maxpath <- pathMaker(fitmax)
  fits <- list(min = fitmin, max = fitmax)
  return(list(min = minpath, minnorm = normal(fitmin, minpath),
              max = maxpath, maxnorm = normal(fitmax, maxpath),
              fits = fits, poly = scotomaPolygon(minpath, maxpath)))
}
# find the intersection between a normal and an edge
edgeIntersect <- function(xyn, edge, type) {
  sl <- xyn$ny / xyn$nx
  int <- xyn$y - sl * xyn$x
  fn <- function(d) 
    return(polar(modcart(data.frame(x = xyn$x + d * xyn$nx,
                                    y = xyn$y + d * xyn$ny))))
  d <- function(dist) {
    rphi <- fn(dist)
    dif <- edge$int + edge$sl * rphi$r - rphi$phi
    return(ifelse(abs(dif) < 180, dif, sign(dif) * (abs(dif) - 360)))
  }
  dsearch <- 0:10
  if(type == "max") s <- 1 # sign
  else s<- -1
  idx <- which(diff(sign(d(s * dsearch))) != 0)
  if(length(idx) == 0) return(NA)
  idx <- idx[1]
  dsearch <- seq(dsearch[idx], dsearch[idx + 1], by = 0.1)
  idx <- which(diff(sign(d(s * dsearch))) != 0)[1]
  dsearch <- seq(dsearch[idx], dsearch[idx + 1], by = 0.01)
  return(s * dsearch[which.min(abs(d(s * dsearch)))])
}
# returns a polygon delimiting the region for each scotoma
extendScotoma <- function(locs, path, rmax, resolution, extent) {
  r <- seq(RMIN, RMAX, by = RES)
  xymin <- path$minnorm(r)
  xymax <- path$maxnorm(r)
  xmin <- xymin$x - extent * xymin$nx
  ymin <- xymin$y - extent * xymin$ny
  xmax <- xymax$x + extent * xymax$nx
  ymax <- xymax$y + extent * xymax$ny
  # if change of sign, then remove
  ymin[sign(xymin$y[1] * ymin) < 0] <- 0
  ymax[sign(xymax$y[1] * ymax) < 0] <- 0
  points <- data.frame(x = c(xmin, xmax[length(xmax):1]), y = c(ymin, ymax[length(ymax):1]))
  region <- tryCatch(setminus.owin(intersect.owin(owin(poly = points),
                                                  owin(poly = circularHull(rmax + resolution))),
                                   owin(poly = innerHull())),
                     error = function(e) return(NULL))
  if(is.null(region)) return(rep(FALSE, nrow(locs)))
  return(inside.owin(locs$x, locs$y, region))
}
# get locations within the scotoma + outside but near the edges
locsRegions <- function(locs, paths, bscx, bscy, resolution, extent, rmax) {
  locs$x <- locs$x - bscx
  locs$y <- locs$y - bscy
  region <- rep(0, nrow(locs))
  regions <- lapply(paths, function(path) return(extendScotoma(locs, path, rmax, resolution, extent)))
  if(is.null(regions)) return(locs)
  for(reg in 1:length(regions))
    region[regions[[reg]]] <- reg
  return(region)
}
# computes the area of a test region
regionArea <- function(locs, resolution, region)
  return(ifelse(region == 0, 0, resolution^2 * sum(locs$region == region)))
# computes the area of a scotoma
scotomaArea <- function(locs, resolution, scotoma)
  return(ifelse(scotoma == 0, 0, resolution^2 * sum(locs$scotoma == scotoma)))