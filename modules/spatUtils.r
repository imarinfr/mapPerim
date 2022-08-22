RMIN <- 4 # minimum angle in Jansonius modified polar coordinates
RMAX <- 100 # maximum angle
RES <- 0.1 # resolution for rendering the scotoma paths
RESN <- 0.5 # resolution for getting the normal vectors to a scotoma path
NLOCS <- 50 # points for inner and outer circular hulls
OFFSET <- 0.5
MINFITPOINTS <- 5 # minimum number of fits to carry out the fit
DPHI <- 10 # for default edge fit, the difference in phi0
REFRAD  <- 5 # reference radius to check when there is a change of sign in the path fits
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
circularHull <- function(cx, cy, r) {
  theta <- seq(-pi, pi, length.out = NLOCS + 1)[1:NLOCS]
  return(list(x = cx + r * cos(theta), y = cy + r * sin(theta)))
}
# inner hull
innerHull <- function(cx, cy) {
  theta <- seq(-pi, pi, length.out = NLOCS + 1)[1:NLOCS]
  xy <- modcartinv(data.frame(x = RMIN * cos(theta), y = RMIN * sin(theta)))
  return(list(x = cx + xy$x, y = cy + xy$y))
}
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
  tiles <- tiles[idx]
  locs$scotoma <- 0
  locidxs <- which(sapply(1:nrow(locs), function(loc) return(isScotoma(loc, locs, tiles))))
  if(length(locidxs) == 0) return(locs)
  nscotoma <- 0
  for(loc in locidxs) {
    # if any of its neighbors have already been assigned, then this location and neighbors belong to the same scotoma
    nn <-  neighbors(loc, locs, tiles)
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
  return(locs)
}
# gets the scotoma paths from a prior circle or map test
priorScotomaPaths <- function(subj, locs, score, resolution) {
  r <- max(sqrt((locs$x - subj$bscx)^2 + (locs$y - subj$bscy)^2))
  locs$scotoma <- 0
  tiles <- dirichlet(ppp(locs$x, locs$y, setminus.owin(
    owin(poly = circularHull(subj$bscx, subj$bscy, r + OFFSET)),
    owin(poly = innerHull(subj$bscx, subj$bscy)))))$tiles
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
  locs <- filterScotomata(scotomata(locs, subj$bscx, subj$bscy, tiles), score)
  if(sum(locs$scotoma) == 0) return(NULL)
  paths <- lapply(unique(locs$scotoma[locs$scotoma > 0]), function(scotoma)
    scotomaPaths(locs, subj$bscx, subj$bscy, scotoma, resolution))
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
  r <- sqrt(locs$x^2 + locs$y^2)
  idx <- r >= rmin & r <= rmax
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
  phi <- sapply(r, function(rr) {
    idx <- c(tail(which(rphi$r <= rr), 1), head(which(rphi$r >= rr), 1))
    if(length(idx) == 1) return(NA)
    if(prod(rphi$phi[idx]) < 0 && abs(diff(rphi$phi[idx])) > 180)
      rphi$phi[idx[2]] <- rphi$phi[idx[2]] - 360 * sign(rphi$phi[idx[2]])
    return(rphi$phi[idx[1]] + diff(rphi$phi[idx]) / diff(rphi$r[idx]) * (rr - rphi$r[idx[1]]))
  })
  r <- r[!is.na(phi)]
  phi <- phi[!is.na(phi)]
  phi[phi <= -180] <- phi[phi < -180] + 360
  phi[phi > 180] <- phi[phi > 180] - 360
  return(data.frame(r = r, phi = phi))
}
# get fit in regular polar coordinates
fphi <- function(r, fit) {
  jr <- seq(RMIN, fit$rmax, by = RES)
  xy <- modcartinv(cart(data.frame(r = jr, phi = jfphi(jr, fit$phi0, fit$sl))))
  rphi <- polar(xy)
  idx <- which(diff(rphi$r) < 0)
  if(length(idx) > 0) rphi <- rphi[1:idx[1],]
  rphi[diff(rphi$r) >= 0,]
  return(interpolate(rphi, r))
}
# finds the radius at which a path first changes sign
zeroCross <- function(phi0, sl, bscy) {
  jr <- seq(RMIN, RMAX, by = RES)
  xy <- modcartinv(cart(data.frame(r = jr, phi = jfphi(jr, phi0, sl))))
  jr <- jr[xy$x^2 + xy$y^2 > REFRAD^2]
  xy <- xy[xy$x^2 + xy$y^2 > REFRAD^2,]
  xy$y <- xy$y + bscy
  idx <- which(sign(xy$y[1] * xy$y) < 0)[1]
  if(is.na(idx)) return(RMAX)
  if(idx == 1) return(jr[1])
  return(jr[idx - 1])
}
# make sure there are no change in sign in angle for fits
psiFitSign <- function(rphi) {
  if(nrow(rphi) == 1) return(rphi)
  idx <- order(rphi$r)
  rphi <- rphi[idx,]
  rphi$phi[2:length(rphi$phi)] <- sapply(2:length(rphi$phi), function(i) {
    if(rphi$phi[1] * rphi$phi[i] < 0) {
      if(rphi$phi[1] > 0) return(rphi$phi[i] + 360)
      else return(rphi$phi[i] - 360)
    } else return(rphi$phi[i])
  })
  # need to preserve the original order
  rphi[idx,] <- rphi
  return(rphi)
}
# fit in the Jansonius space from points
jfit <- function(xy, bscx, bscy, msl0, mphi0) {
  xy$x <- xy$x - bscx
  xy$y <- xy$y - bscy
  rphi <- psiFitSign(jpolar(xy))
  if(nrow(rphi) < 3) {
    phi0 <- mean(rphi$phi)
    sl <- 0
  } else {
    if(msl0 == 0) sllims <- c(-Inf, Inf)
    if(msl0 > 0) sllims <- c(0, Inf)
    if(msl0 < 0) sllims <- c(-Inf, 0)
    # get hemifield
    if(mean(rphi$phi) > 0) {
      philims <- c(0, 180)
      rphi$phi[rphi$phi < 0] <- rphi$phi[rphi$phi < 0] + 360
    } else {
      philims <- c(-180, 0)
      rphi$phi[rphi$phi > 0] <- rphi$phi[rphi$phi > 0] - 360
    }
    cost <- function(par) sum((rphi$phi - jfphi(rphi$r, par[1], par[2]))^2)
    fit <- optim(c(mphi0, msl0), cost, method = "L-BFGS-B",
                 lower = c(philims[1], sllims[1]), upper = c(philims[2], sllims[2]))$par
    phi0 <- fit[1]
    sl <- fit[2]
  }
  # set maximum r to where the path crosses the y-axis ...
  rmax <- zeroCross(phi0, sl, bscy)
  # or at the end of the first cycle
  jr <- seq(RMIN, rmax, by = RES)
  rphifit <- polar(modcartinv(cart(data.frame(r = jr, phi = jfphi(jr, phi0, sl)))))
  idx <- which(rphifit$r[2:length(rphifit$r)] >= REFRAD & abs(diff(rphifit$phi)) > 180)
  if(length(idx) > 0 && rmax > rphifit$r[idx[1]]) rmax <- rphifit$r[idx[1]]
  return(list(phi0 = phi0, sl = sl, rmax = rmax, diff = rphi$phi - jfphi(rphi$r, phi0, sl)))
}
# return fits when there are not enough boundary points for a reasonable estimate
defaultFit <- function(xy, bscx, bscy, fit, phi0) {
  xy$x <- xy$x - bscx
  xy$y <- xy$y - bscy
  rphi <- psiFitSign(jpolar(xy))
  # if not set, then calculate
  if(is.null(phi0)) phi0 <- mean(rphi$phi) - fit$sl * (mean(rphi$r) - RMIN)
  edgefit <- list(phi0 = phi0, sl = fit$sl)
  # set maximum r to where the path crosses the y-axis ...
  edgefit$rmax <- zeroCross(edgefit$phi0, edgefit$sl, bscy)
  edgefit$diff <- rphi$phi - jfphi(rphi$r, edgefit$phi0, edgefit$sl)
  return(edgefit)
}
# obtain alpha hull for a scotoma
outerHull <- function(xy) {
  # find endpoints of the Voronoi edges; i.e., boundless extremes
  dd <- deldir(xy)
  return(c(dd$dirsgs$ind1[dd$dirsgs$bp1], dd$dirsgs$ind2[dd$dirsgs$bp2]))
}
# returns the minimum and maximum boundary points of the scotoma
boundaryFits <- function(xy, bscx, bscy, resolution) {
  fitmid <- jfit(xy, bscx, bscy, 0, 0) # fit the middle scotoma path
  if(nrow(xy) < MINFITPOINTS) {
    fitmin <- defaultFit(xy, bscx, bscy, fitmid, fitmid$phi0 - DPHI)
    fitmax <- defaultFit(xy, bscx, bscy, fitmid, fitmid$phi0 + DPHI)
  } else {
    # find the indices of the locations forming part of the alpha hull
    idxhull <- outerHull(xy)
    minbdry <- which(fitmid$diff[idxhull] < 0)
    maxbdry <- which(fitmid$diff[idxhull] > 0)
    xymin <- xy[idxhull[minbdry],]
    xymax <- xy[idxhull[maxbdry],]
    if(nrow(xymin) < MINFITPOINTS)
      fitmin <- defaultFit(xymin, bscx, bscy, fitmid, NULL)
    else
      fitmin <- jfit(xymin, bscx, bscy, fitmid$sl, fitmid$phi0)
    if(nrow(xymax) < MINFITPOINTS)
      fitmax <- defaultFit(xymax, bscx, bscy, fitmid, NULL)
    else
      fitmax <- jfit(xymax, bscx, bscy, fitmid$sl, fitmid$phi0)
  }
  return(list(fitmin = fitmin, fitmid = fitmid, fitmax = fitmax))
}
# Build a polygon delimiting the scotoma
scotomaPolygon <-function(minpath, maxpath, bscx, bscy) {
  r <- seq(RMIN, RMAX, by = RES)
  xymin <- minpath(r)
  xymax <- maxpath(r)
  polywin <- tryCatch(owin(poly = rbind(xymax[nrow(xymax):1,], xymin)), error = function(e) NULL)
  if(is.null(polywin)) polwiny <- owin(poly = rbind(xymin[nrow(xymin):1,], xymax))
  return(setminus.owin(polywin, owin(poly = innerHull(bscx, bscy))))
}
# returns four functions, one for the average path of the scotoma, one
# each for the edges, and one to generate normal vectors at each point
# of the mid path
scotomaPaths <- function(locs, bscx, bscy, scotoma, resolution) {
  # helper to create min and max scotoma paths
  pathMaker <- function(fit, bscx, bscy)
    return(function(r) {
      xy <- cart(fphi(r, fit))
      xy$x <- xy$x + bscx
      xy$y <- xy$y + bscy
      return(xy)
    })
  # returns a function that computes the linear model of the normal at a point r
  normal <- function(path) {
    r <- seq(RMIN, RMAX, by = RES)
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
      nx <- approx(nxy$r, nxy$nx, r, yleft = nxy$nx[1], yright = nxy$nx[length(nxy$nx)])$y
      ny <- approx(nxy$r, nxy$ny, r, yleft = nxy$ny[1], yright = nxy$ny[length(nxy$ny)])$y
      return(data.frame(x = xy$x, y = xy$y, nx = nx, ny = ny))
    })
  }
  # fit minimum and maximum paths
  bdry <- boundaryFits(locs[locs$scotoma == scotoma, c("x", "y")], bscx, bscy, resolution)
  fitmin <- bdry$fitmin
  fitmid <- bdry$fitmid
  fitmax <- bdry$fitmax
  rcross <- (fitmin$phi0 - fitmax$phi0) / (fitmax$sl - fitmin$sl) + RMIN
  if(rcross <= RMIN) rcross <- RMAX
  # if min and max paths cross, then set rmax of all paths to the cross point
  if(rcross > 0) {
    if(fitmin$rmax > rcross) fitmin$rmax <- rcross
    if(fitmid$rmax > rcross) fitmid$rmax <- rcross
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
# returns a polygon delimiting the region for each scotoma
extendScotoma <- function(locs, path, bscx, bscy, rmax, resolution, extent) {
  r <- seq(RMIN, RMAX, by = RES)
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
# computes the area of a test region
regionArea <- function(locs, resolution, region)
  return(ifelse(region == 0, 0, resolution^2 * sum(locs$region == region)))
# computes the area of a scotoma
scotomaArea <- function(locs, resolution, scotoma)
  return(ifelse(scotoma == 0, 0, resolution^2 * sum(locs$scotoma == scotoma)))