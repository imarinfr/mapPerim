RMIN <- 4 # minimum angle in Jansonius modified polar coordinates
RMAX <- 100 # maximum angle
RES <- 0.1 # resolution for rendering the scotoma paths
RESN <- 0.5 # resolution for getting the normal vectors to a scotoma path
NLOCS <- 50 # points for inner and outer circular hulls
OFFSET <- 0.5
MINFITPOINTS <- 5 # minimum number of fits to carry out the fit
DPHI <- 10 # for default edge fit, the difference in phi0
REFRAD  <- 6 # reference radius to check when there is a change of sign in the path fits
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
  paths <- lapply(unique(locs$scotoma[locs$scotoma >0]), function(scotoma)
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
  phi <- sapply(r, function(rr) {
    idx <- c(tail(which(rphi$r <= rr), 1), head(which(rphi$r >= rr), 1))
    if(length(idx) == 1) return(NA)
    if(prod(rphi$phi[idx]) < 0 && diff(rphi$phi[idx]) > 180)
      rphi$phi[idx[2]] <- rphi$phi[idx[2]] - 360 * sign(rphi$phi[idx[2]])
    return(rphi$phi[idx[1]] + diff(rphi$phi[idx]) / diff(rphi$r[idx]) * (rr - rphi$r[idx[1]]))
  })
  return(data.frame(r = r[!is.na(phi)], phi = phi[!is.na(phi)]))
}
# get fit in regular polar coordinates
fphi <- function(r, fit) {
  jr <- seq(RMIN, fit$rmax, by = 0.1)
  xy <- modcartinv(cart(data.frame(r = jr, phi = jfphi(jr, fit$phi0, fit$sl))))
  rphi <- polar(xy)
  idx <- which(diff(rphi$r) <= 0)[1]
  if(!is.na(idx)) rphi <- rphi[1:idx,]
  rphi <- rphi[order(rphi$r),]
  return(interpolate(rphi, r))
}
# finds the radius at which a path first changes sign
zeroCross <- function(phi0, sl, bscy) {
  jr <- seq(RMIN, RMAX, by = 0.1)
  xy <- modcartinv(cart(data.frame(r = jr, phi = jfphi(jr, phi0, sl))))
  jr <- jr[xy$x^2 + xy$y^2 >= REFRAD^2]
  xy <- xy[xy$x^2 + xy$y^2 >= REFRAD^2,]
  xy$y <- xy$y + bscy
  idx <- which(sign(xy$y[1] * xy$y) < 0)[1]
  if(is.na(idx)) return(RMAX)
  if(idx == 1) return(jr[1])
  return(jr[idx - 1])
}
# fit in the Jansonius space from points
jfit <- function(xy, bscx, bscy, mphi0) {
  xy$x <- xy$x - bscx
  xy$y <- xy$y - bscy
  rphi <- jpolar(xy)
  if(nrow(rphi) < 3) {
    phi0 <- mean(rphi$phi)
    sl <- 0
  } else {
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
  }
  return(list(phi0 = phi0, sl = sl, rmax = zeroCross(phi0, sl, bscy),
              diff = rphi$phi - jfphi(rphi$r, phi0, sl)))
}
# return fits when there are not enough boundary points for a reasonable estimate
defaultFit <- function(xy, bscx, bscy, fit, offset) {
  edgefit <- list(phi0 = fit$phi0 + offset, sl = fit$sl)
  edgefit$rmax <- zeroCross(edgefit$phi0, edgefit$sl, bscy)
  rphi <- jpolar(xy)
  edgefit$diff <- rphi$phi - jfphi(rphi$r, edgefit$phi0, edgefit$sl)
  return(edgefit)
}
# obtain alpha hull for a scotoma
alphaHull <- function(xy) {
  alpha <- 2 * max(sqrt((xy$x - mean(xy$x))^2 + (xy$y - mean(xy$y))^2))
  if(alpha > 10) alpha <- 10
  hull <- tryCatch(ahull(xy, alpha = alpha)$ashape.obj$alpha.extremes,
                   error = function(e) return(NULL))
  k <- 0
  while(is.null(hull)) {
    k <- k + 1
    alpha <- alpha + RES
    hull <- tryCatch(ahull(xy, alpha = alpha)$ashape.obj$alpha.extremes,
                     error = function(e) return(NULL))
    if(k > 100) break
  }
  return(hull)
}
# returns the minimum and maximum boundary points of the scotoma
boundaryFits <- function(xy, bscx, bscy, resolution) {
  fit <- jfit(xy, bscx, bscy, 0) # fit the middle scotoma path
  if(nrow(xy) < MINFITPOINTS) {
    fitmin <- defaultFit(xy, bscx, bscy, fit, -DPHI)
    fitmax <- defaultFit(xy, bscx, bscy, fit, DPHI)
  } else {
    # find the indices of the locations forming part of the alpha hull
    idxhull <- alphaHull(xy)
    minbdry <- which(fit$diff[idxhull] < 0)
    maxbdry <- which(fit$diff[idxhull] > 0)
    xymin <- xy[idxhull[minbdry],]
    xymax <- xy[idxhull[maxbdry],]
    if(nrow(xymin) < MINFITPOINTS)
      fitmin <- defaultFit(xymin, bscx, bscy, fit, -DPHI)
    else
      fitmin <- jfit(xymin, bscx, bscy, fit$phi0)
    if(nrow(xymax) < MINFITPOINTS)
      fitmax <- defaultFit(xymax, bscx, bscy, fit, DPHI)
    else
      fitmax <- jfit(xymax, bscx, bscy, fit$phi0)
  }
  # derive mid path
  fitmid <- list(phi0 = (fitmin$phi0 + fitmax$phi0) / 2, sl = (fitmin$sl + fitmax$sl) / 2)
  fitmid$rmax <- zeroCross(fitmid$phi0, fitmid$sl, bscy)
  rphi <- jpolar(xy)
  fitmid$diff <- rphi$phi - (fitmid$phi0 + fitmid$sl * rphi$r)
  return(list(fitmin = fitmin, fitmid = fitmid, fitmax = fitmax))
}
# Build a polygon delimiting the scotoma
scotomaPolygon <-function(minpath, maxpath, bscx, bscy) {
  r <- seq(RMIN, RMAX, by = RES)
  xymin <- minpath(r)
  xymax <- maxpath(r)
  poly <- rbind(xymin, xymax[nrow(xymax):1,])
  return(setminus.owin(owin(poly = poly), owin(poly = innerHull(bscx, bscy))))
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
  # now, derive the mid path as the one that passes through the center of the scotoma
  # and reaches the point where fitmin and fitmax meet.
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
# find the intersection between a normal and an edge
edgeIntersect <- function(xyn, edge, type) { # TODO is this being used at all?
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