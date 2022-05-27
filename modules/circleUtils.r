# generate test locations for height estimate
generateHeightTestLocations <- function(size, est) {
  r <- 6
  ang <- pi / 180 * c(0, 180, 90, 270, 45, 135, 225, 315)
  return(data.frame(x = round(r * cos(ang), 2), y = round(r * sin(ang), 2),
                    size = size, db = est))
}
# generate test locations for height estimate
generateCircleTestLocations <- function(r1, r2, r3, n1, n2, n3, s1, s2, s3, bsx, bsy, age, ddb) {
  # we generate locations on a polygon with separation approx sep between points
  ang1 <- seq(-pi, pi, length.out = n1 + 1)[1:n1]
  ang2 <- seq(-pi, pi, length.out = n2 + 1)[1:n2]
  ang3 <- seq(-pi, pi, length.out = n1 + 1)[1:n3]
  x <- round(c(r1 * cos(ang1), r2 * cos(ang2), r3 * cos(ang3)) + bsx, 2)
  y <- round(c(r1 * sin(ang1), r2 * sin(ang2), r3 * sin(ang3)) + bsy, 2)
  locs <- data.frame(x = x, y = y, size = c(rep(s1, n1), rep(s2, n2), rep(s3, n3)))
  return(getMeanNormalSensitivity(locs, age, ddb))
}
# get mean normal sensitivity
getMeanNormalSensitivity <- function(locs, age, ddb) {
  coords <- locmaps$p24d2$coord
  coords$s <- c(normvals$sunyiu_24d2$agem$model(age))
  coords <- coords[!is.na(coords$s),]
  x <- sort(coords$x)
  y <- sort(coords$y)
  mgrid <- meshgrid(x, y)
  s <- matrix(NA, nrow = length(x), ncol = length(y))
  for(i in 1:length(x)) for(j in 1:length(y)) {
    idx <- which(coords$x == x[i] & coords$y == y[j])
    if(length(idx) > 0) s[i,j] <- coords$s[idx]
  }
  locs$db <- interp2(x, y, s, locs$x, locs$y, method = "linear")
  idx <- which(is.na(locs$db))
  if(length(idx) > 0) for(i in idx)
    locs$db[i] <- coords$s[which.min((locs$x[i] - coords$x)^2 + (locs$y[i] - coords$y)^2)]
  locs$db <- round(locs$db + ddb, 1)
  return(locs)
}
# send generated circle locations
sendCircleLocs <- function(locs) {
  msg <- paste(c(nrow(locs), locs$x, locs$y, locs$size, locs$db), collapse = " ")
  ShinySender$push(title = "locs", message = msg)
}
# parse results
parseCircleResults <- function(received, tt, tp) {
  x <- as.numeric(received[1])
  y <- as.numeric(received[2])
  seen <- as.logical(received[3])
  time <- as.numeric(received[4])
  done <- as.logical(received[5])
  trackEvents <- ifelse(appParams$machine == "Compass", as.numeric(received[6]), NA)
  motorFails <- ifelse(appParams$machine == "Compass", as.numeric(received[7]), NA)
  pupild <- ifelse(appParams$machine == "Compass", as.numeric(received[8]), NA)
  onset <- received[9]
  return(data.frame(x = x, y = y, seen = seen, time = time, done = done,
                    trackEvents = trackEvents, motorFails = motorFails,
                    pupild = pupild, tt = tt, tp = tp, onset = onset))
}
# plot results from circle perimetry
circlePlot <- function(res, patient, eye) {
  ptcex <- 1
  if(is.na(eye)) eye <- "R" # default, but once initialized, then the correct eye will be used
  if(eye == "R") {
    bscx <- patient$odbscx
    bscy <- patient$odbscy
  } else {
    bscx <- -patient$osbscx
    bscy <- patient$osbscy
  }
  templateCirclePlot(eye)
  points(bscx, bscy, pch = 21, cex = 3 * ptcex, col = "gray75", bg = "gray75")
  if(!is.null(res)) {
    # show current result
    if(eye == "L") res$x <- -res$x
    points(res$x[res$seen], res$y[res$seen], pch = 21, cex = ptcex, col = "black", bg = "white")
    points(res$x[!res$seen], res$y[!res$seen], pch = 21, cex = ptcex, col = "black", bg = "black")
  }
}
# template of the plot to show
templateCirclePlot <- function(eye, expf = 1.05, lty = 1, lwd = 1,
                           bg = "white", ps = 9, linCol = "lightgray",
                           new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "R") xlim <- c(-5, 30)
  else xlim <- c(-30, 5)
  ylim <- c(-20, 15)
  r <- 30
  plot(0, 0, typ = "n", xlim = expf * xlim, ylim = expf * ylim, asp = 1,
       axes = FALSE, ann = FALSE, bty = "n")
  lines(c(xlim[1], -rad), c(0, 0), col = linCol, lty = lty, lwd = lwd)
  lines(c(rad, xlim[2]), c(0, 0), col = linCol, lty = lty, lwd = lwd)
  lines(c(0, 0), c(ylim[1], -rad), col = linCol, lty = lty, lwd = lwd)
  lines(c(0, 0), c(rad, ylim[2]), col = linCol, lty = lty, lwd = lwd)
  text(expf * xlim[1], 0, xlim[1], adj = c(1, 0.5), col = linCol)
  text(expf * xlim[2], 0, xlim[2], adj = c(0, 0.5), col = linCol)
  text(0, expf * ylim[1], ylim[1], adj = c(0.5, 1), col = linCol)
  text(0, expf * ylim[2], ylim[2], adj = c(0.5, 0), col = linCol)
  draw.circle(0, 0, rad, border = linCol, lwd = lwd)
  l <- 10
  ang <- seq(0, 2 * pi, length.out = 100)
  while(l <= r) {
    x <- sapply(ang, function(a) l * cos(a))
    y <- sapply(ang, function(a) l * sin(a))
    y[x < xlim[1] | x > xlim[2]] <- NA
    x[x < xlim[1] | x > xlim[2]] <- NA
    x[y < ylim[1] | y > ylim[2]] <- NA
    y[y < ylim[1] | y > ylim[2]] <- NA
    lines(x, y, col = linCol, lty = lty, lwd = lwd)
    l <- l + 10
  }
}
renderCircleResult <- function(trialRes, res) {
  if(is.null(trialRes)) {
    seentxt <- x <- y <- time <- ""
  } else {
    x <- trialRes$x
    y <- trialRes$y
    time <- trialRes$time
    seen <- trialRes$seen
    seentxt <- paste("Stimulus")
    if(seen) {
      seentxt <- paste(seentxt, "<strong>seen</strong>", "in", time, "ms")
    } else
      seentxt <- paste(seentxt, "<strong>not seen</strong>")
  }
  if(is.null(res)) {
    rtsd <- rtm <- ""
    npres <- nseen <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    npres <- length(res$seen)
    nseen <- sum(res$seen)
    # compute response time SD and mean
    rt <- res$time[res$seen == TRUE]
    if(length(rt) > 1) { # can only calculate SD if there are more than 2 response times available
      rtm  <- round(mean(rt))
      rtsd <- round(sd(rt))
    } else rtsd <- rtm <- ""
    # calculate test time and pause time
    tttxt <- secsToMins(res$tt[length(res$tt)])  
    tptxt <- secsToMins(res$tp[length(res$tp)])
  }
  if(x != "") x <- paste(x, "degrees")
  if(y != "") y <- paste(y, "degrees")
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # get state text
  txt <- paste("<strong>Stimulus x:</strong>", x, "<br/>")
  txt <- paste(txt, "<strong>Stimulus y:</strong>", y, "<br/>")
  txt <- paste0(txt, seentxt, "<br/><br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Seen:</strong>", nseen, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/><br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(HTML(txt))
}
enableCircleRunElements <- function()
  enableElements(c("close", "height", "circle", "db", "target", "tracking", "radius1", "radius2", "radius3", "sep1", "sep2", "sep3", "size1", "size2", "size3"))
disableCircleRunElements <- function()
  disableElements(c("close", "height", "circle", "db", "target", "tracking", "radius1", "radius2", "radius3", "sep1", "sep2", "sep3", "size1", "size2", "size3"))