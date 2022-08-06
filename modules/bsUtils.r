enableBsRunElements <- function()
  enableElements(c("close", "search", "test", "db", "target", "tracking", "xstep1", "ystep1", "ystep2", "xbig", "xsmall", "ybig", "ysmall"))
disableBsRunElements <- function()
  disableElements(c("close", "search", "test", "db", "target", "tracking", "xstep1", "ystep1", "ystep2", "xbig", "xsmall", "ybig", "ysmall", "save"))
# parse results
parseResultsBs <- function(received, tt, tp) {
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
# generate plot
plotBs <- function(res, runParams, xstep1, ystep1) {
  ptcex <- 1
  eye <- runParams$eye
  if(eye == "R") bsx <- runParams$bs$x
  else bsx <- -runParams$bs$x
  bsy <- runParams$bs$y
  templatePlotBs(eye)
  points(bsx, bsy, pch = 21, cex = 3 * ptcex, col = "gray75", bg = "gray75")
  if(!is.null(res)) {
    # show current result
    if(eye == "L") res$x <- -res$x
    points(res$x[res$seen], res$y[res$seen], pch = 21, cex = ptcex, col = "black", bg = "white")
    points(res$x[!res$seen], res$y[!res$seen], pch = 21, cex = ptcex, col = "black", bg = "black")
  } else points(ifelse(eye == "R", xstep1, -xstep1), ystep1, pch = 4, cex = ptcex, col = "gray25")
}
# render results
renderResultsBs <- function(trialRes, res) {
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
  # Progress
  txt <- paste(txt, "<strong>Seen:</strong>", nseen, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  return(HTML(txt))
}
# compute the location of the blind spot
computeBsLocation <- function(res) {
  res <- res[,c("x", "y", "seen")]
  # find reversals
  resx <- res[c(0, cumsum(abs(diff(res$seen)))) <= 5,]
  resy <- res[c(0, cumsum(abs(diff(res$seen)))) > 5,]
  resx <- resx[order(resx$x),]
  resy <- resy[order(resy$y),]
  left <- resx$x[which(diff(resx$seen) == -1)]
  right <- resx$x[which(diff(resx$seen) == 1) + 1]
  bottom <- resy$y[which(diff(resy$seen) == -1)]
  top <- resy$y[which(diff(resy$seen) == 1) + 1]
  return(data.frame(x = (left + right) / 2, y = (bottom + top) / 2))
}
# show results of blind spot test
popupTestBsResults <- function(seen) {
  if(sum(seen) == 0)
    infoMessage(paste("Blind spot test successful: no trials seen out of", length(seen)))
  else
    errorMessage(paste("Blind spot test failed:", sum(seen), "out of", length(seen), "trials seen"))
}