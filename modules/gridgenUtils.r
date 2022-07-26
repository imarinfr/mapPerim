# build grid table
buildGridTable <- function(grids)
  return(data.frame("Code" = names(grids),
                    "Name" = sapply(grids, function(gg) gg$name),
                    "Locations" = sapply(grids, function(gg) nrow(gg$locs)),
                    "Waves" = sapply(grids, function(gg) max(gg$locs$w))))
# init locations
initLocs <- function()
  return(data.frame(x = as.numeric(NA), y = as.numeric(NA), w = as.integer(0)))
# assemble grid table
fillPtsTable <- function(locs, readOnly = FALSE) {
  locsOut <- locs
  locsOut <- rhandsontable(locsOut, colHeaders = c("X", "Y", "Wave"),
                           selectCallback = TRUE, height = 300, rowHeaderWidth = 75,
                           readOnly = readOnly, contextMenu = TRUE) %>%
    hot_col(col = 3, format = "1") %>%
    hot_cols(halign = "htRight", valign = "htMiddle") %>%
    hot_context_menu(allowColEdit = FALSE, allowRowEdit = !readOnly)
  return(locsOut)
}
# show grid points
showGrid <- function(locs) {
  templatePlotGridGen(locs = locs, eye = "R")
  if(!all(is.na(locs))) {
    cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
    cols[1] <- "#000000"
    iszero <- locs$w == 0
    if(any(iszero))  text(locs$x[iszero], locs$y[iszero], ".", cex = 2)
    if(any(!iszero)) text(locs$x[!iszero], locs$y[!iszero], locs$w[!iszero], col = cols[locs$w[!iszero]], cex = 0.75, font = 2)
  }
}
# template of the plot to show
templatePlotGridGen <- function(locs, eye, expf = 1.05, lty = 1, lwd = 1,
                            bg = "white", ps = 9, linCol = "lightgray",
                            bsx = 15, bsy = -3, ellipseColor = "gray92",
                            new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "L") bsx <- -bsx
  xlim <- c(-30, 30)
  ylim <- c(-30, 30)
  if(!all(is.na(locs$x))) {
    if(min(locs$x, na.rm = TRUE) < xlim[1]) xlim[1] <- min(locs$x, na.rm = TRUE)
    if(max(locs$x, na.rm = TRUE) > xlim[2]) xlim[2] <- max(locs$x, na.rm = TRUE)
  }
  if(!all(is.na(locs$y))) {
    if(min(locs$y, na.rm = TRUE) < ylim[1]) ylim[1] <- min(locs$y, na.rm = TRUE)
    if(max(locs$y, na.rm = TRUE) > ylim[2]) ylim[2] <- max(locs$y, na.rm = TRUE)
  }
  xlim <- 10 * sign(xlim) * ceiling(abs(xlim / 10))
  ylim <- 10 * sign(ylim) * ceiling(abs(ylim / 10))
  r <- max(c(xlim, ylim))
  plot(0, 0, typ = "n", xlim = expf * xlim, ylim = expf * ylim, asp = 1,
       axes = FALSE, ann = FALSE, bty = "n")
  draw.ellipse(bsx, bsy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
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