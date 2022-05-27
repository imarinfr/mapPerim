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
  templatePlot(locs = locs, eye = "R")
  if(!all(is.na(locs))) {
    cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
    cols[1] <- "#000000"
    iszero <- locs$w == 0
    if(any(iszero))  text(locs$x[iszero], locs$y[iszero], ".", cex = 2)
    if(any(!iszero)) text(locs$x[!iszero], locs$y[!iszero], locs$w[!iszero], col = cols[locs$w[!iszero]], cex = 0.75, font = 2)
  }
}