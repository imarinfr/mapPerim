library(OPI)
load("config/appParams.rda")
source("modules/utils.r")
source("modules/spatUtils.r")
source("modules/kineticUtils.r")
source("modules/kineticRoutines.r")

target <- 0
ddb <- 5
type <- "normals"
score <- 2
size <- 0.43
speed <- 0
resolution <- 2
offset <- 0
prior <- "map"
tracking <- "On"
rmin <- 6
rmax <- 30
xmin <- -30
xmax <- 30
ymin <- -30
ymax <- 30
scotomaCol <- "#FF000040"

# send locations to server
sendKineticLocs <- function(locs) {
  msg <- paste(nrow(locs), paste(c(locs$xini, locs$yini, locs$scotoma, locs$direction),
                                 collapse = " "))
  return(msg)
}
# send locations to server
sendKineticPaths <- function(kinetic) {
  msg <- paste(unlist(lapply(kinetic, function(kpaths) {
    return(lapply(kpaths, function(lpaths) {
      if(length(lpaths$xymin$x) > 0)
        msgmin <- paste(length(lpaths$xymin$x),
                        paste(c(lpaths$xymin$x, lpaths$xymin$y,
                                lpaths$xymin$size, lpaths$xymin$th), collapse = " "))
      else msgmin <- NULL
      if(length(lpaths$xymax$x) > 0)
        msgmax <- paste(length(lpaths$xymax$x),
                        paste(c(lpaths$xymax$x, lpaths$xymax$y,
                                lpaths$xymax$size, lpaths$xymax$th), collapse = " "))
      else msgmax <- NULL
      if(is.null(msgmin)) return(msgmax)
      if(is.null(msgmax)) return(msgmin)
      return(paste(msgmin, msgmax))
    }))
  })), collapse = " ")
  return(msg)
}

chooseOPI("SimHenson")

subj <- read.csv("/Users/imarinfr/06.optocom/03.software/compassApp/results/test02_map.csv")[3,]
alg <- initAlgorithmKinetic(subj, prior, type, speed, resolution, offset, score, size, rmin, rmax, xmin, xmax, ymin, ymax)
locs <- receiveKineticLocs(sendKineticLocs(alg$locs))
paths <- receiveKineticPaths(sendKineticPaths(alg$kinetic))

st <- kineticSetup(appParams, subj$eye, locs, paths)
states <- st$states
settings <- st$settings

opiInitialise()
st <- kineticStep(states, settings)
opiClose()
