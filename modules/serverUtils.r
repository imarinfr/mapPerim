################################
# shared functions among servers
################################
# read command from the client
parseMessage <- function(msg, appParams) {
  # get all messages received
  msg <- strsplit(msg, split = " ")[[1]]
  cmd <- msg[1]
  pars <- NULL
  if(cmd != "opiInit" &
     cmd != "opiClose" &
     cmd != "opiSetBackground" &
     cmd != "opiSearchBsInit" &
     cmd != "opiSearchBsStepRun" &
     cmd != "opiTestBsInit" &
     cmd != "opiTestBsStepRun" &
     cmd != "opiTestInit" &
     cmd != "opiTestStepRun" &
     cmd != "opiTestCatchTrial" &
     cmd != "opiHeightInit" &
     cmd != "opiHeightStepRun" &
     cmd != "opiCircleInit" &
     cmd != "opiCircleStepRun" &
     cmd != "opiMapInit" &
     cmd != "opiMapOpenNewLocs" &
     cmd != "opiMapStepRun" &
     cmd != "opiEnfaceInit" &
     cmd != "opiEnfaceOpenNewLocs" &
     cmd != "opiEnfaceStepRun" &
     cmd != "opiDepthInit" &
     cmd != "opiDepthStepRun" &
     cmd != "opiDepthCatchTrial" &
     cmd != "opiKineticInit" &
     cmd != "opiKineticStepRun")
    return(NULL)
  # Device connection and background setup
  if(cmd == "opiInit") {
    if(length(msg) != 2) return(NULL)
    if(!chooseOPI(msg[2])) return(NULL)
    pars <- opiInitParams(msg, appParams)
  }
  if(cmd == "opiClose") if(length(msg) != 1) return(NULL)
  if(cmd == "opiSetBackground") {
    if(is.na(chooseOPI()[.OpiEnv$chooser])) return(NULL)
    if(chooseOPI()[.OpiEnv$chooser] == "Compass" && length(msg) != 5)
      return(NULL)
    if(chooseOPI()[.OpiEnv$chooser] != "Compass" && length(msg) != 1)
      return(NULL)
    pars <- opiBackgroundParams(chooseOPI()[.OpiEnv$chooser], msg)
  }
  # Blind-spot search
  if(cmd == "opiSearchBsInit") {
    if(length(msg) != 11) return(NULL)
    pars <- opiSearchBsInitParams(msg)
  }
  if(cmd == "opiSearchBsStepRun") if(length(msg) != 1) return(NULL)
  # Blind-spot test
  if(cmd == "opiTestBsInit") {
    if(length(msg) != 7) return(NULL)
    pars <- opiTestBsInitParams(msg)
  }
  if(cmd == "opiTestBsStepRun") if(length(msg) != 1) return(NULL)
  # static automated perimetry
  if(cmd == "opiTestInit") {
    if(length(msg) != 4) return(NULL)
    pars <- opiTestInitParams(msg)
  }
  if(cmd == "opiTestStepRun") if(length(msg) != 1) return(NULL)
  if(cmd == "opiTestCatchTrial") {
    if(length(msg) != 5) return(NULL)
    pars <- opiTestCatchTrialParams(msg)
  }
  # Height estimation algorithm
  if(cmd == "opiHeightInit") {
    if(length(msg) != 2) return(NULL)
    pars <- opiHeightInitParams(msg)
  }
  if(cmd == "opiHeightStepRun") if(length(msg) != 1) return(NULL)
  # Circle perimetry
  if(cmd == "opiCircleInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiCircleInitParams(msg)
  }
  if(cmd == "opiCircleStepRun") if(length(msg) != 1) return(NULL)
  # Scotoma mapping perimetry
  if(cmd == "opiMapInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiMapInitParams(msg)
  }
  if(cmd == "opiMapStepRun") if(length(msg) != 1) return(NULL)
  # Scotoma depth perimetry
  if(cmd == "opiDepthInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiDepthInitParams(msg)
  }
  # Scotoma mapping perimetry
  if(cmd == "opiEnfaceInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiEnfaceInitParams(msg)
  }
  if(cmd == "opiEnfaceStepRun") if(length(msg) != 1) return(NULL)
  # Scotoma depth perimetry
  if(cmd == "opiDepthInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiDepthInitParams(msg)
  }
  if(cmd == "opiDepthStepRun") if(length(msg) != 1) return(NULL)
  if(cmd == "opiDepthCatchTrial") {
    if(length(msg) != 5) return(NULL)
    pars <- opiDepthCatchTrialParams(msg)
  }
  # Scotoma kinetic perimetry
  if(cmd == "opiKineticInit") {
    if(length(msg) != 2) return(NULL)
    pars <- opiKineticInitParams(msg)
  }
  if(cmd == "opiKineticStepRun") if(length(msg) != 1) return(NULL)
  return(list(cmd = cmd, pars = pars))
}
# send OPI initialization results to client
returnInitResults <- function(res) {
  if(chooseOPI()[.OpiEnv$chooser] == "Compass") {
    prlx <- res$prl[1]
    prly <- res$prl[2]
    onhx <- res$onh[1]
    onhy <- res$onh[2]
    image <- paste(res$image, collapse = " ")
  } else {
    prlx <- prly <- 0
    onhx <- 15
    onhy <- -3
    image <- ""
  }
  ShinyReceiver$push(title = "INITRES", message = paste(prlx, prly, onhx, onhy, image))
}
# OPI initialize parameters
opiInitParams <- function(msg, appParams) {
  pars <- opiGetParams("opiInitialize")
  if(msg[2] == "Compass") {
    pars$ip <- appParams$ip
    pars$port <- appParams$port
  }
  return(pars)
}
# OPI background parameters
opiBackgroundParams <- function(machine, msg) {
  pars <- opiGetParams("opiSetBackground")
  if(machine == "Compass") {
    # use defaults with no fixation
    pars$fixation <- c(as.numeric(msg[2]),
                       as.numeric(msg[3]),
                       as.numeric(msg[4]))
    pars$tracking_on <- as.numeric(msg[5])
  }
  if(substr(machine, 1, 3) == "Sim") {
    pars$col <- NA
    pars$gridCol <- NA
  }
  return(pars)
}
# OPI blind-spot search parameters
opiSearchBsInitParams <- function(msg)
  return(list(eye = msg[2], size = as.numeric(msg[3]), db = as.numeric(msg[4]),
              xstep1 = as.numeric(msg[5]), ystep1 = as.numeric(msg[6]),
              ystep2 = as.numeric(msg[7]),
              xbig = as.numeric(msg[8]), xsmall = as.numeric(msg[9]),
              ybig = as.numeric(msg[10]), ysmall = as.numeric(msg[11])))
# OPI blind-spot test parameters
opiTestBsInitParams <- function(msg)
  return(list(eye = msg[2], size = as.numeric(msg[3]),
              db = as.numeric(msg[4]), reps = as.numeric(msg[5]),
              x = as.numeric(msg[6]), y = as.numeric(msg[7])))
# OPI static automated perimetry parameters
opiTestInitParams <- function(msg)
  return(list(eye = msg[2], algorithm = msg[3], grid = msg[4]))
# OPI static automated catch trial parameters
opiTestCatchTrialParams <- function(msg)
  return(list(loc = as.numeric(msg[2]),
              x = as.numeric(msg[3]), y = as.numeric(msg[4]),
              db = as.numeric(msg[5])))
# OPI height estimation parameters
opiHeightInitParams <- function(msg)
  return(list(eye = msg[2]))
# OPI circle perimetry parameters
opiCircleInitParams <- function(msg)
  return(list(eye = msg[2], nreps = as.numeric(msg[3])))
# OPI map perimetry parameters
opiMapInitParams <- function(msg)
  return(list(eye = msg[2], nreps = as.numeric(msg[3])))
# OPI enface perimetry parameters
opiEnfaceInitParams <- function(msg)
  return(list(eye = msg[2], nreps = as.numeric(msg[3])))
# OPI depth perimetry parameters
opiDepthInitParams <- function(msg)
  return(list(eye = msg[2], algorithm = msg[3]))
# OPI kinetic perimetry parameters
opiKineticInitParams <- function(msg)
  return(list(eye = msg[2]))
# OPI static automated catch trial parameters
opiDepthCatchTrialParams <- function(msg)
  return(list(x = as.numeric(msg[2]), y = as.numeric(msg[3]),
              size = as.numeric(msg[4]), db = as.numeric(msg[5])))
# prior PMF
prior_pmf <- function(domain, m, s) {
  pmf <- dnorm(domain, m, sd = s)
  return(pmf / sum(pmf))
}