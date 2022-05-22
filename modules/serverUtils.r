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
     cmd != "opiSearchBsEnd" &
     cmd != "opiTestBsInit" &
     cmd != "opiTestBsStepRun" &
     cmd != "opiTestBsEnd" &
     cmd != "opiTestInit" &
     cmd != "opiTestStepRun" &
     cmd != "opiTestCatchTrial" &
     cmd != "opiTestEnd")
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
    if(chooseOPI()[.OpiEnv$chooser] == "Compass" & length(msg) != 5) return(NULL)
    else if(length(msg) != 1) return(NULL)
    pars <- opiBackgroundParams(chooseOPI()[.OpiEnv$chooser], msg)
  }
  # Blind-spot search
  if(cmd == "opiSearchBsInit") {
    if(length(msg) != 10) return(NULL)
    pars <- opiSearchBsInitParams(msg)
  }
  if(cmd == "opiSearchBsStepRun") if(length(msg) != 1) return(NULL)
  if(cmd == "opiSearchBsEnd") if(length(msg) != 1) return(NULL)
  # Blind-spot test
  if(cmd == "opiTestBsInit") {
    if(length(msg) != 6) return(NULL)
    pars <- opiTestBsInitParams(msg)
  }
  if(cmd == "opiTestBsStepRun") if(length(msg) != 1) return(NULL)
  if(cmd == "opiTestBsEnd") if(length(msg) != 1) return(NULL)
  # static automated perimetry
  if(cmd == "opiTestInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiTestInitParams(msg)
  }
  if(cmd == "opiTestStepRun") if(length(msg) != 1) return(NULL)
  if(cmd == "opiTestCatchTrial") {
    if(length(msg) != 5) return(NULL)
    pars <- opiTestCatchTrialParams(msg)
  }
  if(cmd == "opiTestEnd") if(length(msg) != 1) return(NULL)
  return(list(cmd = cmd, pars = pars))
}
# send OPI initialization results to client
returnInitResults <- function(res) {
  if(chooseOPI()[.OpiEnv$chooser] == "Compass") {
    prlx <- res$prl$x
    prly <- res$prl$y
    onhx <- res$onh$x
    onhy <- res$onh$y
  } else prlx <- prly <- onhx <- onhy <- 0
  ShinyReceiver$push(title = "INITRES", message = paste(prlx, prly, onhx, onhy))
}
# send blind spot results to client
returnBsResults <- function(res)
  ShinyReceiver$push(title = "BSRESULT",
                     message = paste(res$x, res$y, res$seen, res$time, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))
# send test results to client
returnResults <- function(res)
  ShinyReceiver$push(title = "RESULT",
                     message = paste(res$loc, res$x, res$y, res$level, res$seen, res$time, res$done,
                                     res$th, res$trackEvents, res$motorFails, res$pupild, res$onset))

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
    pars$fixation <- c(msg[2], msg[3], msg[4])
    pars$tracking_on <- msg[5]
  }
  if(substr(machine, 1, 3) == "Sim") {
    pars$col <- NA
    pars$gridCol <- NA
  }
  return(pars)
}
# OPI blind-spot search parameters
opiSearchBsInitParams <- function(msg)
  return(list(size = as.numeric(msg[2]), db = as.numeric(msg[3]),
              xstep1 = as.numeric(msg[4]), ystep1 = as.numeric(msg[5]), ystep2 = as.numeric(msg[6]),
              xbig = as.numeric(msg[7]), xsmall = as.numeric(msg[8]),
              ybig = as.numeric(msg[9]), ysmall = as.numeric(msg[10])))
# OPI blind-spot test parameters
opiTestBsInitParams <- function(msg)
  return(list(size = as.numeric(msg[2]), db = as.numeric(msg[3]), reps = as.numeric(msg[4]),
              x = as.numeric(msg[5]), y = as.numeric(msg[6])))
# OPI static automated parameters
opiTestInitParams <- function(msg)
  return(list(algorithm = msg[2], grid = msg[3]))
# OPI static automated catch trial parameters
opiTestCatchTrialParams <- function(msg)
  return(list(loc = as.numeric(msg[2]),
              x = as.numeric(msg[3]), y = as.numeric(msg[4]),
              db = as.numeric(msg[5])))