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
     cmd != "opiSetBackground" &
     cmd != "opiTestInit" &
     cmd != "opiTestStepRun" &
     cmd != "opiTestCatchTrial" &
     cmd != "opiTestEnd" &
     cmd != "opiClose")
    return(NULL)
  if(cmd == "opiInit") {
    if(length(msg) != 2) return(NULL)
    if(!chooseOPI(msg[2])) return(NULL)
    pars <- opiInitParams(msg, appParams)
  }
  if(cmd == "opiSetBackground") {
    if(is.na(chooseOPI()[.OpiEnv$chooser])) return(NULL)
    if(chooseOPI()[.OpiEnv$chooser] == "Compass" & length(msg) != 4) return(NULL)
    else if(length(msg) != 1) return(NULL)
    pars <- opiBackgroundParams(chooseOPI()[.OpiEnv$chooser], msg)
  }
  if(cmd == "opiTestInit") {
    if(length(msg) != 3) return(NULL)
    pars <- opiTestInitParams(msg)
  }
  if(cmd == "opiTestStepRun") if(length(msg) != 1) return(NULL)
  if(cmd == "opiTestCatchTrial") {
    if(length(msg) != 5) return(NULL)
    pars <- opiTestCatchTrialParams(msg)
  }
  if(cmd == "opiClose") if(length(msg) != 1) return(NULL)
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

# send test results to client
returnResults <- function(res)
  ShinyReceiver$push(title = "RESULT",
                     message = paste(res$loc, res$x, res$y, res$level, res$seen, res$time, res$done,
                                     res$th, res$trackEvents, res$motorFails, res$pupild, res$onset))
opiInitParams <- function(msg, appParams) {
  pars <- opiGetParams("opiInitialize")
  if(msg[2] == "Compass") {
    pars$ip <- appParams$ip
    pars$port <- appParams$port
  }
  return(pars)
}
opiBackgroundParams <- function(machine, msg) {
  pars <- opiGetParams("opiSetBackground")
  if(machine == "Compass") {
    # use defaults with no fixation
    pars$fixation <- c(msg[2], 0, msg[3])
    pars$tracking_on <- msg[4]
  }
  if(substr(machine, 1, 3) == "Sim") {
    pars$col <- NA
    pars$gridCol <- NA
  }
  return(pars)
}
opiTestInitParams <- function(msg)
  return(list(algorithm = msg[2], grid = msg[3]))
opiTestCatchTrialParams <- function(msg)
  return(list(loc = as.numeric(msg[2]),
              x = as.numeric(msg[3]), y = as.numeric(msg[4]),
              db = as.numeric(msg[5])))