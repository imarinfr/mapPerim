source("modules/serverUtils.r", local = TRUE)
source("modules/depthRoutines.r", local = TRUE)
# test server
server <- future({
  set.seed(Sys.time())
  pars <- NULL
  repeat{
    Sys.sleep(0.01) # let the system breath
    cmd <- "opiIdle" # idle until instructions received
    #################
    # OPI get message
    #################
    # listen for instructions from the GUI. If command is opiIdle, then wait a bit,
    # otherwise, go ahead
    if(!ShinySender$empty()) {
      res <- parseMessage(ShinySender$pop()$message, appParams)
      if(is.null(res))
        ShinyReceiver$push("ERR", "OPI server: OPI statement badly constructed")
      else {
        cmd <- res$cmd
        pars <- res$pars
      }
    }
    ################
    # OPI initialize
    ################
    if(cmd == "opiInit") {
      res <- tryCatch(do.call(what = opiInitialize, args = pars), error = function(e) e$message)
      if(is.null(res) || is.null(res$err)) {
        ShinyReceiver$push("OK", paste0("OPI server: OPI initialized for '", chooseOPI()[.OpiEnv$chooser], "'"))
        res <- tryCatch(returnInitResults(res), error = function(e) e$message)
      } else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ####################
    # OPI set background
    ####################
    if(cmd == "opiSetBackground") {
      res <- tryCatch(do.call(what = opiSetBackground, args = pars), error = function(e) e$message)
      if(is.null(res) || is.null(res$error))
        ShinyReceiver$push("OK", "OPI server: background changed")
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ###########
    # OPI close
    ###########
    if(cmd == "opiClose") {
      try(opiClose(), silent = TRUE)
      ShinyReceiver$push("OK", "OPI server: OPI closed")
      break
    }
    #####################
    # OPI depth test init
    #####################
    if(cmd == "opiDepthInit") {
      while(ShinySender$empty()) Sys.sleep(0.1)
      locs <- receiveDepthLocs(ShinySender$pop()$message)
      if(!is.null(locs)) {
        setup <- depthSetup(chooseOPI()[.OpiEnv$chooser], appParams, pars, locs)
        states <- setup$states
        settings <- setup$settings
        if(!is.null(settings))
          res <- NULL
        else
          res <- "Wrong test settings"
      } else
        res <- "Failed to receive test locations"
      if(is.null(res)) {
        ShinyReceiver$push("OK", "OPI server: test settings ready")
      } else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ####################
    # OPI depth step run
    ####################
    if(cmd == "opiDepthStepRun") {
      # go ahead with the step run
      res <- tryCatch({
        # perform step
        sr <- depthStep(states, settings)
        # update states and settings
        states <- sr$states
        settings <- sr$settings
        NULL
      }, error = function(e) e$message)
      if(is.null(res)) { # if all good, inform, then send results
        ShinyReceiver$push("OK", "OPI server: test step successful")
        res <- tryCatch(returnDepthResults(sr$res), error = function(e) e$message)
      }
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ############################
    # OPI depth test catch trial
    ############################
    if(cmd == "opiDepthCatchTrial") {
      res <- tryCatch({
        # present catch trial
        catch <- depthCatchTrial(settings, pars)
        NULL
      }, error = function(e) e$message)
      if(is.null(res)) { # if all good, inform, then send results
        ShinyReceiver$push("OK", "OPI server: catch trial successful")
        res <- tryCatch(returnDepthResults(catch), error = function(e) e$message)
      }
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
  }
},
seed = TRUE,
globals = list(appParams = appParams,
               grids = grids,
               ShinySender = ShinySender,
               ShinyReceiver = ShinyReceiver,
               parseMessage = parseMessage,
               returnInitResults = returnInitResults,
               receiveDepthLocs = receiveDepthLocs,
               depthSetup = depthSetup,
               depthStep = depthStep,
               depthCatchTrial = depthCatchTrial,
               returnDepthResults = returnDepthResults),
packages = c("OPI", "deldir"))