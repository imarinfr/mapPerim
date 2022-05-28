library(visualFields)
source("modules/serverUtils.r", local = TRUE)
source("modules/circleRoutines.r", local = TRUE)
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
    ######################
    # OPI height test init
    ######################
    if(cmd == "opiHeightInit") {
      res <- tryCatch({
        while(ShinySender$empty()) Sys.sleep(0.1)
        locs <- receiveCircleLocs(ShinySender$pop()$message)
        if(!is.null(locs)) {
          setup <- heightSetup(appParams, pars, locs)
          states <- setup$states
          settings <- setup$settings
          if(!is.null(settings))
            res <- NULL
          else
            res <- "Wrong test settings"
        } else
          res <- "Failed to receive test locations"
      }, error = function(e) e$message)
      if(is.null(res)) {
        ShinyReceiver$push("OK", "OPI server: test locations and settings ready")
      } else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ##########################
    # OPI height test step run
    ##########################
    if(cmd == "opiHeightStepRun") {
      # go ahead with the step run
      res <- tryCatch({
        # perform step
        sr <- heightStep(states, settings)
        # update states and settings
        states <- sr$states
        settings <- sr$settings
        NULL
      }, error = function(e) e$message)
      if(is.null(res)) { # if all good, inform, then send results
        ShinyReceiver$push("OK", "OPI server: test step successful")
        res <- tryCatch(returnHeightResults(sr$res), error = function(e) e$message)
      }
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    #####################
    # OPI height test end
    #####################
    if(cmd == "opiHeightEnd") {
      settings <- NULL
      states <- NULL
      locs <- NULL
      ShinyReceiver$push("OK", "OPI server: test ended successfully")
    }
    ###########################
    # OPI circle perimetry init
    ###########################
    if(cmd == "opiCircleInit") {
      res <- tryCatch({
        while(ShinySender$empty()) Sys.sleep(0.1)
        locs <- receiveCircleLocs(ShinySender$pop()$message)
        if(!is.null(locs)) {
          setup <- circleSetup(appParams, pars, locs)
          states <- setup$states
          settings <- setup$settings
          if(!is.null(settings))
            res <- NULL
          else
            res <- "Wrong test settings"
        } else
          res <- "Failed to receive test locations"
      }, error = function(e) e$message)
      if(is.null(res)) {
        ShinyReceiver$push("OK", "OPI server: test locations and settings ready")
      } else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ###############################
    # OPI circle perimetry step run
    ###############################
    if(cmd == "opiCircleStepRun") {
      # go ahead with the step run
      res <- tryCatch({
        # perform step
        sr <- circleStep(states, settings)
        # update states and settings
        states <- sr$states
        settings <- sr$settings
        NULL
      }, error = function(e) e$message)
      if(is.null(res)) { # if all good, inform, then send results
        ShinyReceiver$push("OK", "OPI server: test step successful")
        res <- tryCatch(returnCircleResults(sr$res), error = function(e) e$message)
      }
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ##########################
    # OPI circle perimetry end
    ##########################
    if(cmd == "opiCircleEnd") {
      settings <- NULL
      states <- NULL
      locs <- NULL
      ShinyReceiver$push("OK", "OPI server: test ended successfully")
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
               receiveCircleLocs = receiveCircleLocs,
               heightSetup = heightSetup,
               heightStep = heightStep,
               returnHeightResults = returnHeightResults,
               circleSetup = circleSetup,
               circleStep = circleStep,
               returnCircleResults = returnCircleResults),
packages = c("OPI", "deldir", "visualFields"))