source("modules/serverUtils.r", local = TRUE)
source("modules/bsRoutines.r", local = TRUE)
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
    ############################
    # OPI blind spot search init
    ############################
    if(cmd == "opiSearchBsInit") {
      res <- tryCatch({
        state <- searchBsSetup(appParams, pars)
        if(!is.null(state))
          res <- NULL
        else
          res <- "Wrong test settings"
      }, error = function(e) e$message)
      if(is.null(res)) {
        ShinyReceiver$push("OK", "OPI server: search blind spot settings ready")
      } else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ################################
    # OPI blind spot search step run
    ################################
    if(cmd == "opiSearchBsStepRun") {
      # go ahead with the step run
      res <- tryCatch({
        # perform step
        sr <- searchBsStep(state)
        # update state
        state <- sr$state
        NULL
      }, error = function(e) e$message)
      if(is.null(res)) { # if all good, inform, then send results
        ShinyReceiver$push("OK", "OPI server: search blind spot step successful")
        res <- tryCatch(returnBsResults(sr$res), error = function(e) e$message)
      }
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ###########################
    # OPI blind spot search end
    ###########################
    if(cmd == "opiSearchBsEnd") {
      states <- NULL
      ShinyReceiver$push("OK", "OPI server: test ended successfully")
    }
    ##########################
    # OPI blind spot test init
    ##########################
    if(cmd == "opiTestBsInit") {
      res <- tryCatch({
        state <- testBsSetup(appParams, pars)
        if(!is.null(state))
          res <- NULL
        else
          res <- "Wrong test settings"
      }, error = function(e) e$message)
      if(is.null(res)) {
        ShinyReceiver$push("OK", "OPI server: test blind spot settings ready")
      } else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    ##############################
    # OPI blind spot test step run
    ##############################
    if(cmd == "opiTestBsStepRun") {
      # go ahead with the step run
      res <- tryCatch({
        # perform step
        sr <- testBsStep(state)
        # update state
        state <- sr$state
        NULL
      }, error = function(e) e$message)
      if(is.null(res)) { # if all good, inform, then send results
        ShinyReceiver$push("OK", "OPI server: test blind spot step successful")
        res <- tryCatch(returnBsResults(sr$res), error = function(e) e$message)
      }
      else
        ShinyReceiver$push("ERR", paste("OPI server:", res))
    }
    #########################
    # OPI blind spot test end
    #########################
    if(cmd == "opiTestBsEnd") {
      states <- NULL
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
               searchBsSetup = searchBsSetup,
               searchBsStep = searchBsStep,
               testBsSetup = testBsSetup,
               testBsStep = testBsStep,
               returnBsResults = returnBsResults),
packages = c("OPI", "deldir"))