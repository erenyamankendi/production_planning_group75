# Method-level numerical and Shiny-module checks. No publishing or commits.
local({
  args <- grep("^--file=", commandArgs(), value = TRUE)
  source_files <- vapply(sys.frames(), function(frame) if (is.character(frame$ofile)) frame$ofile else "", character(1))
  source_files <- source_files[nzchar(source_files)]
  script <- if (length(source_files)) normalizePath(tail(source_files,1L)) else if (length(args)) normalizePath(sub("^--file=", "", args[1])) else normalizePath("tests/run_tests.R")
  app_dir <- if (basename(script) == "run_tests.R") dirname(dirname(script)) else dirname(script)
  workspace <- dirname(app_dir)
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
  .libPaths(c(file.path(workspace, ".R-library"),
    file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", version),
    file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version), .libPaths()))
  cat("Test runtime:", workspace, "|", paste(.libPaths(), collapse = " | "), "\n")
  for (file in list.files(file.path(app_dir, "R"), pattern = "[.]R$", full.names = TRUE)) sys.source(file, envir = environment())
  passed <- 0L
  failures <- character()
  check <- function(name, code) {
    result <- tryCatch({ force(code); NULL }, error = identity)
    if (is.null(result)) { passed <<- passed + 1L; cat("PASS", name, "\n") }
    else { failures <<- c(failures, paste(name, conditionMessage(result), sep = ": ")); cat("FAIL", tail(failures, 1L), "\n") }
  }
  close_to <- function(actual, expected, tolerance = 1e-8) {
    if (is.numeric(actual) && is.numeric(expected)) { actual <- as.numeric(actual); expected <- as.numeric(expected) }
    if (!isTRUE(all.equal(actual, expected, tolerance = tolerance, check.attributes = FALSE))) {
      stop(paste("Expected", paste(expected, collapse = ","), "but got", paste(actual, collapse = ",")))
    }
  }
  fails <- function(code, pattern = NULL) {
    error <- tryCatch({ force(code); NULL }, error = identity)
    if (!inherits(error, "error")) stop("Expected a validation error.")
    if (!is.null(pattern) && !grepl(pattern, conditionMessage(error), fixed = TRUE)) stop(conditionMessage(error))
  }
  y <- c(10, 20, 30, 20, 40, 30)
  check("MA manual reference and untouched warm-up periods", {
    result <- pp_moving_average(y, n = 3)
    close_to(result$fitted, c(NA, NA, NA, 20, 70/3, 30))
    close_to(result$forecast, 30)
    close_to(c(result$metrics$mad, result$metrics$mse, result$metrics$mape), c(50/9, 2500/27, 125/9))
    stopifnot(identical(result$metrics$periods, 4:6))
  })
  check("MA automatic search uses the same periods for every candidate", {
    result <- pp_moving_average(y, mode = "auto", search_max = 3)
    close_to(result$details$search$MSE, c(200, 250/3, 2500/27))
    close_to(result$parameters$N, 2)
    close_to(result$forecast, 35)
    stopifnot(all(result$details$search$Evaluation_start == 4))
    close_to(pp_moving_average(rep(7, 8), mode = "auto")$parameters$N, 1)
  })
  check("MA automatic search equals a direct window-by-window search at any data scale", {
    set.seed(75)
    direct <- function(y, upper) vapply(seq_len(upper), function(n) {
      mean(vapply(seq.int(upper + 1L, length(y)), function(t) (y[t] - mean(y[seq.int(t - n, t - 1L)]))^2, numeric(1)))
    }, numeric(1))
    for (series in list(rnorm(60, 1e4, 50), cumsum(rnorm(45)), round(rnorm(30, 5, 2)), rnorm(40, 3, 1) * 1e-9, rnorm(40, 3, 1) * 1e9)) {
      expected <- direct(series, length(series) %/% 2L)
      found <- pp_moving_average(series, mode = "auto")
      stopifnot(all(abs(found$details$search$MSE - expected) <= 1e-9 * expected), found$parameters$N == which.min(expected))
    }
    close_to(pp_moving_average(rep(0.1, 9), mode = "auto")$parameters$N, 1)
    close_to(pp_moving_average(rep(c(1, 2), 6), mode = "auto", search_max = 4)$parameters$N, 2)
    # 3,650 daily values took about 50 seconds with one mean per window and period.
    stopifnot(system.time(pp_moving_average(rnorm(3650, 11, 4), mode = "auto"))[["elapsed"]] < 10)
  })
  check("MA boundary windows and explicit invalid-input handling", {
    result <- pp_moving_average(y, n = length(y))
    close_to(result$forecast, 25)
    stopifnot(result$metrics$count == 0L, is.na(result$metrics$mse))
    close_to(pp_moving_average(5, n = 1)$forecast, 5)
    fails(pp_moving_average(y, 2.5), "integer")
    fails(pp_moving_average(y, 7), "integer")
    fails(pp_moving_average(5, mode = "auto"), "two")
    fails(pp_moving_average(c(1, NA, 2), 1), "Missing")
    altered <- y; altered[4] <- 999
    close_to(pp_moving_average(altered, 3)$fitted[4], 20)
  })
  check("Zero actual values keep MAD/MSE but make MAPE unavailable", {
    result <- pp_moving_average(c(1, 0, 2), 1)
    stopifnot(is.na(result$metrics$mape), result$metrics$count == 2L)
    close_to(result$metrics$mad, 1.5)
    close_to(result$metrics$mse, 2.5)
    result <- pp_moving_average(rep(0, 8), mode = "auto")
    close_to(result$forecast, 0)
    close_to(result$metrics$mse, 0)
    stopifnot(is.na(result$metrics$mape))
  })
  check("Weighted MA orientation and weight validation", {
    result <- pp_weighted_average(y, 3, c(0.5, 0.3, 0.2))
    close_to(result$forecast, 31)
    close_to(result$fitted[4], 23)
    fails(pp_weighted_average(y, 3, c(0.5, 0.3, 0.3)), "sum")
    fails(pp_weighted_average(y, 3, c(1.1, -0.1, 0)), "non-negative")
  })
  check("SES agrees with the R reference under matching manual initialization", {
    result <- pp_smoothing(y, "ses", alpha = 0.5, init_mode = "manual", init_count = 1, init_level = 10)
    reference <- stats::HoltWinters(y, alpha = 0.5, beta = FALSE, gamma = FALSE, l.start = 10)
    close_to(result$fitted[-1], reference$fitted[, "xhat"])
    close_to(result$forecast, as.numeric(predict(reference, n.ahead = 1)))
    close_to(result$forecast, 30.3125)
    close_to(pp_smoothing(y, "ses", alpha = 0, init_mode = "manual", init_level = 10)$forecast, 10)
    close_to(pp_smoothing(y, "ses", alpha = 1, init_mode = "manual", init_level = 10)$forecast, tail(y, 1))
  })
  trend <- 10 + 2 * (1:24)
  check("Manual and automatic Holt retain the trend component", {
    for (mode in c("manual", "auto")) {
      result <- pp_smoothing(trend, "holt", parameter_mode = mode, alpha = 0.4, beta = 0.2,
                             init_mode = "manual", init_count = 2, init_level = 14, init_slope = 2)
      close_to(result$forecast, 60)
      close_to(result$metrics$mse, 0, 1e-7)
      stopifnot("beta" %in% names(result$parameters))
    }
    result <- pp_smoothing(trend, "holt", alpha = 0.4, beta = 0.2,
                           init_mode = "manual", init_count = 2, init_level = 14, init_slope = 2)
    reference <- stats::HoltWinters(trend, alpha = 0.4, beta = 0.2, gamma = FALSE, l.start = 14, b.start = 2)
    close_to(result$fitted[-c(1,2)], reference$fitted[, "xhat"])
  })
  check("Regression initialization uses only the declared prefix", {
    result <- pp_smoothing(trend, "holt", init_count = 3)
    close_to(result$details$initialization$level, 16)
    close_to(result$details$initialization$slope, 2)
    altered <- trend; altered[20] <- 1000
    other <- pp_smoothing(altered, "holt", init_count = 3)
    close_to(result$details$initialization$level, other$details$initialization$level)
    close_to(result$details$initialization$slope, other$details$initialization$slope)
    stopifnot(all(is.na(result$fitted[1:3])))
    fails(pp_smoothing(c(1,2), "ses", init_mode = "regression"), "Initialization")
  })
  seasonal <- 100 + 2 * (1:24) + rep(c(-10,0,10,0), 6)
  check("Quick and Dirty normalizes factors and restores the proper season", {
    data <- rep(c(80,100,120,100), 3)
    result <- pp_seasonal_factors(data, 4)
    close_to(result$details$seasonal$Factor, c(0.8,1,1.2,1))
    close_to(sum(result$details$seasonal$Factor), 4)
    close_to(result$forecast, 80)
    rotated <- pp_seasonal_factors(rep(c(100,120,100,80), 3), 4, start_phase = 2)
    close_to(rotated$details$seasonal$Factor, c(0.8,1,1.2,1))
    close_to(rotated$forecast, 100)
    # Course final-study problem 8: two years of quarterly sales, mean 120.
    course <- pp_seasonal_factors(c(80,120,160,100,90,130,170,110), 4)
    close_to(round(course$details$seasonal$Factor, 3), c(0.708,1.042,1.375,0.875))
    fails(pp_seasonal_factors(c(rep(1, 7),0), 4), "positive")
  })
  check("Decomposition follows the course: book Example 2.7, the three-shift slide and filled ends", {
    book <- pp_seasonal_decomposition(c(10, 20, 26, 17, 12, 23, 30, 22), 4)
    close_to(book$details$decomposition$Trend, c(18.8125, 18.8125, 18.5, 19.125, 20, 21.125, 20.5625, 20.5625))
    close_to(round(book$details$seasonal$Factor, 4), c(0.5583, 1.0618, 1.4134, 0.9665))
    close_to(round(pp_ahead(book, 4)$Forecast, 2), c(12.94, 25.36, 34.76, 24.46))
    shifts <- pp_seasonal_decomposition(c(30, 42, 54, 33, 45, 54, 36, 45, 60, 36, 48, 63), 3)
    close_to(round(pp_ahead(shifts, 3)$Forecast, 1), c(38.1, 50.9, 65.5))
    result <- pp_seasonal_decomposition(seasonal, 4, "additive")
    close_to(sum(result$details$seasonal$Factor), 0)
    flat <- pp_seasonal_decomposition(rep(c(80, 100, 120, 100), 4), 4)
    close_to(mean(flat$details$seasonal$Factor), 1)
    close_to(flat$forecast, 80)
  })
  check("Prediction interval is forecast +/- 1.96 x 1.25 x MAD outside Box-Jenkins", {
    fit <- pp_moving_average(c(200, 250, 175, 186, 225, 285, 305, 190), 3)
    row <- pp_interval(fit, pp_ahead(fit, 1))
    close_to(c(fit$metrics$mad, row$Lower_95, row$Upper_95), c(57.6, 260 - 141.12, 260 + 141.12))
    model <- pp_box_jenkins(seasonal, "arima", p = 1, d = 0, q = 0)
    own <- pp_ahead(model, 2)
    stopifnot(identical(pp_interval(model, own), own))
  })
  check("Method comparison uses only the visible periods and ranks by MAD", {
    y <- c(10, 12, 11, 13, 12, 14, 13, 15, 14, 16, 15, 17)
    result <- pp_compare_methods(y, 3, 2)
    changed <- pp_compare_methods(c(head(y, -3), 100, 200, 300), 3, 2)
    stopifnot(!is.unsorted(result$table$MAD), identical(result$forecasts$holt, changed$forecasts$holt))
    used <- result$inputs$holt
    holt <- pp_smoothing(head(y, -3), "holt", alpha = used$alpha, beta = used$beta)
    close_to(result$forecasts$holt, pp_ahead(holt, 3)$Forecast)
    close_to(result$table$MAD[result$table$id == "holt"], mean(abs(pp_ahead(holt, 3)$Forecast - tail(y, 3))))
  })
  check("Winters manual/regression initialization and seasonal alignment", {
    for (mode in c("manual", "regression")) {
      result <- pp_smoothing(seasonal, "winters", alpha = 0.3, beta = 0.2, gamma = 0.1,
        init_mode = mode, init_count = 8, init_level = 116, init_slope = 2, period = 4)
      close_to(result$forecast, 140)
      close_to(result$metrics$mse, 0, 1e-7)
      close_to(sum(result$details$initialization$seasonal), 0)
    }
    positive <- (100 + 2*(1:24))*rep(c(0.8,1,1.2,1),6)
    result <- pp_smoothing(positive, "winters", alpha = 0.3, beta = 0.2, gamma = 0.1,
      init_mode = "manual", init_count = 8, init_level = 116, init_slope = 2, period = 4, type = "multiplicative")
    initial <- result$details$initialization
    reference <- stats::HoltWinters(ts(positive[5:24],frequency=4), alpha=0.3,beta=0.2,gamma=0.1,
      seasonal="multiplicative",l.start=initial$level,b.start=initial$slope,s.start=initial$seasonal)
    close_to(result$fitted[9:24], reference$fitted[,"xhat"])
    close_to(result$forecast,as.numeric(predict(reference,n.ahead=1)))
    fails(pp_smoothing(seasonal - 200,"winters",period=4,type="multiplicative"), "positive")
  })
  check("Automatic smoothing parameters are finite and bounded", {
    data <- seasonal + rep(c(0,2,-1,1,0,-2),4)
    for (method in c("ses","holt","winters")) {
      result <- pp_smoothing(data, method, parameter_mode="auto", period=4)
      stopifnot(is.finite(result$forecast))
      parameters <- unlist(result$parameters[intersect(c("alpha","beta","gamma"),names(result$parameters))])
      stopifnot(all(parameters >= 0 & parameters <= 1))
    }
  })
  set.seed(341)
  stationary <- as.numeric(stats::arima.sim(list(ar=0.55,ma=0.2),n=100)) + 30
  check("ARIMA covers AR, MA and ARMA through its orders and names the special case", {
    stopifnot(identical(pp_catalog()$id[pp_catalog()$group=="Box-Jenkins"],c("arima","auto_arima")))
    cases <- list(list(c(1,0,0),"ARIMA(1,0,0), the same as AR(1)"),list(c(0,0,1),"ARIMA(0,0,1), the same as MA(1)"),
                  list(c(1,0,1),"ARIMA(1,0,1), the same as ARMA(1,1)"),list(c(1,1,1),"ARIMA(1,1,1)"),list(c(0,0,0),"ARIMA(0,0,0)"))
    for (case in cases) {
      set <- case[[1]]
      result <- pp_box_jenkins(stationary, "arima", p=set[1],d=set[2],q=set[3])
      orders <- forecast::arimaorder(result$details$model)
      stopifnot(is.finite(result$forecast), length(result$fitted)==length(stationary),nrow(result$details$estimates)>0)
      stopifnot(all(orders[c("p","d","q")]==set),length(result$details$transformed)==100-set[2],
                identical(result$details$model_name,case[[2]]))
      stopifnot(all(result$details$intervals$Lower <= result$forecast),all(result$details$intervals$Upper >= result$forecast))
    }
    random_walk <- pp_box_jenkins(y,"arima",p=0,d=1,q=0,include_constant=FALSE)
    close_to(random_walk$forecast, tail(y,1))
    fails(pp_box_jenkins(rep(5,20),"arima"),"constant")
  })
  check("Automatic ARIMA reports its bounded AICc search and usable diagnostics", {
    result <- pp_box_jenkins(stationary,"auto_arima",max_p=2,max_q=2,search_mode="thorough")
    orders <- forecast::arimaorder(result$details$model)
    stopifnot(orders['p']<=2,orders['q']<=2,result$parameters$Selection=="AICc",is.finite(result$forecast),
              is.finite(result$parameters$AICc),length(result$details$residuals)>0)
  })
  check("Time validation distinguishes calendar months, duplicates and missing periods", {
    dates <- as.Date(c("2026-01-31","2026-02-28","2026-03-31"))
    stopifnot(tail(pp_index(dates,3,"month")$labels,1)=="2026-04")
    fails(pp_index(c(1,1,2),3),"Duplicate")
    fails(pp_index(c(1,3,4),3),"irregular")
    fails(pp_index(c(3,2,1),3),"ascending")
    stopifnot(tail(pp_index(NULL,3)$labels,1)=="4")
  })
  check("CSV import preserves numeric values, header names and explicit decimal conventions", local({
    # local() scopes on.exit to this check; otherwise it ran at suite end and deleted the last `path`.
    path <- tempfile(fileext=".csv"); on.exit(unlink(path),add=TRUE)
    writeLines(c('Period;Demand','1;10,5','2;12,5'),path)
    data <- pp_read_dataset(path,"example.csv",separator="auto",decimal=",")
    close_to(data$Demand,c(10.5,12.5))
    writeLines(c('Period,Demand','1,10','2,20'),path)
    close_to(pp_read_dataset(path,"example.csv")$Demand,c(10,20))
    writeLines(c('Period,Period','1,10'),path)
    fails(pp_read_dataset(path,"example.csv"),"unique")
  }))
  check("CSV import keeps every row for UTF-8 and Turkish Excel (Windows-1254) files in any locale", local({
    path <- tempfile(fileext=".csv"); on.exit(unlink(path),add=TRUE)
    rows <- c("D\u00f6nem;Talep;A\u00e7\u0131klama","1;10,5;ilk","2;12;\u00e7elik","3;11;\u015fi\u015fe","4;13;son")
    text <- paste(rows,collapse="\r\n")
    for (encoding in c("UTF-8","CP1254")) {
      writeBin(iconv(text,"UTF-8",encoding,toRaw=TRUE)[[1]],path)
      data <- pp_read_dataset(path,"turkish.csv",separator="auto",decimal=",")
      stopifnot(nrow(data)==4L,identical(names(data),c("D\u00f6nem","Talep","A\u00e7\u0131klama")),identical(data[[3]][3],"\u015fi\u015fe"))
      close_to(data$Talep,c(10.5,12,11,13))
    }
    # Semicolon file with decimal commas and the default decimal mark: the comma is detected, not left as text.
    writeLines(c("Period;Demand;Note","1;10,5;a","2;12;b","3;11,25;c"),path)
    data <- pp_read_dataset(path,"comma.csv")
    close_to(data$Demand,c(10.5,12,11.25))
    stopifnot(identical(attr(data,"pp_decimal"),","))
    # An explicit point is respected: no detection, the comma values stay text for the column check to report.
    data <- pp_read_dataset(path,"comma.csv",decimal=".")
    stopifnot(is.character(data$Demand),identical(attr(data,"pp_decimal"),"."))
    writeLines(c("Period;Demand","1;10.5","2;12"),path)
    stopifnot(identical(attr(pp_read_dataset(path,"point.csv"),"pp_decimal"),"."))
    # Mixed marks: the comma would turn the point column into text, so the point is kept.
    writeLines(c("Period;Demand;Cost","1;10,5;1.5","2;12;2.25"),path)
    data <- pp_read_dataset(path,"mixed.csv")
    stopifnot(identical(attr(data,"pp_decimal"),"."),is.character(data$Demand),is.numeric(data$Cost))
    writeLines(c("Period\tDemand","1\t10,5","2\t12"),path)
    data <- pp_read_dataset(path,"tab.csv")
    close_to(data$Demand,c(10.5,12))
    writeLines(c("Period,Demand","1,10","2,12"),path)
    fails(pp_read_dataset(path,"comma_sep.csv",separator=",",decimal=","),"must be different")
    stopifnot(identical(attr(pp_read_dataset(path,"comma_sep.csv"),"pp_decimal"),"."))
    # One file with UTF-8 and Windows-1254 lines: each line is decoded on its own.
    writeBin(c(charToRaw("D\u00f6nem;Talep;Not\n"),iconv("1;10;\u00e7elik\n","UTF-8","CP1254",toRaw=TRUE)[[1]],
               charToRaw("2;12;\u015fi\u015fe\n")),path)
    data <- pp_read_dataset(path,"mixed_encoding.csv")
    stopifnot(identical(names(data)[1],"D\u00f6nem"),identical(data$Not,c("\u00e7elik","\u015fi\u015fe")))
    writeBin(c(as.raw(c(0xef,0xbb,0xbf)),charToRaw("Period,Demand\n1,10\n2,20")),path)
    data <- pp_read_dataset(path,"bom.csv")
    stopifnot(identical(names(data),c("Period","Demand")),nrow(data)==2L)
    writeLines(c('Period,Demand,Note','1,10,"open','2,20,x','3,30,y'),path)
    fails(pp_read_dataset(path,"quote.csv"),"could not be read completely")
    writeBin(c(as.raw(c(0xff,0xfe)),iconv("Period,Demand\n1,10\n","UTF-8","UTF-16LE",toRaw=TRUE)[[1]]),path)
    fails(pp_read_dataset(path,"utf16.csv"),"CSV UTF-8")
  }))
  check("Period columns accept ISO months, dotted dates and text labels, and errors name the row", {
    months <- pp_index(c("1949-01","1949-02","1949-03"),3,pp_guess_time_unit(c("1949-01","1949-02","1949-03")))
    stopifnot(identical(months$labels,c("1949-01","1949-02","1949-03","1949-04")),pp_is_date_like(c("1949-01","1949-02")))
    dotted <- c("31.01.2026","28.02.2026","31.03.2026")
    stopifnot(pp_guess_time_unit(dotted)=="month",identical(pp_index(dotted,3,"month")$labels,c("2026-01","2026-02","2026-03","2026-04")))
    # History and forecast rows use one label format for every calendar interval.
    stopifnot(identical(pp_index(as.Date(c("2025-10-01","2026-01-01")),2,"quarter")$labels,c("2025 Q4","2026 Q1","2026 Q2")),
              identical(pp_index(as.Date(c("2025-06-30","2026-06-30")),2,"year")$labels,c("2025","2026","2027")),
              identical(pp_index(as.Date(c("2026-01-05","2026-01-12")),2,"week")$labels,c("2026-01-05","2026-01-12","2026-01-19")))
    text <- pp_index(c("1-01","1-02","1-03"),3)
    stopifnot(identical(text$labels,c("1-01","1-02","1-03","After 1-03")),grepl("row order",text$note),!pp_is_date_like(c("1-01","1-02")))
    stopifnot(identical(pp_index(c("Jan","Feb","Jan"),3)$order,1:3))
    fails(pp_index(c("2026-01","2026-03"),2,"month"),"row 2 is 2026-03, but 2026-02 was expected after 2026-01")
    fails(pp_index(c(1,2,4),3),"row 3 is 4, but 3 was expected after 2")
    fails(pp_index(c(1949,1949,1950),3),"1949 appears in rows 1 and 2")
    fails(pp_index(c("2026-13","2026-02"),2,"month"),"invalid calendar date in row 1")
    fails(pp_index(as.Date(c("2026-01-01","2026-01-02","2026-01-04")),3,"day"),"row 3 is 2026-01-04, but 2026-01-03 was expected")
    fails(pp_index(c(11,12,1,2),4),"row 3 (1) comes after 12")
  })
  check("The suggested period column indexes the rows, or shows why it cannot", {
    stopifnot(pp_guess_period_column(data.frame(Year=c(2025,2025,2026,2026),Month=c(11,12,1,2),Sales=1:4))=="Month",
              pp_guess_period_column(data.frame(Year=rep(2025:2026,each=2),Month=c(1,2,1,2),Sales=1:4))=="",
              pp_guess_period_column(data.frame(Period=c(1,2,2,3),Demand=1:4))=="Period",
              pp_guess_period_column(data.frame(Period=c(3,1,2),Demand=1:3))=="Period",
              pp_guess_period_column(data.frame(Year=2020:2023,Demand=1:4))=="Year",
              pp_guess_period_column(data.frame(Item=c("A","B"),Demand=1:2))=="")
    named <- data.frame(Month=c("Jan","Feb","Mar"),Date=c("2026-01-01","2026-02-01","2026-03-01"),Demand=1:3,stringsAsFactors=FALSE)
    stopifnot(pp_guess_period_column(named)=="Date",
              pp_guess_period_column(named,previous="Month")=="Month",
              pp_guess_period_column(named,previous="Week")=="Date",
              pp_guess_period_column(data.frame(Period=c(3,1,2),t=1:3),previous="Period")=="t")
  })
  check("Excel import reports note rows below the table instead of turning number columns into text", {
    path <- file.path(app_dir, "tests", "fixtures", "excel_footer_notes.xlsx")
    stopifnot(file.exists(path))
    data <- pp_read_dataset(path,"excel_footer_notes.xlsx",sheet="Notes")
    stopifnot(nrow(data)==4L,is.numeric(data$Demand),identical(attr(data,"pp_note_rows"),7:8),attr(data,"pp_header_row")==2L)
    close_to(data$Demand,c(120,135,128,150))
    # A last row with text in most columns is data, not a note: it stays and the column check reports it.
    kept <- pp_read_excel_table(path,"TextRow")
    stopifnot(nrow(kept)==3L,!length(attr(kept,"pp_note_rows")),is.character(kept$Demand))
    # A last item without figures stays as a row with missing values; a note set apart by an empty row does not.
    missing <- pp_read_excel_table(path,"MissingValues")
    stopifnot(nrow(missing)==3L,!length(attr(missing,"pp_note_rows")),is.numeric(missing$Demand),is.na(missing$Demand[3]))
    separated <- pp_read_excel_table(path,"Separated")
    stopifnot(nrow(separated)==2L,identical(attr(separated,"pp_note_rows"),5L),is.numeric(separated$Cost))
  })
  check("A new upload picks a unique period column and sorts dotted dates by date", {
    shiny::testServer(data_management_server,{
      path <- tempfile(fileext=".csv"); on.exit(unlink(path),add=TRUE)
      writeLines(c("Year,Month,Sales","2025,11,10","2025,12,12","2026,1,11","2026,2,13"),path)
      session$setInputs(period_column="Period",target="Demand",time_unit="period",separator="auto",decimal=".")
      session$setInputs(file=list(name="year_month.csv",datapath=path))
      stopifnot(nrow(rv$data)==4L,is.null(rv$import_error),rv$uploads==1L)
      rv$data <- data.frame(Date=c("01.03.2026","01.01.2026","01.02.2026"),Demand=c(3,1,2),stringsAsFactors=FALSE)
      session$setInputs(period_column="Date",target="Demand",time_unit="month")
      session$setInputs(sort_rows=1)
      close_to(rv$data$Demand,1:3)
      stopifnot(identical(bundle()$labels,c("2026-01","2026-02","2026-03","2026-04")),bundle()$calendar=="month")
      rv$data <- data.frame(Label=c("b","a"),Demand=c(1,2),stringsAsFactors=FALSE)
      session$setInputs(period_column="Label")
      session$setInputs(sort_rows=2)
      close_to(rv$data$Demand,c(1,2))
      stopifnot(bundle()$calendar=="period",grepl("row order",bundle()$note))
      # A target read as text because of the decimal mark names the column and the setting to change.
      rv$data <- data.frame(Period=1:2,Talep=c("10,5","12"),stringsAsFactors=FALSE)
      session$setInputs(period_column="Period",target="Talep",time_unit="period")
      fails(bundle(),"Column Talep holds numbers with a decimal comma")
    })
  })
  check("Stationary-series methods flag a clear trend; seasonal ARIMA search needs a season length", {
    trending <- 100 + 5*(1:24) + rep(c(-3,2,1,0),6)
    note <- pp_fit("moving_average",trending,list(n=3))$warnings
    stopifnot(any(grepl("rising trend: a fitted line rises by",note,fixed=TRUE)),
              any(grepl("rising trend",pp_fit("seasonal_factors",trending,list(period=4))$warnings,fixed=TRUE)),
              !any(grepl("trend:",pp_fit("holt",trending,list())$warnings,fixed=TRUE)),
              !length(pp_trend_note(c(10,12,9,11,10,12,9,11))),
              !length(pp_trend_note(40 + 0.01*(1:365) + sin(1:365))))  # significant but small: no note
    stopifnot(pp_calendar_cycle("month")==12,pp_calendar_cycle("day")==7,pp_calendar_cycle("quarter")==4,
              is.na(pp_calendar_cycle("year")),is.na(pp_calendar_cycle("period")),is.na(pp_calendar_cycle(NULL)))
    fails(pp_box_jenkins(trending,"auto_arima",period=1,seasonal_search=TRUE,max_p=1,max_q=1),"season length above 1")
  })
  check("Every method UI can be constructed with namespaced controls", {
    for (method in pp_catalog()$id) {
      html <- htmltools::renderTags(forecasting_method_ui(paste0("check_",method),method))$html
      stopifnot(grepl(paste0("check_",method,"-run"),html,fixed=TRUE))
    }
    htmltools::renderTags(forecasting_ui("forecasting"))
  })
  check("Excel import reads the selected worksheet and preserves its numeric values", {
    # Project-owned workbook: readxl's bundled examples differ between installations.
    path <- file.path(app_dir, "tests", "fixtures", "excel_two_sheets.xlsx")
    stopifnot(file.exists(path))
    data <- pp_read_dataset(path,"excel_two_sheets.xlsx",sheet="mtcars")
    stopifnot(nrow(data)==32L)
    close_to(data$mpg[1],21)
    control <- pp_read_dataset(path,"excel_two_sheets.xlsx",sheet="Control")
    stopifnot(nrow(control)==1L)
    close_to(control$mpg[1],-1)
  })
  check("Excel import finds a header below title rows and explains sheets without numeric data", {
    path <- file.path(app_dir, "tests", "fixtures", "excel_header_offset.xlsx")
    stopifnot(file.exists(path))
    data <- pp_read_dataset(path,"excel_header_offset.xlsx",sheet="Offset")
    stopifnot(identical(names(data),c("Period","Demand","Note","Column F")),attr(data,"pp_header_row")==4L,nrow(data)==4L)
    close_to(data$Period,1:4)
    close_to(data$Demand,c(120,135,128,150))
    stopifnot(identical(data$Note,c("pilot",NA,NA,NA)))
    fails(pp_read_dataset(path,"excel_header_offset.xlsx",sheet="TextOnly"),"no numeric data column")
    stopifnot(pp_guess_time_unit(as.Date(c("2026-01-01","2026-02-01","2026-03-01")))=="month",
              pp_guess_time_unit(as.Date(c("2026-01-05","2026-01-12")))=="week",
              pp_guess_time_unit(c("2026-01-01","2026-01-02"))=="day",pp_guess_time_unit(1:3)=="period")
  })
  check("A wrong cell in the only numeric column is imported and named by its row", {
    path <- tempfile(fileext=".csv")
    on.exit(unlink(path),add=TRUE)
    dates <- sprintf("2024-%02d-01",1:6)
    writeLines(c("Date,Demand",paste(dates,c(10,12,"abc",15,11,14),sep=",")),path)
    data <- pp_read_dataset(path,"wrong_cell.csv")
    wrong <- pp_wrong_number(data,"Date")
    stopifnot(nrow(data)==6L,wrong$column=="Demand",wrong$row==3L,wrong$value=="abc")
    writeLines(c("Name,Note",paste(c("a","b","c"),"text",sep=",")),path)
    fails(pp_read_dataset(path,"text_only.csv"),"no numeric data column")
  })
  check("Data editing maps DT columns correctly and deletion uses the confirmed selection", {
    shiny::testServer(data_management_server,{
      session$setInputs(period_column="Period",target="Demand",time_unit="period")
      session$setInputs(add_row=1)
      stopifnot(nrow(rv$data)==1L,is.na(rv$data$Demand[1]),rv$data$Period[1]==1)
      session$setInputs(table_cell_edit=list(row=1L,col=1L,value="10"))
      close_to(rv$data$Demand[1],10)
      close_to(bundle()$y,10)
      session$setInputs(add_row=2)
      session$setInputs(table_cell_edit=list(row=2L,col=1L,value="20"))
      close_to(bundle()$y,c(10,20))
      session$setInputs(table_rows_selected=1L,delete_rows=1)
      session$setInputs(table_rows_selected=2L,confirm_delete=1)
      close_to(rv$data$Demand,20)
      session$setInputs(table_rows_selected=1L,delete_rows=2)
      session$setInputs(add_row=3)
      session$setInputs(confirm_delete=2)
      stopifnot(nrow(rv$data)==2L)
    })
  })
  check("Add row respects regular spacing and never guesses across gaps", {
    shiny::testServer(data_management_server,{
      session$setInputs(period_column="Period",target="Demand",time_unit="period")
      rv$data <- data.frame(Period=c(2,4,6,8),Demand=1:4)
      session$setInputs(add_row=1)
      close_to(rv$data$Period[5],10)
      stopifnot(is.na(rv$data$Demand[5]))
      session$setInputs(table_cell_edit=list(row=5L,col=1L,value="5"))
      close_to(bundle()$y,1:5)
      rv$data <- data.frame(Period=7,Demand=3)
      session$setInputs(add_row=2)
      close_to(rv$data$Period[2],8)
      rv$data <- data.frame(Period=c(0.5,1,1.5),Demand=1:3)
      session$setInputs(add_row=3)
      close_to(rv$data$Period[4],2)
      rv$data <- data.frame(Period=c(2,4,8),Demand=1:3)
      session$setInputs(add_row=4)
      stopifnot(is.na(rv$data$Period[4]))
      rv$data <- data.frame(Period=c(3,1,2),Demand=1:3)
      session$setInputs(add_row=5)
      stopifnot(is.na(rv$data$Period[4]))
      rv$data <- data.frame(Period=as.Date(c("2026-01-01","2026-02-01")),Demand=1:2)
      session$setInputs(add_row=6)
      stopifnot(nrow(rv$data)==3L,is.na(rv$data$Period[3]))
    })
  })
  check("Shiny method module invalidates results when settings change", {
    shiny::testServer(forecasting_method_server,args=list(method="moving_average",data_bundle=shiny::reactive({
      list(y=c(10,20,30,20,40,30),name="Demand",labels=as.character(1:7),revision=0L)
    })),{
      session$setInputs(parameter_mode="manual",n=3,run=0)
      session$flushReact()
      session$setInputs(run=1)
      close_to(ready()$forecast,30)
      session$setInputs(n=2)
      stopifnot(is.null(ready()))
      session$setInputs(run=2)
      close_to(ready()$forecast,35)
    })
  })
  check("Seasonal ARIMA selection uses the explicit cycle and includes seasonal orders", {
    data <- 100 + 0.5*(1:48) + rep(c(-8,2,9,-3),12) + sin(1:48)
    result <- pp_box_jenkins(data,"auto_arima",period=4,seasonal_search=TRUE,max_p=2,max_q=2)
    orders <- forecast::arimaorder(result$details$model)
    stopifnot(is.finite(result$forecast),"D" %in% names(orders),isTRUE(result$parameters$Seasonal_search))
  })
  check("Forecasts several periods ahead follow each method's rule and start at the next-period forecast", {
    y <- c(10, 20, 30, 20, 40, 30)
    close_to(pp_ahead(pp_moving_average(y, n = 3), 4)$Forecast, rep(30, 4))
    close_to(pp_ahead(pp_weighted_average(y, 3, c(.5, .3, .2)), 3)$Forecast, rep(.5*30 + .3*40 + .2*20, 3))
    ses <- pp_smoothing(y, "ses", alpha = .3, init_mode = "manual", init_count = 1, init_level = 10)
    close_to(pp_ahead(ses, 5)$Forecast, rep(ses$forecast, 5))
    # Course problem 8: the factors of the four quarters times the deseasonalized level, 120.
    course <- c(80, 120, 160, 100, 90, 130, 170, 110)
    close_to(pp_ahead(pp_seasonal_factors(course, 4), 4)$Forecast, 120 * c(170, 250, 330, 210) / 240)
    rotated <- pp_seasonal_factors(course, 4, start_phase = 2)   # row 8 is season 1, so seasons 2, 3, 4, 1, 2 follow
    close_to(pp_ahead(rotated, 5)$Forecast, rotated$parameters$Deseasonalized_level * rotated$details$seasonal$Factor[c(2, 3, 4, 1, 2)])
    # Decomposition: an independent least-squares line on the adjusted data, extended, with the factor of
    # each later period (factors are listed from the season of the first row; 22 rows end mid-cycle).
    data <- 100 + 2 * (1:22) + rep(c(-8, 3, 9, -4), length.out = 22) + rep(c(.5, -.3, .2), length.out = 22)
    for (type in c("additive", "multiplicative")) {
      result <- pp_seasonal_decomposition(data, 4, type)
      position <- seq_along(data)
      line <- stats::lm(adjusted ~ position, data.frame(adjusted = result$details$decomposition$Adjusted, position = position))
      trend <- as.numeric(stats::predict(line, data.frame(position = 22 + 1:9)))
      factor <- result$details$seasonal$Factor[((22 + 1:9 - 1) %% 4) + 1]
      later <- pp_ahead(result, 9)
      close_to(later$Forecast, if (type == "additive") trend + factor else trend * factor)
      close_to(later$Forecast[1], result$forecast)
    }
    # Box-Jenkins against stats::arima and predict(). forecast::Arima reports the residual variance with a
    # degrees-of-freedom correction, SSR / (n - d - number of coefficients), and its intervals use it.
    z <- stats::qnorm(0.975)
    cases <- list(list(as.numeric(datasets::LakeHuron), "arima", c(1, 0, 0), TRUE),
                  list(as.numeric(datasets::WWWusage), "arima", c(1, 1, 1), FALSE),
                  list(as.numeric(datasets::austres), "arima", c(0, 1, 1), TRUE))
    for (case in cases) {
      series <- case[[1]]; order <- case[[3]]; n <- length(series); drift <- case[[4]] && order[2] == 1
      result <- pp_box_jenkins(series, case[[2]], p = order[1], d = order[2], q = order[3], include_constant = case[[4]])
      reference <- if (drift) stats::arima(series, order = order, xreg = seq_len(n), method = "ML")
                   else stats::arima(series, order = order, method = "ML")
      predicted <- if (drift) stats::predict(reference, n.ahead = 12, newxreg = n + 1:12) else stats::predict(reference, n.ahead = 12)
      corrected <- sum(stats::residuals(reference)^2) / (n - order[2] - length(stats::coef(reference)))
      spread <- z * as.numeric(predicted$se) * sqrt(corrected / reference$sigma2)
      later <- pp_ahead(result, 12)
      close_to(later$Forecast, as.numeric(predicted$pred), 1e-6)
      close_to(cbind(later$Lower_95, later$Upper_95), cbind(as.numeric(predicted$pred) - spread, as.numeric(predicted$pred) + spread), 1e-6)
      close_to(later$Forecast[1], result$forecast)
    }
    fails(pp_ahead(ses, 0), "Periods ahead must be an integer between 1 and 60.")
    fails(pp_ahead(ses, 61), "Periods ahead must be an integer between 1 and 60.")
    fails(pp_ahead(ses, 2.5), "Periods ahead must be an integer between 1 and 60.")
  })
  check("Labels of later periods continue the calendar, the numbers or the text of the period column", {
    later <- function(values, unit = "period", ahead = 3L) {
      index <- pp_index(values, if (is.null(values)) 2L else length(values), unit, ahead)
      stopifnot(identical(index$future[1], tail(index$labels, 1L)))   # the first is the next-period label
      index$future
    }
    stopifnot(identical(later(c("1949-11", "1949-12"), "month"), c("1950-01", "1950-02", "1950-03")),
              identical(later(as.Date(c("2025-07-01", "2025-10-01")), "quarter"), c("2026 Q1", "2026 Q2", "2026 Q3")),
              identical(later(as.Date(c("2024-01-01", "2025-01-01")), "year"), c("2026", "2027", "2028")),
              identical(later(as.Date(c("2026-12-14", "2026-12-21")), "week"), c("2026-12-28", "2027-01-04", "2027-01-11")),
              identical(later(c("2026-12-30", "2026-12-31"), "day"), c("2027-01-01", "2027-01-02", "2027-01-03")),
              identical(later(as.POSIXct(c("2026-12-31 22:00", "2026-12-31 23:00"), tz = "UTC"), "hour"),
                        c("2027-01-01 00:00", "2027-01-01 01:00", "2027-01-01 02:00")),
              identical(later(c(0.1, 0.2, 0.3)), c("0.4", "0.5", "0.6")),
              identical(later(c(5, 10, 15), ahead = 2L), c("20", "25")),
              identical(later(c("Jan-49", "Feb-49")), c("After Feb-49", "After Feb-49 (+2)", "After Feb-49 (+3)")),
              identical(later(NULL), c("3", "4", "5")),
              identical(later(c("Jan-49", "Feb-49"), ahead = 1L), "After Feb-49"))
  })
  check("Periods ahead changes the table without refitting and refuses values above the limit", {
    holt_data <- list(y = c(10, 12, 15, 14, 18), name = "Demand", labels = as.character(1:6), future = as.character(6:65), revision = 0L)
    shiny::testServer(forecasting_method_server, args = list(method = "holt", data_bundle = shiny::reactive(holt_data)), {
      session$setInputs(parameter_mode = "manual", alpha = .5, beta = .5, init_mode = "manual", init_count = 1,
                        init_level = 10, init_slope = 2, horizon = 3, run = 0)
      session$flushReact()
      session$setInputs(run = 1)
      fitted <- ready()
      close_to(ahead()$Forecast, c(19.296875, 21.125, 22.953125))   # L5 = 17.46875, G5 = 1.828125
      stopifnot(identical(ahead()$Period, c("6", "7", "8")), identical(ahead()$Ahead, 1:3))
      session$setInputs(horizon = 2)
      stopifnot(identical(ready(), fitted), nrow(ahead()) == 2L)
      for (bad in list(0, 2.5, 61, NA_real_)) {
        session$setInputs(horizon = bad)
        stopifnot(is.null(ahead()), identical(ready(), fitted),
                  grepl("Periods ahead to forecast must be a whole number from 1 to 12. You have 5 observations.", output$ahead_note$html, fixed = TRUE))
      }
    })
    # A falling trend extended past zero is shown as it is, with a note.
    falling <- list(y = c(50, 40, 30, 20, 10), name = "Demand", labels = as.character(1:6), future = as.character(6:65), revision = 0L)
    shiny::testServer(forecasting_method_server, args = list(method = "holt", data_bundle = shiny::reactive(falling)), {
      session$setInputs(parameter_mode = "manual", alpha = .5, beta = .5, init_mode = "manual", init_count = 1,
                        init_level = 50, init_slope = -10, horizon = 1, run = 0)
      session$flushReact()
      session$setInputs(run = 1)
      stopifnot(!isTRUE(grepl("negative", output$ahead_note$html)))
      session$setInputs(horizon = 3)
      close_to(ahead()$Forecast, c(0, -10, -20))
      stopifnot(grepl("Some later forecasts are negative", output$ahead_note$html, fixed = TRUE))
    })
    # A bundle without later labels falls back to row numbers.
    shiny::testServer(forecasting_method_server, args = list(method = "moving_average", data_bundle = shiny::reactive(
      list(y = c(10, 20, 30, 20, 40, 30), name = "Demand", labels = as.character(1:7), revision = 0L))), {
      session$setInputs(parameter_mode = "manual", n = 3, horizon = 2, run = 0)
      session$flushReact()
      session$setInputs(run = 1)
      stopifnot(identical(ahead()$Period, c("7", "8")))
      close_to(ahead()$Forecast, c(30, 30))
    })
  })
  check("Weighted MA weight search: exact minimum MSE on the simplex, checked by optimality conditions", {
    # The minimum of a convex quadratic over {w >= 0, sum w = 1} holds when every partial derivative is at
    # least the weighted mean derivative and equals it wherever a weight is positive (KKT conditions).
    kkt <- function(series, n, w) {
      rows <- seq.int(n + 1L, length(series))
      lagged <- vapply(seq_len(n), function(i) series[rows - i], numeric(length(rows)))
      residual <- series[rows] - matrix(lagged, length(rows), n) %*% w
      gradient <- -2 * crossprod(matrix(lagged, length(rows), n), residual) / length(rows)
      level <- sum(w * gradient); tolerance <- 1e-7 * max(1, abs(gradient))
      stopifnot(all(gradient >= level - tolerance), all(abs(gradient[w > 1e-9] - level) <= tolerance),
                all(w >= 0), abs(sum(w) - 1) < 1e-12)
    }
    datasets <- list(nile = as.numeric(datasets::Nile), lake = as.numeric(datasets::LakeHuron),
      gas = as.numeric(datasets::UKgas), precip = as.numeric(datasets::precip), www = as.numeric(datasets::WWWusage),
      short = c(10, 12, 9, 14, 11), constant = rep(5, 12))
    for (name in names(datasets)) for (n in 1:6) {
      series <- datasets[[name]]
      if (length(series) <= n) next
      result <- pp_weighted_average(series, n, mode = "auto")
      kkt(series, n, result$details$weights)
      # The fitted values and metrics use the found weights exactly as a manual entry would.
      manual <- pp_weighted_average(series, n, result$details$weights)
      close_to(result$fitted, manual$fitted); close_to(result$metrics$mse, manual$metrics$mse)
    }
    # A grid of weights in steps of 0.005 never beats the search (Nile, N = 3, interior optimum).
    nile <- datasets$nile
    found <- pp_weighted_average(nile, 3, mode = "auto")
    close_to(found$details$weights, c(0.5037, 0.2532, 0.2431), tolerance = 1e-3)
    grid <- seq(0, 1, by = 0.005)
    best_grid <- Inf
    for (a in grid) for (b in grid[grid <= 1 - a + 1e-12]) best_grid <- min(best_grid,
      pp_weighted_average(nile, 3, c(a, b, max(0, 1 - a - b)))$metrics$mse)
    stopifnot(found$metrics$mse <= best_grid)
    # Quarterly gas demand: the best 4-period weights put everything on the same quarter a year earlier.
    close_to(pp_weighted_average(datasets$gas, 4, mode = "auto")$details$weights, c(0, 0, 0, 1))
    stopifnot(grepl("Minimum MSE", pp_weighted_average(nile, 2, mode = "auto")$parameters$Selection, fixed = TRUE))
    fails(pp_weighted_average(nile, 11, mode = "auto"), "N must be an integer between 1 and 10")
    fails(pp_weighted_average(c(1, 2, 3), 3, mode = "auto"), "at least N + 1 = 4 observations")
    if (requireNamespace("quadprog", quietly = TRUE)) for (n in 2:5) {
      rows <- seq.int(n + 1L, length(nile))
      differences <- matrix(nile[rows], length(rows), n) - vapply(seq_len(n), function(i) nile[rows - i], numeric(length(rows)))
      qp <- quadprog::solve.QP(crossprod(differences) / 1e6 + diag(1e-12, n), rep(0, n),
        cbind(1, diag(n)), c(1, rep(0, n)), meq = 1)$solution
      reference <- pp_weighted_average(nile, n, pmax(qp, 0) / sum(pmax(qp, 0)))$metrics$mse
      stopifnot(pp_weighted_average(nile, n, mode = "auto")$metrics$mse <= reference * (1 + 1e-9))
    }
  })

  check("Smoothing defaults to S0 before the first observation for manual SES and Holt", {
    shiny::testServer(forecasting_method_server, args = list(method = "ses", data_bundle = shiny::reactive(
      list(y = 540, name = "Demand", labels = c("1", "2"), revision = 0L))), {
      session$setInputs(parameter_mode = "manual", alpha = 0.25, init_mode = "manual", init_count = NA,
                        init_level = 500, horizon = 1, run = 0)
      session$flushReact()
      session$setInputs(run = 1)
      close_to(ready()$forecast, 510)
      stopifnot(grepl("level S0 applies", paste(output$extra_details$html, collapse = ""), fixed = TRUE))
    })
    shiny::testServer(forecasting_method_server, args = list(method = "weighted_average", data_bundle = shiny::reactive(
      list(y = as.numeric(datasets::Nile), name = "Flow", labels = as.character(1:101), revision = 0L))), {
      session$setInputs(n = 3, parameter_mode = "auto", weights = "not used", horizon = 1, run = 0)
      session$flushReact()
      session$setInputs(run = 1)
      close_to(ready()$details$weights, c(0.5037, 0.2532, 0.2431), tolerance = 1e-3)
    })
  })

  check("Learning curve: course midterm problem 2 and the doubling rule", {
    # a = 1200 labor hours, 80% curve: b = -ln(0.8)/ln(2) = 0.3219 and Y(10) = 1200 x 10^-0.3219 = 571.81.
    curve <- learning_curve(1200, 0.8, 10, 50)
    close_to(curve$b, 0.321928094887, 1e-10)
    close_to(curve$unit_time, 571.812, 1e-6)
    total <- 0
    for (u in 1:10) total <- total + 1200 * exp(-curve$b * log(u))
    close_to(c(curve$cumulative, curve$average), c(total, total / 10))
    close_to(curve$doubling$Unit, 2^(0:5))
    close_to(curve$doubling$Ratio_to_previous[-1], rep(0.8, 5))
    close_to(curve$doubling$Time_per_unit, 1200 * 0.8^(0:5))
    close_to(learning_curve(100, 0.9, 1, 2)$unit_time, 100)
    fails(learning_curve(0, 0.8), "greater than 0")
    fails(learning_curve(100, 0), "greater than 0")
    fails(learning_curve(100, 0.8, 0), "Unit to evaluate must be an integer")
    fails(learning_curve(100, 1.2), "Learning rate must be a number greater than 0 and at most 1")
    fails(learning_curve(NA, 0.8), "Time for the first unit must be a number greater than 0")
    shiny::testServer(learning_server, {
      session$setInputs(first_time = 1200, rate = 0.8, unit = 10, units = 50)
      html <- paste(output$summary$html, collapse = "")
      stopifnot(grepl("571.812", html, fixed = TRUE), grepl("0.321928", html, fixed = TRUE))
      session$setInputs(first_time = -5)
      stopifnot(grepl("greater than 0", paste(output$summary$html, collapse = ""), fixed = TRUE))
    })
    html <- htmltools::renderTags(learning_ui("learning"))$html
    stopifnot(grepl("learning-first_time", html, fixed = TRUE), grepl("learning-unit", html, fixed = TRUE))
    # The page keeps a slider's value when Tab moves focus onto it (checked in a browser; this guards the script).
    head <- as.character(htmltools::renderTags(pp_presentation_styles())$head)
    stopifnot(grepl("classList.contains('irs-line')", head, fixed = TRUE),
              grepl("slider.coords.p_gap = slider.coords.p_handle / 2", head, fixed = TRUE))
  })

  check("Box-Jenkins estimates in course notation: c, a and b give the model's own forecast", {
    # Course midterm problem 10: U(t) = 4 + 0.3 U(t-1) - 0.5 e(t-1) + e(t). R stores ma1 = -0.5 and the
    # mean of U, 4 / (1 - 0.3). With U76 = 6 and e76 = 0 the forecast is U77 = 5.8 and D77 = 118 + 5.8.
    set.seed(10)
    u <- as.numeric(stats::arima.sim(list(ar = 0.3, ma = -0.5), n = 300)) + 4 / 0.7
    demand <- 100 + cumsum(u)
    fixed <- forecast::Arima(demand, order = c(1, 1, 1), include.drift = TRUE, fixed = c(0.3, -0.5, 4 / 0.7))
    course <- pp_course_notation(fixed)
    close_to(course$table$Value, c(4, 0.3, 0.5))
    stopifnot(identical(course$table$Term, c("c", "a1", "b1")),
      identical(course$equation, "U(t) = 4 + 0.3 U(t-1) + e(t) - 0.5 e(t-1), where U(t) = D(t) - D(t-1)"))
    close_to(118 + course$table$Value[1] + course$table$Value[2] * (118 - 112) - course$table$Value[3] * 0, 123.8)
    # For fitted models, D(n+1) from c, a, b and the last residuals equals R's one-step forecast.
    # W(t) is the differenced series; D(n+1) = W(n+1) minus the differenced value of the series with 0 appended.
    one_step <- function(model, series) {
      table <- pp_course_notation(model)$table
      s <- model$arma[5]; d <- model$arma[6]; D <- model$arma[7]
      differenced <- function(x) {
        if (D > 0) x <- diff(x, lag = s, differences = D)
        if (d > 0) x <- diff(x, differences = d)
        x
      }
      w <- differenced(series)
      e <- as.numeric(stats::residuals(model))
      lag <- function(terms) as.integer(sub("^[ab]", "", terms))
      a <- table[grepl("^a", table$Term), ]; b <- table[grepl("^b", table$Term), ]
      constant <- if ("c" %in% table$Term) table$Value[table$Term == "c"] else 0
      next_w <- constant + sum(a$Value * w[length(w) + 1 - lag(a$Term)]) - sum(b$Value * e[length(e) + 1 - lag(b$Term)])
      next_w - tail(differenced(c(series, 0)), 1)
    }
    fitted <- pp_box_jenkins(demand, "arima", 1, 1, 1)
    close_to(one_step(fitted$details$model, demand), fitted$forecast, 1e-8)
    lake <- as.numeric(datasets::LakeHuron)
    arma <- pp_box_jenkins(lake, "arima", 2, 0, 1)
    close_to(one_step(arma$details$model, lake), arma$forecast, 1e-8)
    close_to(arma$details$course$table$Value[1], stats::coef(arma$details$model)[["intercept"]] *
      (1 - sum(stats::coef(arma$details$model)[c("ar1", "ar2")])))
    stopifnot(identical(arma$details$course$table$Term, c("c", "a1", "a2", "b1")))
    # Without a constant there is no c.
    plain <- pp_box_jenkins(as.numeric(datasets::WWWusage), "arima", 1, 2, 0)
    stopifnot(identical(plain$details$course$table$Term, "a1"), startsWith(plain$details$course$equation, "V(t) = "))
    # Seasonal models are multiplied out. The a and b values must equal the expanded polynomials that
    # stats::arima itself filters with (model$phi and -model$theta), with zeros at every other lag.
    expanded <- function(model) {
      table <- pp_course_notation(model)$table
      phi <- model$model$phi; theta <- model$model$theta
      a <- numeric(length(phi)); b <- numeric(length(theta))
      for (row in which(grepl("^a", table$Term))) a[as.integer(sub("a", "", table$Term[row]))] <- table$Value[row]
      for (row in which(grepl("^b", table$Term))) b[as.integer(sub("b", "", table$Term[row]))] <- table$Value[row]
      close_to(a, phi, 1e-12); close_to(b, -theta, 1e-12)
    }
    airline <- forecast::Arima(log(datasets::AirPassengers), order = c(0, 1, 1), seasonal = c(0, 1, 1))
    seasonal <- pp_course_notation(airline)
    stopifnot(identical(seasonal$table$Term, c("b1", "b12", "b13")),
      grepl("where W(t) = U(t) - U(t-12) and U(t) = D(t) - D(t-1)", seasonal$equation, fixed = TRUE),
      grepl("multiplied out", seasonal$note, fixed = TRUE))
    close_to(seasonal$table$Value[3], -prod(stats::coef(airline)[c("ma1", "sma1")]))
    expanded(airline)
    expanded(forecast::Arima(log(datasets::AirPassengers), order = c(2, 1, 1), seasonal = c(1, 1, 1)))
    expanded(forecast::Arima(datasets::nottem, order = c(1, 0, 1), seasonal = c(1, 0, 1), method = "ML"))
    # One seasonal difference with drift: the mean of W(t) = D(t) - D(t-12) is 12 x drift, and the
    # constant also carries the seasonal AR factor. Pure AR models reproduce R's forecast exactly.
    set.seed(3)
    trend <- 200 + 2 * (1:96) + 30 * sin(2 * pi * (1:96) / 12) + as.numeric(stats::arima.sim(list(ar = 0.5), 96)) * 5
    drifting <- forecast::Arima(stats::ts(trend, frequency = 12), order = c(1, 0, 0), seasonal = c(2, 1, 0), include.drift = TRUE)
    course <- pp_course_notation(drifting)
    stopifnot(identical(course$table$Term, c("c", "a1", "a12", "a13", "a24", "a25")),
      grepl("where W(t) = D(t) - D(t-12)", course$equation, fixed = TRUE), grepl("12 x drift", course$note, fixed = TRUE))
    close_to(course$table$Value[1], 12 * stats::coef(drifting)[["drift"]] * (1 - sum(course$table$Value[-1])))
    close_to(one_step(drifting, trend), as.numeric(forecast::forecast(drifting, h = 1)$mean), 1e-10)
    expanded(drifting)
    temperatures <- forecast::Arima(datasets::nottem, order = c(1, 0, 0), seasonal = c(2, 0, 0), method = "ML")
    close_to(one_step(temperatures, as.numeric(datasets::nottem)), as.numeric(forecast::forecast(temperatures, h = 1)$mean), 1e-10)
  })

  check("Season length suggestion, Winters search and the ARIMA edge note", {
    stopifnot(pp_guess_season(pp_example_demand()$Demand) == 4, pp_guess_season(as.numeric(datasets::AirPassengers)) == 12,
      is.na(pp_guess_season(1:30)), is.na(pp_guess_season(c(5, 6, 7))), is.na(pp_guess_season(rep(4, 20))))
    winters <- pp_smoothing(c(97.3, 129.5, 96.4, 68.2, 94.1, 119.9, 92.4, 61.1, 90.8, 117.7, 90.9, 61.9, 84.9, 109.6, 83.3, 60.2, 79.2, 102.7, 74.5),
      "winters", "auto", period = 4L, type = "additive")
    stopifnot(winters$metrics$mse < 9.99)
    edge <- pp_box_jenkins(c(108.1, 144.8, 174.6, 133, 114.9, 86.3, 67.8, 100.6, 137.9, 126.8, 137.1, 99, 51.7, 87.8, 95.8, 121.3, 141.1, 84.6, 71.8, 73.3, 51.6, 114.2))
    stopifnot(any(grepl("not invertible", edge$warnings)))
  })

  check("Damaged and header-only files get a plain message", {
    message_of <- function(expr) tryCatch({ expr; "" }, error = conditionMessage)
    damaged <- tempfile(fileext = ".xlsx"); writeLines("not a workbook", damaged)
    text <- message_of(pp_read_dataset(damaged, "damaged.xlsx"))
    stopifnot(grepl("could not be opened", text), !grepl(basename(damaged), text, fixed = TRUE))
    headers <- tempfile(fileext = ".csv"); writeLines("Period,Demand", headers)
    stopifnot(grepl("no data rows", message_of(pp_read_dataset(headers, "headers.csv"))))
    unlink(c(damaged, headers))
  })

  # Workbooks of the Excel test of January 2027. The names of these checks start with the finding they cover.
  excel_file <- function(name) file.path(app_dir, "tests", "fixtures", "excel_findings", paste0(name, ".xlsx"))
  read_excel <- function(name, sheet = "Data", ...) pp_read_dataset(excel_file(name), paste0(name, ".xlsx"), sheet = sheet, ...)
  average_3 <- function(y) pp_moving_average(y, n = 3)$forecast
  # A worksheet built cell by cell, so numbers and text can share a column. NA is an empty cell.
  sheet_cells <- function(...) {
    rows <- list(...)
    columns <- lapply(seq_along(rows[[1L]]), function(j) lapply(rows, function(row) row[[j]]))
    structure(columns, names = paste0("c", seq_along(columns)), row.names = seq_along(rows), class = "data.frame")
  }
  check("B01 text cells inside a table never replace the real header", {
    for (name in c("mixed", "prefix", "numerictext", "mixed2")) {
      data <- read_excel(name)
      stopifnot(identical(names(data), c("Period", "Demand")), attr(data, "pp_header_row") == 1L, identical(data$Period, as.numeric(1:8)))
      close_to(average_3(data$Demand), 70)
    }
    data <- read_excel("midtext")
    wrong <- pp_wrong_number(data, "Period")
    stopifnot(nrow(data) == 8L, wrong$column == "Demand", wrong$row == 3L, wrong$value == "N/A")
    header <- function(...) attr(pp_table_from_cells(sheet_cells(...)), "pp_header_row")
    # A plan whose bad row has more rows below it than above it.
    stopifnot(header(list("Period", "Demand", "Days"), list("Jan", 100, 20), list("Feb", "n/a", NA), list("Mar", 1, 2), list("Apr", 1, 2), list("May", 1, 2)) == 1L,
              header(list("Month", "Demand"), list("Jan", "late"), list("Feb", 2), list("Mar", 3)) == 1L,
              header(list("Hafta no", "Satilan"), list("1", "10"), list(2, 20)) == 1L,
              # Title and information rows above the header are still skipped.
              header(list("Report", "Sales"), list("Version", 3), list("Month", "Demand"), list("Jan", 5), list("Feb", 6)) == 3L,
              header(list("Plant", "Ankara"), list("Month", "Demand"), list("Jan", 5)) == 2L,
              header(list("Plant", "Ankara"), list("Month", "Demand"), list("1", "5"), list("2", "6")) == 2L)
  })
  check("B16 numbers stored as text are read only when they are clear, and codes keep their zeros", {
    stopifnot(identical(attr(read_excel("mixed2"), "pp_text_numbers"), "Demand"),
              identical(pp_text_numbers(c("1.500", "2.000")), c("1.500", "2.000")), identical(pp_text_numbers(c("1.500", "2.25")), c(1.5, 2.25)),
              identical(pp_text_numbers(c("007", "8")), c("007", "8")), identical(pp_text_numbers(c("0.125", NA)), c(0.125, NA)),
              identical(pp_text_numbers(c("10", "abc")), c("10", "abc")))
    data <- pp_table_from_cells(sheet_cells(list("Item_code", "Machine", "Production_rate"), list("7", "1", "5"), list("8", "2", "6")), text_numbers = TRUE)
    stopifnot(identical(data$Item_code, c("7", "8")), identical(data$Machine, c("1", "2")), identical(data$Production_rate, c(5, 6)))
  })

  # The message of a data box after a file is chosen, or the data it passes on.
  upload_of <- function(name) data.frame(name = paste0(name, ".xlsx"), size = 1, type = "", datapath = excel_file(name))
  # A session that keeps the values the server selects in the browser, by input name.
  recording_session <- function(seen) {
    session <- shiny::MockShinySession$new()
    unlockBinding("sendInputMessage", session)
    session$sendInputMessage <- function(inputId, message) assign(sub(".*-", "", inputId), message$value, envir = seen)
    session
  }
  check("B02 a wrong demand cell is named and never replaced by the price series", {
    seen <- new.env()
    shiny::testServer(data_management_server, session = recording_session(seen), {
      session$setInputs(period_column = "Period", target = "Price", time_unit = "period", separator = "auto", decimal = "auto", sheet = "Data")
      session$setInputs(file = upload_of("fallback"))
      stopifnot(identical(seen$target, ""))
      session$setInputs(target = seen$target)
      fails(bundle(), 'Column Demand is not numeric: row 4 holds "hata" (fallback.xlsx, sheet Data, cell B5)')
      session$setInputs(target = "Price") # a deliberate choice is allowed
      close_to(average_3(bundle()$y), 5)
      session$setInputs(target = "")
      session$setInputs(table_cell_edit = list(row = 4L, col = 1L, value = "40"))
      stopifnot(identical(seen$target, "Demand"))
      session$setInputs(target = seen$target)
      close_to(average_3(bundle()$y), 70)
      stopifnot(bundle()$name == "Demand")
    })
  })

  check("B03 a total row is left out with a notice and can be used as data", {
    data <- read_excel("total")
    left <- attr(data, "pp_left_out")
    stopifnot(nrow(data) == 8L, is.numeric(data$Period), left$row == 10L, left$text == "Total | 360", left$kind == "summary",
              nrow(read_excel("total", keep_summary = TRUE)) == 9L)
    stopifnot(all(pp_summary_label(c("Total", "Grand Total:", "TOPLAM", "Genel Toplam", "Ara toplam", "Ortalama", "Total 2026", "Toplam (2026)", "Total - 2026"))),
              !any(pp_summary_label(c("Jan", "Totally new item", "Total station", "Sumac", "A-1", "Meaning", "SUM-123", "SUM123", "Total 5", "TOTAL-2026"))))
    path <- tempfile(fileext = ".csv"); writeLines(c("Period;Demand", "1;10,5", "2;20,5", "Toplam;31"), path)
    data <- pp_read_dataset(path, "total.csv")
    stopifnot(identical(data$Period, 1:2), identical(data$Demand, c(10.5, 20.5)), attr(data, "pp_left_out")$row == 4L)
    unlink(path)
    seen <- new.env()
    shiny::testServer(data_management_server, session = recording_session(seen), {
      session$setInputs(period_column = "Period", target = "Demand", time_unit = "period", separator = "auto", decimal = "auto")
      session$setInputs(file = upload_of("total"))
      stopifnot(length(bundle()$y) == 8L, bundle()$labels[9] == "9", grepl("row 10 (Total | 360)", output$left_out$html, fixed = TRUE))
      close_to(average_3(bundle()$y), 70)
      session$setInputs(left_out_summary = 1)
      stopifnot(length(bundle()$y) == 9L, grepl("Leave it out", output$left_out$html, fixed = TRUE))
      close_to(average_3(bundle()$y), 170)
      session$setInputs(left_out_summary = 2)
      close_to(average_3(bundle()$y), 70)
    })
  })

  check("B04, B18 an unfinished last record stays in the table and real notes are listed with their text", {
    for (name in c("planBad", "planNote")) stopifnot(nrow(read_excel(name)) == 4L, !nrow(attr(read_excel(name), "pp_left_out")))
    fails(pp_series(read_excel("partial")$Demand), "rows: 9")
    fails(pp_series(read_excel("missing")$Demand), "rows: 9")
    items <- read_excel("itemsNote")
    stopifnot(identical(items$Item_code, c("A", "B", "C")), is.na(items$Demand[3]))
    data <- read_excel("note")
    stopifnot(nrow(data) == 8L, identical(attr(data, "pp_left_out")$text, "Kaynak: ERP"), attr(data, "pp_left_out")$row == 10L)
    close_to(average_3(data$Demand), 70)
    # A total without a stored value and a note below it are both left out.
    data <- pp_table_from_cells(sheet_cells(list("Month", "Demand"), list("Jan", 5), list("Feb", 6), list("Total", NA), list(NA, NA), list("Source ERP export", NA)))
    stopifnot(nrow(data) == 2L, identical(attr(data, "pp_left_out")$kind, c("summary", "note")))
  })

  # Uploads one workbook with the period and series chosen, and gives the message or the last period label.
  forecast_state <- function(name, period, target, time_unit = "period") {
    seen <- new.env(); out <- NULL
    shiny::testServer(data_management_server, session = recording_session(seen), {
      session$setInputs(period_column = "", target = "", time_unit = time_unit, separator = "auto", decimal = "auto", sheet = "Data")
      session$setInputs(file = upload_of(name))
      session$setInputs(period_column = period, target = target, time_unit = time_unit)
      state <- tryCatch(bundle(), error = conditionMessage)
      out <<- list(state = state, target = seen$target, period = seen$period_column, status = paste(output$status$html, collapse = ""),
                   left = tryCatch(paste(output$left_out$html, collapse = ""), error = function(e) ""), summary = paste(output$summary$html, collapse = ""))
    })
    out
  }
  check("B15 mixed period cells: repeated numbers and wrong dates are named, labels keep working", {
    for (name in c("dup", "duptext")) stopifnot(grepl("3 appears in rows 3 and 4", forecast_state(name, "Period", "Demand")$state))
    stopifnot(grepl("row 2 (2026-02-30)", forecast_state("badDate", "Date", "Demand", "month")$state, fixed = TRUE),
      grepl("row 2 (2026/02/30)", forecast_state("badDate2", "Date", "Demand", "month")$state, fixed = TRUE),
      is.list(forecast_state("badDate2", "", "Demand")$state))
    stopifnot(is.null(pp_text_dates(c("Jan", "Feb", "Jan"))), identical(pp_index(c("Jan", "Feb", "Jan"), 3)$labels[1:3], c("Jan", "Feb", "Jan")),
      identical(pp_text_dates(c("2026/01/01", "2026/02/01")), as.Date(c("2026-01-01", "2026-02-01"))),
      identical(pp_index(c("2026-01-01", "2026/02/01", "2026-03-01"), 3, "month")$future, "2026-04"),
      is.null(pp_text_dates(c("2025/26", "2026/27"))),
      grepl("Row 3 of the period column holds text \\(March\\)", pp_index(c("1", "2", "March", "4"), 4)$note),
      grepl("3 appears in rows 3 and 4", tryCatch(pp_index(c("1", "2", "3", "3", "x"), 5), error = conditionMessage)),
      !grepl("between numbers", pp_index(c("Jan", "Feb", "Mar"), 3)$note))
  })
  check("B17 a table without a header keeps its first record and asks for the columns", {
    asked <- forecast_state("headerless", "", "")
    stopifnot(asked$target == "", asked$period == "", grepl("no column names", asked$state), grepl("Column A, Column B", asked$left))
    chosen <- forecast_state("headerless", "Column A", "Column B")$state
    stopifnot(length(chosen$y) == 8L, average_3(chosen$y) == 70, tail(chosen$labels, 1L) == "9")
    header_of <- function(...) attr(pp_table_from_cells(sheet_cells(...)), "pp_header_row")
    stopifnot(is.null(header_of(list("Jan", 10), list("Feb", 20))), is.null(header_of(list(1, 10), list(2, 20), list("Checked by", "Ali"))),
      header_of(list("Department", 1, 2), list(1, 0, 3), list(2, 4, 0)) == 1L, header_of(list(NA, 1, 2), list(1, 0, 3), list(2, 4, 0)) == 1L,
      header_of(list("Hat", 2024, 2025), list("A", 5, 6)) == 1L)
    matrix <- read_excel("layoutNum", sheet = "Trips", text_numbers = FALSE)
    stopifnot(identical(names(matrix), c("Department", "1", "2")), nrow(matrix) == 2L)
    csv <- tempfile(fileext = ".csv"); on.exit(unlink(csv))
    writeLines(sprintf("%d;%d,5", 1:8, 1:8 * 10), csv)
    data <- pp_read_dataset(csv, "x.csv")
    stopifnot(identical(names(data), c("Column A", "Column B")), nrow(data) == 8L, average_3(data[[2L]]) == 70.5, attr(data, "pp_no_header"))
    writeLines(c("Period,Demand", "1,10", "2,20"), csv)
    stopifnot(identical(names(pp_read_dataset(csv, "x.csv")), c("Period", "Demand")))
  })
  check("B19 a decimal comma in Excel text is converted, an unclear one gets advice for Excel", {
    read <- forecast_state("comma", "Period", "Demand")
    stopifnot(average_3(read$state$y) == 70.5, grepl("Decimal comma detected", read$summary))
    stopifnot(identical(pp_text_numbers(c("1,500", "10,5")) + 0, structure(c(1.5, 10.5), comma = TRUE)),
      is.character(pp_text_numbers(c("1,500", "2,750"))), is.character(pp_text_numbers(c("1.500", "10,5"))))
    shiny::testServer(data_management_server, {
      session$setInputs(period_column = "Period", target = "", time_unit = "period", separator = "auto", decimal = "auto", sheet = "Data")
      session$setInputs(file = upload_of("comma"))
      rv$data$Demand <- rep(c("1,500", "2,750"), 4)
      message <- tryCatch(bundle(), error = conditionMessage)
      stopifnot(grepl("can mean 1.500 or 1500. In Excel, store", message), !grepl("CSV", message))
    })
  })

  cat(sprintf("\nMethod checks: %d passed; %d failed.\n",passed,length(failures)))
  if (length(failures)) stop(paste(failures,collapse="\n"),call.=FALSE)
})
