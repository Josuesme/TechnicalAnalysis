# BDA400 Assignment 2 | Reproducible daily historical analysis
# Run from the existing Assignment 2 directory: Rscript --vanilla technical_analysis.R
if (dir.exists(".r-library")) .libPaths(c(normalizePath(".r-library"), .libPaths()))
options(timeout = 40)
columns <- c("Date","Open","High","Low","Close","Adjusted","Volume")

read_portfolio <- function(path = "portfolio.txt") {
  symbols <- toupper(trimws(readLines(path, warn = FALSE)))
  symbols <- unique(symbols[nzchar(symbols)])
  if (!length(symbols) || any(!grepl("^[A-Z][A-Z0-9.=-]{0,14}$", symbols))) {
    stop("The portfolio is empty or contains an invalid ticker.")
  }
  symbols
}

load_stock_data <- function(path = "portfolio.txt", from = "2024-01-01",
                            through = "2024-12-31", output = "outputs") {
  from <- as.Date(from); through <- as.Date(through)
  if (is.na(from) || is.na(through) || from > through) stop("Invalid date range.")
  dir.create(output, showWarnings = FALSE, recursive = TRUE)
  symbols <- read_portfolio(path)
  frames <- list()
  audit <- list()
  for (sym in symbols) {
    status_message <- "OK"
    raw <- tryCatch({
      x <- quantmod::getSymbols(sym, src = "yahoo", from = from, to = through + 1,
                                auto.assign = FALSE)
      if (!NROW(x)) stop("No observations returned.")
      adj <- if (quantmod::has.Ad(x)) as.numeric(quantmod::Ad(x)) else rep(NA_real_, NROW(x))
      frame <- data.frame(Date = as.Date(zoo::index(x)),
                         Open = as.numeric(quantmod::Op(x)), High = as.numeric(quantmod::Hi(x)),
                         Low = as.numeric(quantmod::Lo(x)), Close = as.numeric(quantmod::Cl(x)),
                         Adjusted = adj, Volume = as.numeric(quantmod::Vo(x)))
      frame <- frame[frame$Date >= from & frame$Date <= through, , drop = FALSE]
      frame <- frame[order(frame$Date), , drop = FALSE]
      if (!nrow(frame) || anyNA(frame$Date) || anyDuplicated(frame$Date) ||
          !any(is.finite(frame$Close))) stop("Missing, duplicated or unusable market observations.")
      frame
    }, error = function(e) {
      status_message <<- conditionMessage(e)
      NULL
    })
    state <- if (is.null(raw)) "FAILED" else "SUCCESS"
    cat(sprintf("%s %s: %s\n", sym, state, status_message))
    audit[[sym]] <- data.frame(Symbol=sym, Status=state, Source="Yahoo Finance (quantmod)",
                              Retrieved_UTC=format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz="UTC"),
                              Requested_Start=as.character(from), Requested_End=as.character(through),
                              Rows=NROW(raw), Message=status_message)
    if (!is.null(raw)) {
      frames[[sym]] <- raw
      write.csv(raw, file.path(output, paste0(sym, "_daily.csv")), row.names=FALSE, na="")
    }
  }
  write.csv(do.call(rbind, audit), file.path(output, "download_log.csv"), row.names=FALSE)
  frames
}

rolling_sma <- function(x, n) {
  out <- rep(NA_real_, length(x))
  if (length(x) >= n) {
    for (i in seq.int(n, length(x))) {
      w <- x[(i-n+1L):i]
      if (all(is.finite(w))) out[i] <- mean(w)
    }
  }
  out
}

calculate_statistics <- function(stock, symbol) {
  stopifnot(identical(names(stock), columns))
  values <- stock$Close[is.finite(stock$Close)]
  if (!length(values)) stop("No valid closing prices.")
  cents <- round(values*100)
  counts <- table(cents)
  top <- max(counts)
  winners <- sort(as.numeric(names(counts)[counts == top]))/100
  modes <- if (top < 2L) "No repeated cent price" else paste(sprintf("%.2f", winners), collapse="; ")
  stock$SMA20 <- rolling_sma(stock$Close, 20)
  stock$SMA50 <- rolling_sma(stock$Close, 50)
  summary <- data.frame(Symbol=symbol, First_Date=min(stock$Date), Last_Date=max(stock$Date),
                        Rows=nrow(stock), Valid_Closes=length(values),
                        Missing_Closes=nrow(stock)-length(values),
                        Mean_USD=mean(values), Median_USD=median(values), Mode_USD=modes,
                        Mode_Frequency=if(top<2L) 0L else as.integer(top), Sample_SD_USD=sd(values),
                        Last_SMA20_USD=tail(stock$SMA20,1L), Last_SMA50_USD=tail(stock$SMA50,1L))
  list(data=stock, summary=summary)
}

validate_statistics <- function(result) {
  d <- result$data; s <- result$summary; x <- d$Close[is.finite(d$Close)]
  eq <- function(a,b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance=1e-9))
  ref_sma <- function(n) {
    if (length(d$Close)<n) return(rep(NA_real_,length(d$Close)))
    as.numeric(stats::filter(d$Close, rep(1/n,n), sides=1))
  }
  mode_values <- round(x*100)
  freqs <- vapply(sort(unique(mode_values)), function(k) sum(mode_values==k), integer(1))
  mode_text <- if (max(freqs) < 2L) "No repeated cent price" else
    paste(sprintf("%.2f", sort(unique(mode_values))[freqs == max(freqs)]/100), collapse="; ")
  tests <- c(schema = identical(names(d), c(columns,"SMA20","SMA50")),
             dates = !anyNA(d$Date) && !anyDuplicated(d$Date) && !is.unsorted(d$Date),
             ranges = all(d$Low<=d$High, na.rm=TRUE) && all(d$Volume>=0, na.rm=TRUE),
             mean = eq(s$Mean_USD, sum(x)/length(x)),
             median = eq(s$Median_USD, unname(quantile(x,.5))),
             mode = identical(s$Mode_USD, mode_text),
             sample_sd = if(length(x)<2L) is.na(s$Sample_SD_USD) else eq(s$Sample_SD_USD,sqrt(var(x))),
             SMA20 = eq(d$SMA20, ref_sma(20)), SMA50 = eq(d$SMA50, ref_sma(50)))
  if (all(is.finite(d$Close)) && nrow(d)>=50) {
    tests <- c(tests, TTR20=eq(d$SMA20,TTR::SMA(d$Close,20)), TTR50=eq(d$SMA50,TTR::SMA(d$Close,50)))
  }
  data.frame(Symbol=s$Symbol, Check=names(tests), Passed=unname(tests))
}

display_stock <- function(result) {
  d <- result$data
  cat(sprintf("\n%s: %d rows, %d source columns, %s to %s\n",
              result$summary$Symbol, nrow(d), length(columns), as.character(min(d$Date)),
              as.character(max(d$Date))))
  cat("First six observations:\n"); print(head(d[,columns]))
  cat("Last six observations:\n"); print(tail(d[,columns]))
  print(result$summary, row.names=FALSE)
}

export_stock_charts <- function(result, out="outputs") {
  d <- result$data; sym <- result$summary$Symbol
  save_plot <- function(suffix, fn) {
    png(file.path(out, paste0(sym,"_",suffix,".png")), width=1200,height=650,res=135)
    on.exit(dev.off(), add=TRUE)
    par(mar=c(4.6,5.0,3.5,1.4), las=1, col.axis="#223344", col.lab="#223344")
    fn()
  }
  save_plot("close", function() {
    plot(d$Date,d$Close,type="l",col="#14536A",lwd=2,main=paste(sym,"| Daily closing price"),
         xlab="Date",ylab="Close (USD)"); grid(col="#DEE5EA"); lines(d$Date,d$Close,col="#14536A",lwd=2)
  })
  save_plot("sma", function() {
    plot(d$Date,d$Close,type="l",col="#627582",ylim=range(c(d$Close,d$SMA20,d$SMA50),na.rm=TRUE),
         main=paste(sym,"| 20- and 50-session moving averages"),xlab="Date",ylab="Price (USD)")
    grid(col="#DEE5EA"); lines(d$Date,d$Close,col="#627582")
    lines(d$Date,d$SMA20,col="#176D93",lwd=2); lines(d$Date,d$SMA50,col="#9A5329",lwd=2)
    legend("topleft",c("Close","SMA 20","SMA 50"),col=c("#627582","#176D93","#9A5329"),
           lty=1,lwd=c(1,2,2),bty="n")
  })
  if (any(is.finite(d$Volume))) save_plot("volume", function() {
    plot(d$Date,d$Volume/1e6,type="h",col="#237A73",main=paste(sym,"| Daily trading volume"),
         xlab="Date",ylab="Volume (million shares)"); grid(col="#DEE5EA")
    segments(d$Date,0,d$Date,d$Volume/1e6,col="#237A73")
  })
}

run_analysis <- function() {
  stocks <- load_stock_data()
  if(!length(stocks)) stop("No real market data imported. Inspect outputs/download_log.csv.")
  results <- Map(calculate_statistics, stocks, names(stocks))
  checks <- do.call(rbind,lapply(results,validate_statistics))
  write.csv(do.call(rbind,lapply(results,"[[","summary")), "outputs/portfolio_summary.csv",row.names=FALSE,na="")
  write.csv(checks,"outputs/validation.csv",row.names=FALSE)
  for (item in results) {
    display_stock(item)
    write.csv(item$data,file.path("outputs",paste0(item$summary$Symbol,"_indicators.csv")),row.names=FALSE,na="")
    export_stock_charts(item)
  }
  cat(sprintf("\nImported %d/%d symbols. Passed %d/%d statistical checks.\n",
              length(stocks),length(read_portfolio()),sum(checks$Passed),nrow(checks)))
  if (!all(checks$Passed) || length(stocks)!=length(read_portfolio())) stop("One or more tickers/checks failed.")
  invisible(results)
}
if (sys.nframe()==0L) run_analysis()

