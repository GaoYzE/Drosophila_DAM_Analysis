# To reuse group names and exclusions in version 1.8, select the Channel_selection.csv saved by
# actgraph_auto().
# Keep Continuous_activity.csv, Continuous_sleep.csv, Continuous_info.csv and
# Continuous_settings.csv in the same folder.
# Select Continuous_activity.csv to redraw the plots or rebuild the Excel workbook.
# DAM 1.8  |  Activity and sleep across consecutive LD and DD days  |  UTF-8  |  R 4.1+
# In RStudio, click Source, then run continuous_auto() in the Console. This script runs on its
# own.
# Select any Monitor TXT file from the batch. Choose 1 for a combined figure, 2 for separate
# plots or 3 for both.
# Raw files are read-only. Only continuous_auto() is exposed to the workspace. Helper functions
# stay in a private environment.

local({
  target <- parent.env(environment())

  # Activity and sleep over consecutive days
  ct <- local({
ct_example_exclusions <- c("3,5,19,23,28,32","3-8,12,17,26-27",
                           "12,14-16,21,23-24,29","1-24,32")
ct_colours <- c("#0072B2","#D55E00","#009E73","#B95C95","#222222","#E69F00","#56B4E9")

ct_read <- function(path) {
  # Parse English month abbreviations such as Nov in “23 Nov 26” regardless of the system locale.
  parse_dates <- function(s) {
    u <- unique(s)
    iso <- vapply(u, function(x) {
      x <- trimws(x)
      if (grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}$", x))
        return(gsub("/", "-", x, fixed = TRUE))
      p <- strsplit(x, "[-/[:space:]]+")[[1]]
      if (length(p) != 3L || !grepl("^[0-9]{1,2}$", p[1]) ||
          !grepl("^([0-9]{2}|[0-9]{4})$", p[3])) return(NA_character_)
      m <- match(tolower(substr(p[2], 1, 3)), tolower(month.abb))
      yr <- as.integer(p[3]) + if (nchar(p[3]) == 2) 2000L else 0L
      sprintf("%04d-%02d-%02d", yr, m, as.integer(p[1]))
    }, character(1))
    as.Date(iso[match(s, u)], format = "%Y-%m-%d")
  }
    fail <- function(msg) stop(basename(path), "  ", msg, call. = FALSE)
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    line_no <- which(nzchar(trimws(lines)))
    lines <- lines[line_no]
    if (!length(lines)) fail("This file is empty.")
    if (any(lengths(strsplit(lines, "\t", fixed = TRUE)) != 42L))
      fail("Expected 42 tab-separated columns, with 10 fields of recording information followed by 32 channels.")
    d <- read.delim(text = lines, header = FALSE, quote = "", comment.char = "",
                    colClasses = "character", strip.white = TRUE, na.strings = c("", "NA"))
    # Column 4 gives the monitor status. Only code 1 indicates a successful read (DAMSystem3
    # manual, pp. 6–7).
    status <- d[[4]]
    status[is.na(status)] <- "(missing)"
    valid <- status=="1"
    if (anyNA(d[, 2:3]) || any(!tolower(d[[8]][valid]) %in% "ct"))
      fail("A date or time is missing, or a valid record is not in Ct activity count format.")
    if (any(!grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:00$", d[[3]])))
      fail("Use whole-minute timestamps such as 08:00:00.")
    dates <- parse_dates(d[[2]])
    if (anyNA(dates)) fail("Unrecognised date format. An example of a valid date is 23 Nov 26.")
    # Use integer minutes to avoid shifts due to local time zones or daylight saving time.
    mins <- as.numeric(dates) * 1440 + 60 * as.numeric(sub(":.*", "", d[[3]])) +
      as.numeric(sub("^[0-9]+:([0-9]+):00$", "\\1", d[[3]]))
    step <- diff(mins)
    if (any(step <= 0)) fail("Timestamps are duplicated or out of order. Check the original recording.")
    if (!length(step) || any(step != 1)) fail("This analysis needs continuous one-minute readings. Check the original recording for gaps.")
    raw <- as.matrix(d[, 11:42])
    x <- matrix(suppressWarnings(as.numeric(raw)), ncol = 32L)
    invalid_count <- !is.finite(x) | x < 0 | x != floor(x)
    bad <- which(valid & invalid_count, arr.ind = TRUE)
    if (nrow(bad)) fail(sprintf("Record %d, channel %d has a missing or invalid count. Check the original value. It will not be replaced with zero.",
                                bad[1, 1], bad[1, 2]))
    # Legacy exports retain the original counts regardless of monitor status. Leave invalid or
    # nonnumeric counts missing.
    if(any(invalid_count)) x[invalid_count] <- NA_real_
    original <- x
    if(any(!valid)) x[!valid,] <- NA_real_
    list(file = basename(path), t = mins, x = x, light = d[[10]], date = d[[2]], clock = d[[3]],
         original = original, metadata = d[,1:10,drop=FALSE],
         status = status, line = line_no, record = d[[1]])
}
ct_delete <- function(x) {
  x <- gsub("[，、;；[:space:]]+", ",", trimws(x))
  x <- gsub("[～~–—至]", "-", x)
  if (!nzchar(x)) return(integer())
  if (!grepl("^[0-9]{1,2}(-[0-9]{1,2})?(,[0-9]{1,2}(-[0-9]{1,2})?)*$", x)) return(NA_integer_)
  out <- unlist(lapply(strsplit(x, ",")[[1]], function(a) {
    b <- as.integer(strsplit(a, "-")[[1]])
    b[1L]:b[length(b)]
  }))
  if (any(!out %in% 1:32)) return(NA_integer_)
  unique(out)
}

ct_stop <- function(...) stop(...,call.=FALSE)
ct_clock <- function(s) {
  if(length(s)!=1L || !grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",s))
    ct_stop("Enter a time in 24-hour format, e.g. 08:00.")
  sum(as.numeric(strsplit(s,":")[[1]])*c(60,1))
}
ct_time <- function(m) as.POSIXct(m*60,origin="1970-01-01",tz="UTC")
ct_fmt <- function(m) format(ct_time(m),"%Y-%m-%d %H:%M",tz="UTC")
ct_issues <- function(z,rows=NULL,b=NULL) {
  do.call(rbind,lapply(z,function(d) {
    i <- which(d$status!="1")
    if(!is.null(rows)) i <- i[i %in% rows]
    if(!length(i)) return(NULL)
    codes <- c("24"="Monitor power-on reset","50"="No connection to power supply unit",
               "51"="No monitor response")
    reason <- unname(codes[d$status[i]])
    reason[is.na(reason)] <- "Unknown or missing status"
    report <- data.frame(file=d$file,line=d$line[i],record=d$record[i],time=ct_fmt(d$t[i]),
                         status=d$status[i],reason=reason)
    if(!is.null(b)) {
      origin <- d$t[rows[1]]
      start <- origin + ((d$t[i]-origin)%/%b)*b
      report$bin_start <- ct_fmt(start)
      report$bin_end <- ct_fmt(start+b)
    }
    report
  }))
}
ct_show_issues <- function(report) {
  if(is.null(report)) return(invisible(NULL))
  cat("Invalid records flagged in column 4  ",nrow(report),"    Minutes affected  ",length(unique(report$time)),".\n",sep="")
  for(i in seq_len(min(nrow(report),6))) {
    d <- report[i,]
    cat("  ",d$file,"  line ",d$line,"  ",d$time,"  status ",d$status,
        if(!is.null(d$bin_start)) paste0("  bin ",d$bin_start," to ",d$bin_end),"\n",sep="")
  }
  if(nrow(report)>6) cat("Only the first six records are shown.\n")
  if("50" %in% report$status) cat("Status 50 indicates a lost connection to the power supply interface. No valid reading is available for that minute.\n")
}
ct_quiet <- function(x) {
  which(colSums(!is.na(x))>0 & colSums(x,na.rm=TRUE)==0)
}
ct_check <- function(z) {
  if(!length(z)) ct_stop("No Monitor files were found.")
  if(any(!vapply(z,function(d) identical(d$t,z[[1]]$t),logical(1))))
    ct_stop("The groups have different start or end times. Select the same time range for all groups.")
}
ct_days <- function(z,on) {
  ct_check(z)
  t <- z[[1]]$t
  first <- which(t%%1440==ct_clock(on))[1]
  if(is.na(first) || length(t)-first+1<1440) ct_stop("There are fewer than 24 hours of data from this start time.")
  days <- (length(t)-first+1L)%/%1440L
  i <- first-1L+seq_len(1440L*days)
  # Column 10 suggests the initial number of LD days. The experimental lighting schedule takes
  # precedence.
  known <- vapply(z,function(d) {
    good <- d$status[i]=="1"
    if(!all(d$light[i][good] %in% c("0","1"))) return(NA_integer_)
    isLD <- colSums(matrix(good & d$light[i]=="1",1440L))
    observed <- colSums(matrix(good,1440L))
    if(any(isLD==observed) || any(diff(as.integer(isLD>0))>0)) return(NA_integer_)
    sum(isLD>0L)
  },integer(1))
  list(days=days,start=first,ld=if(length(unique(known))==1) known[1] else NA_integer_)
}
# Follow the LD implementation of DAMrestcalc. Start each interval at rest (R) and use trailing
# zeros only for scoring.
# Score the entire interval in one pass. Carry the state across half-hour boundaries, midnight
# and the transition from LD to DD.
ct_rest <- function(x) {
  # Score twice, treating every missing minute first as active and then as inactive. Keep a
  # recorded minute only if both scores agree.
  # These assumptions test whether adjacent inactivity lasts at least five minutes. Neither set
  # of assumed counts is exported.
  if(anyNA(x)) {
    gap <- is.na(x)
    x[gap] <- 1
    r <- ct_rest(x)
    x[gap] <- 0
    r[gap | r!=ct_rest(x)] <- NA
    return(r)
  }
  n <- nrow(x)
  act <- rbind(x,matrix(0,5,ncol(x)))
  ahead <- matrix(0,n,ncol(x))
  for(k in 0:4) ahead <- ahead + act[seq_len(n)+k,,drop=FALSE]
  rest <- matrix(FALSE,n,ncol(x))
  prev <- rep(TRUE,ncol(x))
  for(i in seq_len(n)) {
    prev <- (prev & x[i,]==0) | (!prev & ahead[i,]==0)
    rest[i,] <- prev
  }
  rest
}
ct_sum <- function(x,b) {
  stopifnot(nrow(x)%%b==0)
  matrix(colSums(matrix(x,nrow=b)),nrow=nrow(x)%/%b)
}
ct_sem <- function(x) {
  if(ncol(x)<2) return(rep(NA_real_,nrow(x)))
  sqrt(rowSums((x-rowMeans(x))^2)/((ncol(x)-1)*ncol(x)))
}
# Legacy tables report minute 1 separately and start binning at minute 2. Calculate all channels
# before applying exclusions to group means.
ct_old <- function(x,b,keep=seq_len(ncol(x))) {
  tailNA <- x
  for(j in seq_len(ncol(x))) {
    last <- max(c(0,which(is.na(x[,j]) | x[,j]!=0)))
    if(last<nrow(x)) tailNA[(last+1L):nrow(x),j] <- NA_real_
  }
  # Without an extra row at the end, export only complete bins. Use every recorded minute to
  # score sleep and identify trailing zeros.
  bins <- function(y) {
    n <- (nrow(y)-1L)%/%b
    rbind(y[1,,drop=FALSE],ct_sum(y[1L+seq_len(n*b),,drop=FALSE],b))
  }
  a <- bins(tailNA)
  s <- bins(ct_rest(x))
  used <- a[,keep,drop=FALSE]
  avg <- rowMeans(used,na.rm=TRUE)
  avg[is.nan(avg)] <- NA_real_
  list(activity=avg,sleep=rowMeans(s[,keep,drop=FALSE]),n=rowSums(!is.na(used)),
       all_activity=a,all_sleep=s)
}
ct_compute <- function(z, groups, exclude, bin_min=30, ld_days=NULL, on="08:00", off="20:00",
                       start_day=1, end_day=NULL) {
  span <- ct_days(z,on)
  if(is.null(end_day)) end_day <- span$days
  if(is.null(ld_days)) ld_days <- span$ld
  if(length(ld_days)!=1 || is.na(ld_days) || !ld_days %in% 0:span$days)
    ct_stop("Check your lighting schedule and enter the number of consecutive LD days at the start of the recording.")
  if(!start_day %in% seq_len(span$days) || !end_day %in% start_day:span$days)
    ct_stop("The selected range extends beyond the last complete day.")
  if(!bin_min %in% c(1,5,10,15,20,30,60,120)) ct_stop("Choose a bin width of 1, 5, 10, 15, 20, 30, 60 or 120 minutes.")
  if(length(groups)!=length(z) || anyNA(groups) || anyDuplicated(groups) ||
     any(!nzchar(trimws(groups))) || length(exclude)!=length(z)) ct_stop("Give each TXT file a unique group name and its own channel exclusion list.")
  light <- (ct_clock(off)-ct_clock(on))%%1440L
  if(ld_days>0 && !light) ct_stop("Lights-on and lights-off times must differ.")
  days <- start_day:end_day
  tags <- ifelse(days<=ld_days,paste0("LD ",days),paste0("DD ",days-ld_days))
  rows <- span$start-1L+(start_day-1L)*1440L+seq_len(length(days)*1440L)
  tm <- z[[1]]$t[rows]
  stamp <- tm[seq.int(1,length(tm),bin_min)]
  m <- stamp-tm[1]
  issues <- ct_issues(z,rows,bin_min)
  extra <- max(rows)+1L
  has_extra <- extra<=length(z[[1]]$t)
  r <- if(has_extra) c(rows,extra) else rows
  idx <- r[seq.int(1L,length(r),bin_min)]
  date <- data.frame(date=z[[1]]$date[idx],time=z[[1]]$clock[idx])
  old <- list(activity=date,sleep=date,n=date)
  detail <- vector("list",length(z))
  legacy_issues <- ct_issues(z,r)
  legacy_note <- "Separate files with original first row and shifted bins."
  if(!is.null(legacy_issues)) {
    pos <- match(legacy_issues$time,ct_fmt(z[[1]]$t[r]))
    row_id <- 1L+ceiling((pos-1L)/bin_min)
    legacy_issues$legacy_row <- ifelse(row_id<=length(idx),row_id,NA_integer_)
    legacy_issues$legacy_time <- ct_fmt(z[[1]]$t[idx])[row_id]
    legacy_note <- "Raw counts retained regardless of status. See Legacy/Legacy_status.csv."
  }
  if(!has_extra && bin_min>1L) legacy_note <- paste(legacy_note,"No extra end row. Incomplete last bin omitted.")
  info <- data.frame(group=groups,file=vapply(z,function(a) a$file,character(1)),
                     n=integer(length(groups)),excluded=exclude,kept="",zero_channels="",
                     stringsAsFactors=FALSE,row.names=NULL)
  dat <- vector("list",length(z))
  for(j in seq_along(z)) {
    drop <- if(exclude[j]=="0") integer() else ct_delete(exclude[j])
    keep <- setdiff(1:32,drop)
    if(anyNA(drop) || !length(keep)) ct_stop(groups[j]," has an invalid list of channels to exclude.")
    x <- z[[j]]$x[rows,keep,drop=FALSE]
    info$n[j] <- length(keep)
    info$kept[j] <- paste(keep,collapse=",")
    info$zero_channels[j] <- paste(keep[ct_quiet(x)],collapse=",")
    if(nzchar(info$zero_channels[j])) warning(sprintf("%s — Check channels %s. All valid readings were zero.",groups[j],info$zero_channels[j]))
    a <- ct_sum(x,bin_min)
    s <- ct_sum(ct_rest(x),bin_min)
    if(!any(complete.cases(a)) || !any(complete.cases(s)))
      ct_stop(z[[j]]$file," has too few complete bins in the selected period. Check the recording or select different days.")
    dat[[j]] <- data.frame(group=groups[j],n=length(keep),hour=(m+bin_min/2)/60,
                           activity=rowMeans(a),activity_sem=ct_sem(a),
                           sleep=rowMeans(s),sleep_sem=ct_sem(s))
    one <- ct_old(z[[j]]$original[r,,drop=FALSE],bin_min,keep)
    for(nm in names(old)) old[[nm]][[j+2L]] <- one[[nm]]
    meta <- z[[j]]$metadata[idx,,drop=FALSE]
    detail[[j]] <- list(Active=cbind(meta,one$all_activity),sleep=cbind(meta,one$all_sleep))
  }
  for(nm in names(old)) names(old[[nm]])[seq_along(groups)+2L] <- groups
  # Each row of the wide table represents one bin. Preserve the monitor’s clock times without
  # converting time zones.
  wide <- function(name) {
    d <- data.frame(start=ct_time(stamp))
    for(j in seq_along(dat)) d[[j+1]] <- dat[[j]][[name]]
    for(j in seq_along(dat)) d[[length(dat)+j+1]] <- dat[[j]][[paste0(name,"_sem")]]
    names(d) <- c("Start",groups,paste0(groups," SEM"))
    if(anyDuplicated(c(names(d),"Day","Phase","End"))) ct_stop("Group names must be unique and must not match column headings.")
    d$Day <- tags[m%/%1440L+1L]
    d$Phase <- ifelse(days[m%/%1440L+1L]>ld_days,"DD",
                      ifelse(m%%1440>=light,"D",ifelse(m%%1440+bin_min<=light,"L","L/D")))
    d$End <- ct_time(stamp+bin_min)
    d
  }
  settings <- data.frame(Item=c("Start","End (exclusive)","Day range","LD days in full file",
                 "Reference onset","Lights off (LD)","Bin (min)","Sleep rule","Group statistics","Time convention",
                 "Legacy CSV"),
             Value=c(ct_fmt(tm[1]),ct_fmt(tail(tm,1)+1),paste(start_day,end_day,sep=" - "),ld_days,
                     on,off,bin_min,"DAMrestcalc, 5 min. Rest at start, zero lookahead at end.",
                     "Across channels, mean and SEM. Zeros retained. No averaging across days.",
                     "Start inclusive, end exclusive. Each point plotted at bin midpoint.",
                     legacy_note))
  if(!is.null(issues)) settings <- rbind(settings,
    data.frame(Item="Invalid monitor status",Value="Blank incomplete bins per group. No interpolation or zero filling."),
    data.frame(Item="Sleep near missing data",Value="Blank if any selected channel has an uncertain sleep minute."))
  fit <- list(data=do.call(rbind,dat),activity=wide("activity"),sleep=wide("sleep"),info=info,
       b=bin_min,tags=tags,light=light/60,ld=sum(days<=ld_days),old=old,settings=settings)
  if(!is.null(issues)) fit$issues <- issues
  fit$legacy_detail <- detail
  fit$legacy_issues <- legacy_issues
  fit$legacy_short <- !has_extra && bin_min>1L
  fit
}


# See Fig. 3 in Revel et al. (2025), doi:10.1098/rsos.250764, and ggetho::stat_ld_annotations.
# DD is constant darkness. The shading repeats the previous LD schedule every 24 h for reference
# only and does not affect estimates of circadian time (CT), sleep or period.
# Set the two background colours here, in the order of projected day and projected night.
ct_dd_background <- c("#F2F2F2","#D7D7D7")
ct_dd_strip <- c("#A9A9A9","#222222")
ct_has_dd <- function(fit) {
  fit$ld<length(fit$tags) && isTRUE(fit$light>0 && fit$light<24)
}
ct_dd_intervals <- function(fit) {
  if(!ct_has_dd(fit)) return(NULL)
  dawn <- (fit$ld + seq_len(length(fit$tags)-fit$ld)-1L)*24
  dusk <- dawn+fit$light
  data.frame(x=c(dawn,dusk),xend=c(dusk,dawn+24),part=rep(1:2,each=length(dawn)))
}

# New plots and redraws share these layout settings. Changing the layout leaves the values and
# timestamps intact.
curve_default <- function(ct=FALSE,big=FALSE){
  sizes <- if(big) c(12,12,14,11.5,12) else
    if(ct)c(9.3,9.3,11,10,10) else c(8,8,9.25,8.3,10)
  list(x_pt=sizes[1],y_pt=sizes[2],title_pt=sizes[3],legend_pt=sizes[4],
       day_pt=sizes[5],line_pct=if(big)125 else 100,band_pct=100,background=1L)
}
curve_number <- function(ask,config,key,label,default,lo,hi,whole=FALSE){
  repeat {
    v <- if(is.null(config))ask(label,as.character(default)) else
         if(is.null(config[[key]]))default else config[[key]]
    v <- suppressWarnings(as.numeric(v))
    if(length(v)==1L && is.finite(v) && v>=lo && v<=hi && (!whole || v==floor(v)))
      return(if(whole)as.integer(v) else v)
    msg <- sprintf("%1$s — Enter %4$s between %2$g and %3$g.",label,lo,hi,if(whole)"an integer" else "a number")
    if(!is.null(config))stop(msg,call.=FALSE)
    cat(msg,"\n")
  }
}
curve_options <- function(ask,config=NULL,ct=FALSE,dd=FALSE,replot=FALSE){
  getnum <- function(...)curve_number(ask,config,...)
  layout <- getnum("layout","Output   1  Combined figure    2  Separate figures    3  Both",1,1,3,TRUE)
  preset <- getnum("preset","Style   1  Standard    2  Large    3  Custom fonts, line widths and SEM shading",1,1,3,TRUE)
  look <- curve_default(ct,preset==2L)
  adjust <- function(k,label,lo=6,hi=20){
    if(preset==3L || !is.null(config[[k]]))look[[k]] <<- getnum(k,label,look[[k]],lo,hi)
  }
  adjust("x_pt","X-axis tick labels (6–20 pt)")
  adjust("y_pt","Y-axis tick labels (6–20 pt)")
  adjust("title_pt","Axis titles and units (6–20 pt)")
  adjust("legend_pt","Group names and sample sizes (6–20 pt)")
  if(ct)adjust("day_pt","LD/DD day labels above the plot (6–20 pt)")
  adjust("line_pct","Line width (50–250%, default 100)",50,250)
  adjust("band_pct","SEM shading (0–300%, 0 to hide, default 100)",0,300)
  if(replot){
    label <- paste0("Background   1  All styles    2  Pale yellow and grey    3  Black and white bar",if(dd)"  4  DD shading    5  Grey and black DD bar" else "")
    look$background <- getnum("background",label,1,1,if(dd)5 else 3,TRUE)
  }
  list(layout=layout,look=look)
}
curve_folder <- function(file,prefix){
  root <- file.path(dirname(file),paste0(prefix,"_replot_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  for(i in 0:999){
    dest <- if(i==0)root else paste0(root,"_",i)
    if(dir.create(dest,showWarnings=FALSE))return(dest)
    if(!file.exists(dest))break
  }
  stop("Could not create a subfolder in the results folder. Check your write permissions.",call.=FALSE)
}
curve_done <- function(dest){
  cat("\nPlots redrawn. The original figures and tables are unchanged.\nNew results folder  ",dest,"\n",sep="")
  if(.Platform$OS.type=="windows" && interactive())try(shell.exec(normalizePath(dest)),silent=TRUE)
}

ct_dimensions <- function(fit,single,look){
  n <- nrow(fit$info)
  w <- max(9,min(19,1.05*length(fit$tags)+1))
  font <- max(1,look$x_pt/9.3,look$y_pt/9.3,look$title_pt/11,look$day_pt/10,look$legend_pt/10)
  w <- w*(1+.38*(font-1))
  nch <- max(nchar(fit$info$group,type="width"))+10
  cols <- max(1L,min(5L,floor(65*w/(nch*.56*look$legend_pt+34))))
  rows <- ceiling(n/cols)
  h <- (if(single)4.35 else 7.5)*(1+.40*(font-1))+.23*(rows-1)*max(1,look$legend_pt/10)
  list(w=w,h=h,rows=rows)
}

continuous_plot <- function(fit, style=c("reference","paper","DD","DD_bar"), colours=NULL,
                            panel_type=c("combined","activity","sleep"),look=curve_default(TRUE)) {
  panel_type <- match.arg(panel_type)
  single <- panel_type!="combined"
  dims <- ct_dimensions(fit,single,look)
  style <- match.arg(style)
  nd <- length(fit$tags)
  end <- nd*24
  n <- length(fit$info$group)
  if(is.null(colours)) colours <- if(n<=length(ct_colours)) ct_colours[1:n] else grDevices::hcl.colors(n,"Dark 3")
  if(length(colours)<n) ct_stop("Specify one colour per group.")
  pal <- setNames(colours[1:n],fit$info$group)
  labels <- sprintf("%s  (n = %d)",fit$info$group,fit$info$n)
  light <- data.frame(x=(seq_len(fit$ld)-1)*24)
  light$xend <- light$x+fit$light
  projected <- style %in% c("DD","DD_bar") && ct_has_dd(fit)
  strip <- style %in% c("paper","DD_bar")
  if(projected) {
    intervals <- ct_dd_intervals(fit)
    dd_keys <- tail(make.unique(c(names(pal),"..DD_day","..DD_night")),2)
    intervals$key <- dd_keys[intervals$part]
    dd_pal <- setNames(if(strip) ct_dd_strip else ct_dd_background,dd_keys)
  }
  days <- seq(12,end,24)
  step <- max(1L,ceiling(nd/16),ceiling(nd*max(look$day_pt,look$x_pt)*3.7/(dims$w*62)))
  centers <- seq(1,nd,step)
  d <- fit$data
  d$group <- factor(d$group,levels=names(pal))
  # Both panels share the time axis and the colour assigned to each group.
  draw <- function(name,top) {
    a <- d
    a$value <- a[[name]]
    se <- a[[paste0(name,"_sem")]]
    a$lo <- a$value-se
    a$hi <- a$value+se
    # Draw the full mean ± SEM band, even at the extremes. Omit the band for a group with only
    # one fly.
    ybreak <- if(top) pretty(c(0,max(1,a$value,a$hi,na.rm=TRUE)),n=5) else
      seq(0,fit$b,length.out=if(fit$b%%6==0) 7 else 6)
    # Keep light bars and day labels out of the y-axis calculation. End the axis at the highest
    # tick.
    peak <- max(0,a$value,a$hi,na.rm=TRUE)
    if(peak>max(ybreak)+1e-7) ybreak <- pretty(c(0,peak),n=5)
    has_cap <- "cap" %in% names(formals(ggplot2::guide_axis))
    axis_guide <- if(has_cap)ggplot2::guide_axis(cap="upper") else "axis"
    ymax <- max(ybreak,a$hi,na.rm=TRUE)
    if(ymax<=0) ymax <- 1
    ymax <- ymax*1.04
    ylab <- if(top) sprintf("Activity (counts / %d min)",fit$b) else sprintf("Sleep time (min / %d min)",fit$b)
    # Split the line and the SEM band at each gap so neither spans an interval with missing data.
    a$trace <- if(anyNA(a$value)) interaction(a$group,cumsum(is.na(a$value)),drop=TRUE) else a$group
    p <- ggplot2::ggplot(a[is.finite(a$value),],ggplot2::aes(x=hour,y=value,colour=group,group=trace))
    if(!strip) {
      p <- p+ggplot2::annotate("rect",xmin=0,xmax=end,ymin=-Inf,ymax=Inf,fill="#ECEDEF")+
        ggplot2::geom_rect(data=light,ggplot2::aes(xmin=x,xmax=xend),ymin=-Inf,ymax=Inf,
                  fill="#FFF9E3",inherit.aes=FALSE)
    }
    if(projected && !strip) p <- p +
      ggplot2::geom_rect(data=intervals,ggplot2::aes(xmin=x,xmax=xend,fill=key),
        ymin=-Inf,ymax=Inf,colour=NA,inherit.aes=FALSE)
    if(nd>1) p <- p + ggplot2::geom_vline(xintercept=seq(24,end-24,by=24),
                                 colour="#B9BEC2",linetype="dotted",linewidth=.32)
    if(fit$ld>0 && fit$ld<nd) p <- p +
      ggplot2::geom_vline(xintercept=fit$ld*24,colour="#444B51",linewidth=.42)
    if(strip) {
      p <- p+ggplot2::annotate("rect",xmin=0,xmax=end,ymin=ymax,ymax=ymax*1.048,fill="#222222")+
        ggplot2::geom_rect(data=light,ggplot2::aes(xmin=x,xmax=xend),ymin=ymax,ymax=ymax*1.048,fill="white",
                  colour="#222222",linewidth=.25,inherit.aes=FALSE)
    }
    if(projected && strip) p <- p +
      ggplot2::geom_rect(data=intervals,ggplot2::aes(xmin=x,xmax=xend,fill=key),
        ymin=ymax,ymax=ymax*1.048,colour="#222222",linewidth=.25,inherit.aes=FALSE)
    if(projected) {
      p <- p + ggplot2::scale_fill_manual(values=c(pal,dd_pal),guide="none")
    } else p <- p+ggplot2::scale_fill_manual(values=pal,guide="none")
    if(any(is.finite(se))) p <- p +
      ggplot2::geom_ribbon(data=a[is.finite(se),],ggplot2::aes(ymin=lo,ymax=hi,fill=group),
                  colour=NA,alpha=.15*look$band_pct/100,show.legend=FALSE)
    p <- p + ggplot2::geom_line(linewidth=.47*look$line_pct/100,lineend="round",linejoin="round")+
      ggplot2::scale_colour_manual(values=pal,labels=labels,breaks=names(pal),name=NULL)+
      ggplot2::guides(colour=ggplot2::guide_legend(order=1,nrow=dims$rows,byrow=TRUE,override.aes=list(linewidth=.92)))+
      ggplot2::scale_x_continuous(limits=c(0,end),expand=c(0,0),breaks=seq(0,end,24*step),
          sec.axis=if(top || single) ggplot2::dup_axis(breaks=days[centers],labels=fit$tags[centers],name=NULL) else ggplot2::waiver())+
      ggplot2::scale_y_continuous(breaks=ybreak,expand=c(0,0),guide=axis_guide)+
      ggplot2::coord_cartesian(ylim=c(min(0,a$lo,na.rm=TRUE),ymax*if(strip) 1.05 else 1),expand=FALSE)+
      ggplot2::labs(x="Time (h)",y=ylab)+
      ggplot2::theme_classic(base_size=11,base_family="sans")+
      ggplot2::theme(plot.tag=ggplot2::element_blank(),
            plot.margin=ggplot2::margin(7,13,7,8),axis.line=ggplot2::element_line(linewidth=.38,colour="#17191C"),
            axis.line.x.top=ggplot2::element_blank(),axis.ticks.x.top=ggplot2::element_blank(),
            axis.ticks=ggplot2::element_line(linewidth=.32),axis.ticks.length=grid::unit(3,"pt"),
            axis.text=ggplot2::element_text(size=9.3,colour="#191B1F"),
            axis.text.x=ggplot2::element_text(size=look$x_pt),
            axis.text.y=ggplot2::element_text(size=look$y_pt),
            axis.text.x.top=ggplot2::element_text(size=look$day_pt,face="bold",margin=ggplot2::margin(b=5)),
            axis.title.y=ggplot2::element_text(size=look$title_pt,margin=ggplot2::margin(r=9)),
            axis.title.x=ggplot2::element_text(size=look$title_pt,margin=ggplot2::margin(t=5)),
            legend.text=ggplot2::element_text(size=look$legend_pt),legend.key.width=grid::unit(24,"pt"),
            legend.spacing.x=grid::unit(12,"pt"),legend.margin=ggplot2::margin(0,0,1,0),
            legend.position="bottom",plot.background=ggplot2::element_rect(fill="white",colour=NA))
    if(projected) p <- p+ggplot2::theme(
      legend.box=if(nd>=12 && n<=4 && max(nchar(labels))<=20) "horizontal" else "vertical",
      legend.title=ggplot2::element_text(size=9.5,face="bold"),
      legend.text=ggplot2::element_text(size=look$legend_pt*.95),
      legend.key.height=grid::unit(9,"pt"),legend.key.width=grid::unit(19,"pt"),
      legend.spacing.y=grid::unit(4,"pt"),legend.spacing.x=grid::unit(17,"pt"))
    if(!has_cap)p <- p+ggplot2::theme(axis.line.y=ggplot2::element_blank())+
      ggplot2::annotate("segment",x=0,xend=0,y=min(0,a$lo,na.rm=TRUE),
                        yend=max(ybreak),linewidth=.38,colour="#17191C")
    if(top && !single) p <- p+ggplot2::theme(legend.position="none")
    p
  }
  if(single)return(draw(panel_type,panel_type=="activity"))
  patchwork::wrap_plots(draw("activity",TRUE),draw("sleep",FALSE),ncol=1,heights=c(1,1))
}

ct_figures <- function(fit,out,preview=interactive(),colours=NULL,layout=1L,look=curve_default(TRUE)) {
  if (length(layout)!=1L || !layout %in% 1:3) stop("Choose 1, 2 or 3 for the output format.", call.=FALSE)
  types <- c(if(layout!=2L)"combined", if(layout!=1L)c("activity","sleep"))
  styles <- c("paper","reference",if(ct_has_dd(fit)) c("DD_bar","DD"))
  if(look$background!=1L){
    choice <- c("all","reference","paper","DD","DD_bar")[look$background]
    if(!choice %in% styles)ct_stop("This DD background is unavailable for the selected period.")
    styles <- choice
  }
  for(v in styles)for(type in types) {
    fig <- continuous_plot(fit,v,colours,type,look)
    dims <- ct_dimensions(fit,type!="combined",look)
    w <- dims$w
    h <- dims$h
    file <- file.path(out,paste0("Continuous_",v,if(type=="combined")"" else paste0("_",type)))
    ggplot2::ggsave(paste0(file,".png"),fig,width=w,height=h,units="in",dpi=400,bg="white")
    ggplot2::ggsave(paste0(file,".pdf"),fig,width=w,height=h,units="in",
                    device=if(capabilities("cairo")) grDevices::cairo_pdf else "pdf",bg="white")
    if(preview && v==tail(styles,1L))tryCatch(print(fig),error=function(e) message("Open the saved PNG to view the full figure."))
  }
  invisible(fig)
}

# Prefer the light-background figure saved in this run. If only separate plots are available,
# stack activity above sleep.
ct_previews <- function(wb,fit,out,layout=NULL,look=curve_default(TRUE)) {
  styles <- c(if(any(startsWith(fit$tags,"DD ")))"DD","reference","DD_bar","paper")
  stems <- file.path(out,paste0("Continuous_",styles))
  pick <- function(suffix) {
    candidates <- paste0(stems,suffix,".png")
    ok <- file.exists(candidates) & !dir.exists(candidates) & file.access(candidates,4)==0 &
          file.size(candidates)>0
    candidates[which(ok)[1L]]
  }
  both <- pick("")
  split <- isTRUE(layout==2L) || is.na(both)
  images <- if(split)c(pick("_activity"),pick("_sleep")) else both
  dims <- ct_dimensions(fit,split,look)
  height <- 12.5*dims$h/dims$w
  # Excel rows are 15 pt high by default. Leave two rows between the plots.
  step <- ceiling(height*72/15)+2L
  if(split)openxlsx::setRowHeights(wb,1,rows=seq.int(4L,3L+step),heights=15)
  for(i in seq_along(images)){
    row <- 4L+(i-1L)*step
    ok <- FALSE
    if(!is.na(images[i])) {
      ok <- tryCatch({
        openxlsx::insertImage(wb,1,normalizePath(images[i],winslash="/",mustWork=TRUE),
                              startRow=row,startCol=2,width=12.5,height=height)
        TRUE
      },error=function(err){message(conditionMessage(err)); FALSE})
    }
    if(!ok){
      label <- if(split)c("Activity","Sleep")[i] else "Combined"
      msg <- paste0(label," preview unavailable. See the activity and sleep worksheets for the values.")
      message(msg)
      openxlsx::writeData(wb,1,msg,startRow=row,startCol=2)
    }
  }
  invisible(NULL)
}

ct_excel <- function(fit,out,layout=NULL,dest=file.path(out,"Continuous.xlsx"),look=curve_default(TRUE)) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb,"连续曲线",gridLines=FALSE)
  openxlsx::writeData(wb,1,"Continuous activity and sleep",startRow=1,startCol=2)
  openxlsx::writeData(wb,1,paste0("Mean ± SEM   |   ",fit$b," min   |   ",
      fit$settings$Value[1],"  to  ",fit$settings$Value[2]),startRow=2,startCol=2)
  ct_previews(wb,fit,out,layout,look)
  header <- openxlsx::createStyle(fontColour="#FFFFFF",fgFill="#194863",textDecoration="bold",halign="center")
  time_style <- openxlsx::createStyle(numFmt="yyyy-mm-dd hh:mm")
  value_style <- openxlsx::createStyle(numFmt="0.000")
  tabs <- list("活动"=fit$activity,"睡眠"=fit$sleep,"通道"=fit$info,"参数"=fit$settings)
  if(!is.null(fit$issues)) {
    tabs[["记录状态"]] <- fit$issues
    openxlsx::writeData(wb,1,"图中断线与表中空白表示缺测或无法判定，请查看“记录状态”。",startRow=3,startCol=2)
  }
  for(i in seq_along(tabs)) {
    sheet <- names(tabs)[i]
    tab <- tabs[[i]]
    openxlsx::addWorksheet(wb,sheet,gridLines=FALSE)
    openxlsx::writeData(wb,sheet,tab,headerStyle=header,withFilter=i<=2)
    openxlsx::freezePane(wb,sheet,firstRow=TRUE,firstCol=i<=2)
    openxlsx::setColWidths(wb,sheet,cols=seq_len(ncol(tab)),widths="auto")
    if(sheet=="记录状态") openxlsx::setColWidths(wb,sheet,cols=1:8,widths=c(23,11,13,23,12,44,23,23))
    if(sheet=="参数") openxlsx::setColWidths(wb,sheet,cols=1:2,widths=c(32,86))
    if(sheet=="通道") openxlsx::setColWidths(wb,sheet,cols=5,widths=92)
    if(i<=2) {
      rows <- 1+seq_len(nrow(tab))
      openxlsx::setColWidths(wb,sheet,cols=c(1,ncol(tab)),widths=22)
      openxlsx::addStyle(wb,sheet,time_style,rows=rows,cols=c(1,ncol(tab)),gridExpand=TRUE)
      openxlsx::addStyle(wb,sheet,value_style,rows=rows,cols=2:(ncol(tab)-3),gridExpand=TRUE)
      if(!is.null(fit$issues)) {
        missing_style <- openxlsx::createStyle(fgFill="#FCE7D0")
        for(j in seq_len(nrow(fit$info))) {
          ix <- rows[is.na(tab[[j+1L]])]
          if(length(ix)) openxlsx::addStyle(wb,sheet,missing_style,rows=ix,
              cols=c(j+1L,j+1L+nrow(fit$info)),gridExpand=TRUE,stack=TRUE)
        }
      }
    }
  }
  openxlsx::saveWorkbook(wb,dest,overwrite=FALSE)
}
# Use the same CSV reader and validation checks for redrawing figures and rebuilding the
# workbook.
ct_read_saved <- function(path) {
  out <- dirname(normalizePath(path,winslash="/",mustWork=TRUE))
  csv_path <- function(key)file.path(out,paste0("Continuous_",key,".csv"))
  read_tab <- function(key) {
    f <- csv_path(key)
    if(!file.exists(f))ct_stop("Keep the activity, sleep, info and settings CSV files from the same run together to redraw plots or rebuild Excel. Missing file ",basename(f),".")
    z <- utils::read.csv(f,check.names=FALSE,colClasses="character",na.strings=character(),
                         fileEncoding="UTF-8-BOM",comment.char="",fill=FALSE)
    if(!nrow(z) || anyDuplicated(names(z)))ct_stop(basename(f)," is empty or has duplicate column headings.")
    z
  }
  info <- read_tab("info")
  settings <- read_tab("settings")
  if(!all(c("group","file","n","kept") %in% names(info)) ||
     !all(c("Item","Value") %in% names(settings)) || anyDuplicated(info$group))
    ct_stop("Unexpected channel or settings table format. Use the original CSV files from the same continuous analysis.")
  info$n <- suppressWarnings(as.integer(info$n))
  b <- as.numeric(settings$Value[settings$Item=="Bin (min)"])
  if(!all(info$n %in% 1:32) || length(b)!=1L || !b %in% c(1,5,10,15,20,30,60,120))
    ct_stop("Invalid channel count or bin width. Check the original results.")
  expected <- c("Start",info$group,paste0(info$group," SEM"),"Day","Phase","End")
  read_curve <- function(key) {
    z <- read_tab(key)
    if(!identical(names(z),expected))ct_stop(basename(csv_path(key))," has different group names or a different group order from the channel table.")
    for(k in c("Start","End")){
      z[[k]] <- as.POSIXct(z[[k]],format="%Y-%m-%d %H:%M",tz="UTC")
      if(anyNA(z[[k]]))ct_stop("Unrecognised date format. Use the original CSV files exported by the script.")
    }
    for(j in seq.int(2L,ncol(z)-3L)){
      x <- z[[j]]
      x[x %in% c("NA","NaN")] <- ""
      y <- suppressWarnings(as.numeric(x))
      if(any(!is.finite(y) & nzchar(x)))ct_stop("Invalid number in ",basename(csv_path(key))," — column ",names(z)[j],".")
      z[[j]] <- y
    }
    z
  }
  a <- read_curve("activity")
  s <- read_curve("sleep")
  idx <- c("Start","End","Day","Phase")
  tags <- unique(a$Day)
  if(!identical(a[idx],s[idx]) || any(diff(as.numeric(a$Start))!=60*b) ||
     any(as.numeric(a$End)-as.numeric(a$Start)!=60*b) || nrow(a)*b!=length(tags)*1440 ||
     !identical(settings$Value[1:2],format(c(a$Start[1],tail(a$End,1)),"%Y-%m-%d %H:%M",tz="UTC")))
    ct_stop("The activity, sleep and settings tables cover different time ranges. Check that the CSV files are from the same run.")
  fit <- list(activity=a,sleep=s,info=info,settings=settings,b=b,tags=tags)
  if(file.exists(csv_path("status"))){
    fit$issues <- read_tab("status")
    if("line" %in% names(fit$issues))fit$issues$line <- as.integer(fit$issues$line)
  } else if("Invalid monitor status" %in% settings$Item){
    message("The previous run flagged invalid readings, but Continuous_status.csv is missing. Missing values will stay blank.")
  }
  fit
}
# Rebuild the plot from group means, SEMs and clock times. Retain the original day numbers and
# the half-bin offset.
ct_restore_plot <- function(fit){
  a <- fit$activity
  s <- fit$sleep
  b <- fit$b
  tags <- fit$tags
  settings <- fit$settings
  setting <- function(k){
    v <- settings$Value[settings$Item==k]
    if(length(v)!=1L || !nzchar(v))ct_stop("Missing or duplicate setting in Continuous_settings.csv — ",k,".")
    v
  }
  on <- ct_clock(setting("Reference onset"))
  off <- ct_clock(setting("Lights off (LD)"))
  light <- (off-on)%%1440
  if(ct_clock(format(a$Start[1],"%H:%M",tz="UTC"))!=on)
    ct_stop("The curve starts at a different time from the reference lights-on time. Check the exported settings.")
  whole_ld <- suppressWarnings(as.numeric(setting("LD days in full file")))
  dr <- suppressWarnings(as.numeric(strsplit(setting("Day range"),"-",fixed=TRUE)[[1]]))
  if(!is.finite(whole_ld) || whole_ld<0 || whole_ld!=floor(whole_ld) ||
     length(dr)!=2 || any(!is.finite(dr)) || any(dr<1 | dr!=floor(dr)) || diff(dr)+1!=length(tags))
    ct_stop("Check the day range and number of LD days in Continuous_settings.csv.")
  days <- dr[1]+seq_along(tags)-1
  expected <- ifelse(days<=whole_ld,paste0("LD ",days),paste0("DD ",days-whole_ld))
  if(!identical(tags,expected) || !identical(a$Day,rep(tags,each=1440/b)))
    ct_stop("The LD/DD dates do not match the settings. Use files from the same run.")
  fit$ld <- sum(days<=whole_ld)
  fit$light <- light/60
  mins <- (seq_len(nrow(a))-1L)*b
  local_min <- mins%%1440
  phase <- ifelse(mins>=1440*fit$ld,"DD",
                  ifelse(local_min>=light,"D",ifelse(local_min+b<=light,"L","L/D")))
  if(!identical(a$Phase,phase))ct_stop("The light and dark phases do not match the settings. Check that the files are from the same run.")
  ng <- nrow(fit$info)
  fit$data <- do.call(rbind,lapply(seq_len(ng),function(j){
    n <- fit$info$n[j]
    g <- fit$info$group[j]
    keep <- suppressWarnings(as.integer(strsplit(fit$info$kept[j],",",fixed=TRUE)[[1]]))
    if(!nzchar(g) || length(keep)!=n || anyDuplicated(keep) || any(!keep %in% 1:32))
      ct_stop("The channel list does not match the sample size. Check Continuous_info.csv.")
    d <- data.frame(group=g,n=n,hour=(mins+b/2)/60,activity=a[[1+j]],activity_sem=a[[1+ng+j]],
                    sleep=s[[1+j]],sleep_sem=s[[1+ng+j]],stringsAsFactors=FALSE)
    if(any(d$activity<0 | d$sleep<0 | d$sleep>b+1e-7 | d$sleep_sem<0 | d$activity_sem<0,na.rm=TRUE))
      ct_stop(g," has values outside the expected range. Check the activity and sleep tables.")
    for(k in c("activity","sleep")){
      se <- d[[paste0(k,"_sem")]]
      if(any(is.na(se)!=(is.na(d[[k]]) | n==1L)))ct_stop(g," has inconsistent missing values for group means and SEMs.")
    }
    d
  }))
  fit
}
ct_saved <- function(path,ask,config=NULL){
  act <- curve_number(ask,config,"action","Saved results   1  Redraw plots    2  Redraw and save a new Excel file with plots    3  Rebuild Excel only",1,1,3,TRUE)
  ct_packages(act!=1L)
  if(act==3L)return(invisible(ct_repair_excel(path)))
  fit <- ct_restore_plot(ct_read_saved(path))
  cat("\nRedrawing continuous profiles using the saved group means, sample sizes and SEMs.\n",
      fit$tags[1]," to ",tail(fit$tags,1),", with ",fit$b," min per point.\n",sep="")
  print(fit$info[c("group","n")],row.names=FALSE)
  if(anyNA(fit$data$activity)||anyNA(fit$data$sleep))cat("Gaps in the curves indicate missing data.\n")
  opt <- curve_options(ask,config,ct=TRUE,dd=ct_has_dd(fit),replot=TRUE)
  out <- curve_folder(normalizePath(path,winslash="/",mustWork=TRUE),"Continuous")
  ct_figures(fit,out,preview=interactive() && is.null(config),layout=opt$layout,look=opt$look)
  if(act==2L)ct_excel(fit,out,layout=opt$layout,look=opt$look)
  curve_done(out)
  invisible(list(folder=out,fit=fit))
}


ct_repair_excel <- function(path) {
  out <- dirname(normalizePath(path,winslash="/",mustWork=TRUE))
  fit <- ct_read_saved(path)
  dest <- file.path(out,"Continuous.xlsx")
  i <- 0L
  while(file.exists(dest)){
    i <- i+1L
    dest <- file.path(out,paste0("Continuous_recovered_",i,".xlsx"))
  }
  ct_excel(fit,out,dest=dest)
  cat("\nRebuilt the Excel workbook from the saved CSV files without recalculating the results.\n",dest,"\n",sep="")
  if(.Platform$OS.type=="windows" && interactive())try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(dest)
}

ct_legacy <- function(fit,out) {
  sub <- file.path(out,"Legacy")
  if(!dir.create(sub)) ct_stop("Could not create the Legacy folder.")
  save_old <- function(d,name) write.table(d,file.path(sub,name),sep=",",na="",
                  quote=FALSE,col.names=FALSE,row.names=FALSE,fileEncoding="UTF-8")
  save_old(fit$old$activity,"AverageActive.csv")
  save_old(fit$old$sleep,"AverageSleep.csv")
  save_old(fit$old$n,"Activity_n.csv")
  rate <- fit$old$n
  for(j in seq_len(nrow(fit$info))) {
    rate[[j+2L]] <- rate[[j+2L]] / fit$info$n[j]
    stem <- tools::file_path_sans_ext(fit$info$file[j])
    for(k in c("Active","sleep"))
      save_old(fit$legacy_detail[[j]][[k]],paste0(k,stem,".csv"))
  }
  save_old(rate,"surviverate.csv")
  if(!is.null(fit$legacy_issues)) {
    write.csv(fit$legacy_issues,file.path(sub,"Legacy_status.csv"),row.names=FALSE,
              na="",fileEncoding="UTF-8")
    cat("Legacy retains the original counts for rows with an invalid status. A zero in these rows does not confirm inactivity. See Legacy_status.csv.\n")
  }
  if(isTRUE(fit$legacy_short)) cat("No extra row at the end of the recording. Legacy includes only the first minute and complete bins.\n")
  note <- c("Legacy  |  旧版对照表", "",
    "AverageSleep.csv 为平均睡眠分钟数，AverageActive.csv 为平均活动计数。",
    "两张表及 Activity_n.csv 和 surviverate.csv 均无表头。前两列为日期、时间。",
    sprintf("第 %d 列   %s   %s   n = %d   保留通道 %s",seq_len(nrow(fit$info))+2L,
            fit$info$group,fit$info$file,fit$info$n,fit$info$kept),"",
    sprintf("第一行仅为起始的 1 分钟。之后每行合计 %d 分钟，时间标记为窗口内最后一分钟。",fit$b),
    if(fit$b!=30) "原 act2sleep 固定为 30 分钟。这里沿用旧版分箱起点，宽度按本次选择。",
    if(isTRUE(fit$legacy_short)) "原文件无额外末行，最后不完整的一段没有输出。",
    "ActiveMonitor 和 sleepMonitor 明细保留全部 32 通道，前 10 列是对应行的记录信息。组均值只用所选通道。",
    "actSum 将各通道末尾的连续零设为空值，含空值的活动窗口不计该通道。睡眠使用未做该处理的原计数。",
    "Legacy 以所选时段为独立记录。若要复现整段旧表的前几天，请先选与旧表相同的全程，再截取输出行。",
    "先截短 TXT 会改变末尾零值的处理，也可能改变连续 5 分钟静止的判定。",
    "Activity_n 是当行有效活动通道数。surviverate 为该数除以保留通道数，不能据此确认死亡。",
    if(!is.null(fit$legacy_issues)) c("异常状态行沿用 TXT 中可读的原计数。Legacy_status.csv 列出所在的旧表行号与时间。",
    "状态异常时的零不能证实静止或睡眠，邻近的睡眠判定也可能受影响。"),
    "主图与 Continuous 表仍按时间段起点分箱，对缺测及无法判定的结果留空。请分开使用。")
  writeLines(enc2utf8(note),file.path(sub,"Legacy_readme.txt"),useBytes=TRUE)
}
ct_save <- function(fit,out,preview=interactive(),excel=TRUE,colours=NULL,layout=1L,look=curve_default(TRUE)) {
  if (length(layout)!=1L || !layout %in% 1:3) stop("Choose 1, 2 or 3 for the output format.", call.=FALSE)
  if(dir.exists(out) && length(list.files(out,all.files=TRUE,no..=TRUE)))
    ct_stop("The results folder already contains files. Choose a new folder to avoid overwriting them.")
  if(!dir.exists(out) && !dir.create(out,recursive=TRUE)) ct_stop("Could not create the results folder.")
  for(k in c("activity","sleep","info","settings")) {
    d <- fit[[k]]
    for(j in c("Start","End")) if(j %in% names(d))
      d[[j]] <- format(d[[j]],"%Y-%m-%d %H:%M",tz="UTC")
    write.csv(d,file.path(out,paste0("Continuous_",k,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
  }
  if(!is.null(fit$issues)) {
    write.csv(fit$issues,file.path(out,"Continuous_status.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
    cat("See Continuous_status.csv for invalid readings in the selected period. Missing values are blank and timestamps are preserved.\n")
    for(g in fit$info$group) {
      x <- fit$data[fit$data$group==g,]
      cat(g,"  Missing activity points ",sum(is.na(x$activity)),", missing sleep points ",sum(is.na(x$sleep)),".\n",sep="")
    }
  }
  ct_legacy(fit,out)
  ct_figures(fit,out,preview,colours,layout,look)
  if(excel) ct_excel(fit,out,layout=layout,look=look)
  cat("\nDone. Results saved to ",normalizePath(out,winslash="/"),"\n",
      "Data points  ",nrow(fit$activity),"    Minutes per point  ",fit$b,"\nActivity and sleep use the same channels within each group.\n",
      "Continuous_reference uses yellow and grey shading. Continuous_paper uses a black and white bar. Both are available as PNG and PDF.\n",
      if(ct_has_dd(fit)) "Continuous_DD uses shading and Continuous_DD_bar uses a grey and black bar. Both repeat the previous LD schedule as a 24-hour reference. DD was dark throughout.\n" else "",
      if(layout!=1L)"Separate plots have filenames ending in _activity or _sleep.\n" else "",
      if(excel) "Saved Continuous.xlsx and separate CSV files.\n" else "Saved the tables as CSV files.\n",
      "Legacy contains AverageSleep.csv, AverageActive.csv and the original channel tables. The bins start at different times from those in the main plots.\n",sep="")
  invisible(fit)
}
ct_packages <- function(excel=TRUE) {
  pkgs <- c("ggplot2","patchwork",if(excel) "openxlsx")
  required <- c(ggplot2="3.4.0",patchwork="1.1.0",openxlsx="4.2.0")
  missing <- function() pkgs[!vapply(pkgs,function(p) {
    requireNamespace(p,quietly=TRUE) && utils::packageVersion(p)>=required[[p]]
  },logical(1))]
  need <- missing()
  if(length(need) && interactive()) {
    cat("Packages to install or update ",paste(need,collapse=", "),"\n",sep="")
    if(toupper(trimws(readline("Install from CRAN? Type Y and press Enter to continue > ")))=="Y")
      utils::install.packages(need,repos="https://cloud.r-project.org")
  }
  if(length(missing())) ct_stop("Install or update ",paste(missing(),collapse=", "),", then restart R and try again.")
}
ct_folder <- function(path) {
  stem <- file.path(dirname(path),paste0("Continuous_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  path <- stem
  i <- 1L
  while(file.exists(path)) {
    path <- paste0(stem,"_",i)
    i <- i+1L
  }
  path
}
# Non-interactive entry point for the future user interface. Each file represents one group.
continuous_run <- function(files,groups=tools::file_path_sans_ext(basename(files)),
                  exclude=rep("",length(files)),bin_min=30,ld_days=NULL,
                  on="08:00",off="20:00",start_day=1,end_day=NULL,out=ct_folder(files[1]),
                  preview=interactive(),excel=TRUE,colours=NULL,layout=1L) {
  ct_packages(excel)
  z <- lapply(files,ct_read)
  fit <- ct_compute(z,groups,exclude,bin_min,ld_days,on,off,start_day,end_day)
  ct_save(fit,out,preview,excel,colours,layout)
}


# Match the filename suffix after the monitor number so LD-only recordings in the same folder
# stay separate.
ct_batch <- function(path) {
  f <- list.files(dirname(path),pattern="^Monitor[0-9]+.*\\.txt$",ignore.case=TRUE,full.names=TRUE)
  suffix <- function(x) sub("^monitor[0-9]+","",tolower(basename(x)))
  if(!grepl("^monitor[0-9]+.*\\.txt$",tolower(basename(path)))) return(path)
  f <- f[suffix(f)==suffix(path)]
  f[order(as.numeric(sub("^monitor([0-9]+).*","\\1",tolower(basename(f)))))]
}
qc_selection <- function(path) {
  q <- utils::read.csv(path,fileEncoding="UTF-8-BOM",colClasses="character",check.names=FALSE,
                       na.strings=character(),comment.char="")
  required <- c("file","group","exclude","n","md5","start","end_inclusive","confirmed")
  if(!all(required %in% names(q)) || !nrow(q) || anyNA(q[,required]) ||
     any(q$confirmed!="yes") || anyDuplicated(q$file) || anyDuplicated(q$group) ||
     any(!nzchar(q$group)) || any(grepl("^[=+@-]|[[:cntrl:]]",q$group)) ||
     any(q$group %in% c("Day","Phase","Start","End","NA","NaN")) || any(!grepl("^Monitor[0-9]+.*[.]txt$",q$file,ignore.case=TRUE)) ||
     any(grepl("[/\\\\]",q$file))) stop("Select a Channel_selection.csv file saved after confirming your choices in actgraph_auto().",call.=FALSE)
  for(i in seq_len(nrow(q))) {
    s <- q$exclude[i]
    if(!grepl("^[0-9]+(,[0-9]+)*$",s))stop("Check the format of the channel numbers in the saved list.",call.=FALSE)
    drop <- if(s=="0")integer() else as.integer(strsplit(s,",",fixed=TRUE)[[1]])
    if(any(!drop %in% 1:32)||anyDuplicated(drop)||length(drop)>=32L||q$n[i]!=as.character(32-length(drop)))
      stop("The exclusions do not match the sample size in the saved list. Check the channel numbers.",call.=FALSE)
  }
  here <- dirname(normalizePath(path,winslash="/"))
  for(root in unique(c(here,dirname(here)))) {
    paths <- file.path(root,q$file)
    if(all(file.exists(paths)) && identical(tolower(unname(tools::md5sum(paths))),tolower(q$md5))) {
      cat("Verified the original TXT files. Review period ",q$start[1]," to ",q$end_inclusive[1],". Check the channels again if you change the date range.\n",sep="")
      print(q[c("file","group","exclude","n")],row.names=FALSE)
      return(list(path=paths,q=q))
    }
  }
  stop("The original TXT files are missing or have changed. Keep the list in the same folder as the matching TXT files or one level below it.",call.=FALSE)
}

continuous_auto <- function(path=NULL,config=NULL) {
  if(!interactive()){
    con <- file("stdin",open="r")
    on.exit(close(con),add=TRUE)
  }
  ask <- function(label,def="") {
    prompt <- paste0(label,if(nzchar(as.character(def))) paste0(" [",def,"]")," > ")
    if(interactive())a <- readline(prompt) else {
      cat(prompt)
      a <- readLines(con,n=1L,warn=FALSE)
      if(!length(a)){
        if(startsWith(label,"Saved results"))return("3")
        if(nzchar(as.character(def)))return(as.character(def))
        ct_stop("End of input.")
      }
    }
    a <- trimws(a)
    if(toupper(a)=="Q") ct_stop("Stopped.")
    if(nzchar(a)) a else as.character(def)
  }
  number <- function(label,def,values) repeat {
    a <- ask(label,def)
    if(grepl("^[0-9]+$",a) && as.numeric(a) %in% values) return(as.integer(a))
    cat("Enter an integer from ",min(values)," to ",max(values),".\n",sep="")
  }
  clock <- function(label,def) repeat {
    a <- gsub("：",":",ask(label,def),fixed=TRUE)
    if(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",a)) return(a)
    cat("Enter a time in 24-hour format, e.g. 08:00.\n")
  }
  cat("\nContinuous activity and sleep profiles with legacy tables\nPress Enter to accept the value in brackets or Q to quit.\n")
  cat("\nStep 1   Choose a Monitor TXT file for a new analysis or Continuous_activity.csv to redraw plots or rebuild the Excel workbook.\n",
      "Keep Continuous_sleep.csv, Continuous_info.csv and Continuous_settings.csv in the same folder as Continuous_activity.csv.\n",sep="")
  cat("To reuse your channel selection, choose Channel_selection.csv.\n")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path) || is.na(path) || !nzchar(path))return(invisible(NULL))
  if(!file.exists(path)||dir.exists(path))ct_stop("Select an existing Monitor TXT file or a CSV file from a continuous analysis.")
  chosen_qc <- NULL
  if(length(path)==1L&&tolower(basename(path))=="channel_selection.csv"){
    chosen_qc <- qc_selection(path)
    path <- chosen_qc$path[1]
  }
  if(grepl("^Continuous_(activity|sleep|info|settings|status)[.]csv$",basename(path),ignore.case=TRUE))
    return(invisible(ct_saved(path,ask,config)))
  if(!grepl("[.]txt$",path,ignore.case=TRUE))
    ct_stop("Choose Continuous_activity.csv to redraw plots or a Monitor TXT file for a new analysis.")
  ct_packages(TRUE)
  files <- if(is.null(chosen_qc))ct_batch(path) else chosen_qc$path
  print(basename(files))
  z <- lapply(files,ct_read)
  ct_check(z)
  t <- z[[1]]$t
  cat("Recording period ",ct_fmt(t[1])," to ",ct_fmt(tail(t,1))," (one row per minute).\n",sep="")
  all_issues <- ct_issues(z)
  ct_show_issues(all_issues)
  # Suggest the previous LD exclusions only when the file matches the reference recording
  # exactly. Otherwise, keep all channels by default.
  ids <- match(unname(tools::md5sum(files)),c("71952807485992762fc5f3dde96279bc",
           "9ef28c6d9b636b9bdb2d5bf08a12ec1e","49552b553303bc455464fa0b18b2ebd9",
           "86eb453f94bec4c67b99460b8e499d72"))
  cat("\nStep 2   Check the lighting schedule.\nChoose LD followed by DD, LD throughout or DD throughout.\n")
  first_on <- which(z[[1]]$light=="1" & z[[1]]$status=="1")[1]
  if(!is.na(first_on) && first_on>1L) cat("First light reading in column 10 of the first file ",
       ct_fmt(t[first_on]),". Enter the scheduled lights-on time.\n",sep="")
  default_on <- if(t[1]%%1440==0 && !is.na(first_on) && first_on>1L) "" else substr(ct_fmt(t[1]),12,16)
  on <- clock("Reference lights-on time marking the start of each day (e.g. 08:00)",default_on)
  span <- ct_days(z,on)
  cat("First complete day starts at ",ct_fmt(t[span$start]),". Complete days available  ",span$days,".\nColumn 10 provides a suggested value. Check it against your lighting schedule.\n",sep="")
  ld <- number("How many complete days at the start were LD? Enter 0 for DD throughout.",
               if(is.na(span$ld)) "" else span$ld,0:span$days)
  mins <- (ct_clock(on)+720)%%1440
  off <- sprintf("%02d:%02d",mins%/%60,mins%%60)
  if(ld>0) repeat {
    off <- clock("Lights-off time during LD",off)
    if(ct_clock(off)!=ct_clock(on)) break
    cat("Lights-off must differ from lights-on.\n")
  }
  if(ld==0) {
    cat("For DD-only recordings, the previous LD schedule can serve as a reference for subjective day and night. Check that the day starts at the previous lights-on time.\n")
    if(toupper(ask("Use the previous LD schedule to shade the plot? (Y/N)","N"))=="Y") {
      repeat {
        off <- clock("Previous lights-off time",off)
        if(ct_clock(off)!=ct_clock(on)) break
        cat("The reference lights-off and lights-on times must differ.\n")
      }
    } else off <- on  # No reference schedule. Use grey shading and a solid black bar.
  }
  cat("\nStep 3   Select consecutive days. Press Enter at both prompts to use all complete days.\n")
  cat("To compare with earlier results, use the same days and channels. Trimming the recording first can affect activity and sleep estimates near the end.\n")
  repeat {
    from <- number("Start day (day number)",1,seq_len(span$days))
    count <- number("Number of consecutive days to analyse",span$days-from+1,seq_len(span$days-from+1))
    to <- from+count-1L
    b <- number("Minutes per point (1, 5, 10, 15, 20, 30, 60 or 120)",30,c(1,5,10,15,20,30,60,120))
    rows <- span$start-1L+(from-1L)*1440L+seq_len(count*1440L)
    problems <- ct_issues(z,rows,b)
    if(is.null(problems)) {
      if(!is.null(all_issues)) cat("All invalid records fall outside the selected period. The analysis can proceed.\n")
      break
    }
    cat("Within the selected period\n")
    ct_show_issues(problems)
    cat("The plots and Continuous tables preserve the time axis. Missing or indeterminate values appear as gaps.\n",
        "For comparison, Legacy retains the original counts, including rows with an invalid status.\n",sep="")
    repeat {
      decision <- toupper(ask("Enter  Continue with gaps    R  Choose different days    Q  Quit","Y"))
      if(decision %in% c("Y","R")) break
    }
    if(decision=="Y") break
  }
  if (!is.null(chosen_qc)) cat("\nStep 4   Using the group names and exclusions from Channel_selection.csv.\n") else cat("\nStep 4   Exclude channels by group. Enter numbers or ranges such as 2,5,10-12, or enter 0 to keep all channels.\n")
  if(is.null(chosen_qc)&&any(!is.na(ids))) cat("These files match the LD/DD example. Check the suggested exclusions from the three-day LD analysis against the full recording.\n")
  groups <- exclude <- character(length(files))
  j <- 1L
  if(!is.null(chosen_qc)){
    groups <- chosen_qc$q$group
    exclude <- chosen_qc$q$exclude
    j <- length(files)+1L
  }
  repeat {
    while(j<=length(files)) {
      id <- ids[j]
      cat("\n[",j,"/",length(files),"]  ",basename(files[j]),"\n",sep="")
      x <- z[[j]]$x[rows,,drop=FALSE]
      quiet <- ct_quiet(x)
      tail0 <- ct_quiet(tail(x,720))
      if(length(quiet)) cat("Channels with zero counts in every valid reading  ",paste(quiet,collapse=", "),"\n")
      tail0 <- setdiff(tail0,quiet)
      if(length(tail0)) cat("Check these channels. All valid readings in the last 12 hours were zero.  ",paste(tail0,collapse=", "),"\n")
      g <- if(nzchar(groups[j])) groups[j] else if(is.na(id)) tools::file_path_sans_ext(basename(files[j])) else
            c("CS","IRMTK","KENKEN","OOGIMI")[id]
      repeat {
        g <- ask("Group name for the legend",g)
        if(!g %in% c(groups[seq_len(j-1L)],"Day","Phase","Start","End")) break
        cat("This name matches another group or a column heading. Choose a different name.\n")
      }
      groups[j] <- g
      default <- if(nzchar(exclude[j])) exclude[j] else if(is.na(id)) "0" else ct_example_exclusions[id]
      repeat {
        value <- ask(paste0(g," — channels to exclude"),default)
        drop <- if(value=="0") integer() else ct_delete(value)
        if(!anyNA(drop) && length(drop)<32) break
        cat("Enter channel numbers from 1 to 32. Keep at least one channel, or enter 0 to keep all.\n")
      }
      exclude[j] <- value
      cat("Channels retained ",32-length(drop),".\n",sep="")
      j <- j+1L
    }
    cat("\nStep 5   Confirm the selection to generate plots and save the Excel workbook\n",
        ct_fmt(t[rows[1]])," to ",ct_fmt(t[tail(rows,1)]+1)," (end time excluded)\n",
        "LD days  ",sum(from:to<=ld),"    DD days  ",sum(from:to>ld),"    Data points  ",length(rows)/b,"\n",sep="")
    if(to>ld && ct_clock(off)!=ct_clock(on)) cat(
      "Reference daytime during DD ",on," to ",off,", repeated every 24 hours. The recording was made in constant darkness during DD.\n",sep="")
    print(data.frame(file=basename(files),group=groups,exclude=exclude),row.names=FALSE)
    if(toupper(ask("Press Enter to save or N to review the groups and channels again","Y"))=="Y") break
    j <- 1L
  }
  opt <- curve_options(ask,config,ct=TRUE)
  layout <- opt$layout
  fit <- ct_compute(z,groups,exclude,b,ld,on,off,from,to)
  out <- ct_folder(files[1])
  ct_save(fit,out,layout=layout,look=opt$look)
  if(.Platform$OS.type=="windows" && interactive()) try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(fit)
}

    environment()
  }, envir = new.env(parent = target))

  # Identify known releases by their R tokens, ignoring the source location, indentation and line
  # breaks.
  # This lets us update a previous release in the same session while preserving user-defined
  # functions with the same name.
  previous_id <- function(fn) {
    text <- deparse(utils::removeSource(fn), width.cutoff=500L,
                    control=c("keepInteger","keepNA","niceNames"))
    tokens <- utils::getParseData(parse(text=text, keep.source=TRUE))
    tokens <- tokens[tokens$terminal, , drop=FALSE]
    key <- tokens$text[order(tokens$line1,tokens$col1)]
    tmp <- tempfile()
    on.exit(unlink(tmp), add=TRUE)
    writeBin(charToRaw(enc2utf8(paste0(paste(key, collapse="|"),"|"))),tmp)
    unname(tools::md5sum(tmp))
  }
  known <- c(
    ct_read = "97add776b8ffc32412a296b1c6c1ba8b",
    ct_compute = "fac6532d165be820e0229abce0c79ee1",
    ct_save = "d3dcdee2184e6bd2575d91d2d883baeb",
    ct_old = "74ccb45c0a9f039a36560263d610ba6b",
    continuous_auto = "ead6c6fb04c8312f5a06504d9e669d17",
    continuous_plot = "bfe0e0ba05f43d4df9d45067e59e2e2e",
    ct_figures = "7b5181a006b455d7abe9ad270eaf5c24",
    ct_save = "cc28844b8b37d31e69ff138381160d46",
    continuous_run = "f6cdf1c08cc9cb3117b305c27a478232",
    continuous_auto = "5b2525e7a9612d66ec4738b565c6be9d")
  # Check only the names listed in this script against objects in the current workspace.
  # Compare arguments, function bodies and constants directly. Source paths and byte compilation
  # may differ.
  known <- c(known, c(continuous_auto = "43ee54ccaa09f6dd74e2dbc55e6a0084", ct_save = "c29f027ec473a7e14383d9193992e73b", 
ct_excel = "1ca70b42fc74452b26dc10bbcb5b5da3"))
  known <- c(known, c(continuous_auto = "29fbf8b2c5ad48be2fa829bb559594d8", ct_save = "700c6bdfd314c038dfcd4af10ad68673", 
ct_figures = "e6d74e9895b2683712ac5b85ed5a1c28", ct_previews = "f44b8f46c9ed850a903a29990ea92ecd", 
continuous_plot = "7da28bbf8bf29f892a9d94c40bd99ccc", ct_repair_excel = "4ac78cb05c17cd8c53b252035d98c722"
))
  known <- c(known, c(continuous_auto = "cc45ba83dfc1d66d329c0551814e7474"))
  known <- c(known, continuous_auto = "75aba0089672fc80591bc2d23651f772", continuous_auto = "c1307d327cd4adfa9e95037332885b98", continuous_auto = "3fa9b3e35e0af3d69639eb2fd398ff3a")
  install <- function(private, entry) {
    present <- function(k) exists(k, envir=target, inherits=FALSE)
    item <- function(where, k) get(k, envir=where, inherits=FALSE)
    same <- function(k) {
      if (!present(k) || bindingIsActive(k, target) || bindingIsLocked(k, target)) return(FALSE)
      old <- item(target, k)
      ref <- item(private, k)
      if (!is.function(ref)) return(identical(old, ref))
      if (!is.function(old) || is.primitive(old)) return(FALSE)
      if (identical(utils::removeSource(old), utils::removeSource(ref), ignore.environment=TRUE)) return(TRUE)
      k %in% names(known) && is.null(attributes(utils::removeSource(old))) &&
        tryCatch(previous_id(old) %in% known[names(known)==k], error=function(e) FALSE)
    }
    existing <- present(entry)
    if (existing && !same(entry)) {
      message("Kept the existing version of ", entry,
              ". To load this version, start a new R session and source the file again.")
      return(invisible(FALSE))
    }
    helpers <- setdiff(ls(envir=private, all.names=TRUE), entry)
    candidates <- intersect(helpers, ls(envir=target, all.names=TRUE))
    # Remove matching copies of helpers and defaults only after identifying the corresponding
    # release in the workspace.
    matched <- if (existing) candidates[vapply(candidates, same, logical(1))] else character()
    kept <- setdiff(candidates, matched)
    assign(entry, item(private, entry), envir=target)
    if (length(matched)) rm(list=matched, envir=target, inherits=FALSE)
    if (length(kept)) {
      message("Kept these existing workspace objects  ", paste(kept, collapse=", "),
              ". This script uses its own copies.")
    }
    message("Loaded  ", entry, "()", if(entry=="continuous_auto") " 1.8 — Select Continuous_activity.csv to redraw plots or rebuild Excel." else " 1.6 — Select LD_bins.csv to redraw plots.",
            if (length(matched)) paste0("    Old helper objects removed ", length(matched), "") else "")
    invisible(TRUE)
  }
  install(ct, "continuous_auto")
  invisible(NULL)
})
