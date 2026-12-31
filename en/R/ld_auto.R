# To reuse group names and exclusions in version 1.8, select the Channel_selection.csv saved by
# actgraph_auto().
# Analyses from Monitor TXT files include Legacy output with fixed 30-minute bins for the legacy
# curves. Redrawing preserves earlier results.
# To redraw an LD profile, select LD_bins.csv or LD_hourly.csv. The raw TXT files are
# unnecessary.
# DAM 1.8  |  Mean daily activity and sleep profiles across LD days  |  UTF-8  |  R 4.1+
# In RStudio, click Source, then run ld_auto() in the Console. This script runs on its own.
# Select any Monitor TXT file from the batch. Choose 1 for a combined figure, 2 for separate
# plots or 3 for both.
# Raw files are read-only. Only ld_auto() is exposed to the workspace. Helper functions stay in a
# private environment.

local({
  target <- parent.env(environment())

  # Average profiles across LD days
  ld <- local({
# ---- Reusable plotting functions for LD profiles ----
# Build a patchwork figure from LD_bins.csv or a legacy hourly summary. This step uses the
# supplied sleep scores and set of flies.
# Plot the observations without smoothing or interpolation, using only public package APIs.
# ggplot2   https://ggplot2.tidyverse.org/
# ggprism   https://csdaw.github.io/ggprism/reference/theme_prism.html
# patchwork https://patchwork.data-imaginist.com/
# Tested with R 4.5.0, ggplot2 4.0.5, ggprism 1.0.7 and patchwork 1.3.2.

ld_packages <- function() {
  need <- c(ggplot2 = "3.5.0", ggprism = "1.0.5", patchwork = "1.2.0")
  missing <- names(need)[!vapply(names(need), function(pkg) {
    tryCatch(utils::packageVersion(pkg) >= need[[pkg]], error = function(e) FALSE)
  }, logical(1))]
  if (length(missing)) {
    cat("Packages to install or update  ", paste(missing, collapse = ", "), "\n")
    cmd <- 'install.packages(c("ggplot2","ggprism","patchwork"), repos="https://cloud.r-project.org")'
    if (!interactive() || !tolower(trimws(readline("Type Y to install in your R library or press Enter to cancel > "))) %in% c("y", "yes"))
      stop("Run the following command in the Console, then click Source again.\n", cmd, call. = FALSE)
    utils::install.packages(missing, repos = "https://cloud.r-project.org")
  }
  for (pkg in names(need)) {
    if (!requireNamespace(pkg, quietly = TRUE) || getNamespaceVersion(pkg) < need[[pkg]])
      stop("Restart R in RStudio. Check that you have ", pkg, " ", need[[pkg]], " or later installed.", call. = FALSE)
  }
  invisible(TRUE)
}

ld_normalize <- function(x) {
  if (!nrow(x)) stop("The table contains no data to plot.", call. = FALSE)
  # Express activity as counts and sleep as minutes per bin. Accept legacy hourly tables as well.
  rename <- function(old, new) names(x)[match(old, names(x))] <<- new
  if (!"bin_min" %in% names(x)) {
    if (all(c("activity","a_sem","sleep","s_sem") %in% names(x))) {
      rename(c("activity","a_sem","sleep","s_sem"),
             c("activity_counts_h","activity_sem","sleep_min_h","sleep_sem"))
      if (!"phase" %in% names(x)) x$phase <- ifelse(as.numeric(x$ZT) < 12, "L", "D")
    }
    if (all(c("activity_counts_h","sleep_min_h") %in% names(x)))
      rename(c("activity_counts_h","sleep_min_h"), c("activity_counts_bin","sleep_min_bin"))
    x$bin_min <- 60
  }
  fields <- c("ZT","bin_min","n","activity_counts_bin","activity_sem","sleep_min_bin","sleep_sem")
  if (!all(c("group","phase", fields) %in% names(x)))
    stop("Select LD_bins.csv or a legacy hourly table named LD_hourly.csv or hourly.csv.", call. = FALSE)
  for (k in fields) {
    # For a single channel, older hourly.csv files use NA for the SEM. Newer files leave the
    # field blank.
    if(is.character(x[[k]])) x[[k]][x[[k]] %in% c("NA","NaN","")] <- NA_character_
    v <- suppressWarnings(as.numeric(as.character(x[[k]])))
    if (any(!is.finite(v) & !is.na(x[[k]]))) stop(k, " contains invalid numbers.", call. = FALSE)
    x[[k]] <- v
  }
  width <- unique(x$bin_min)
  if (length(width) != 1L || is.na(width) || width < 1 || width > 720 ||
      width != floor(width) || 1440 %% width != 0)
    stop("Use a complete 24-hour summary with the same bin width throughout.", call. = FALSE)
  k <- 1440L %/% width
  gap <- if ("days" %in% names(x)) x$days %in% 0 else rep(FALSE,nrow(x))
  if (anyNA(x[, c("group","ZT","n","phase")]) || any(is.na(x$activity_counts_bin)!=gap) ||
      any(is.na(x$sleep_min_bin)!=gap) || all(gap) ||
      any(!nzchar(as.character(x$group))) || any(x$n < 1 | x$n != floor(x$n)) ||
      any(x$sleep_min_bin < 0 | x$sleep_min_bin > width | x$activity_counts_bin < 0,na.rm=TRUE))
    stop("Check the group names, sample sizes, times and mean values.", call. = FALSE)
  if (any(!x$phase %in% c("L","D")))
    stop("Some bins span a light transition. Use LD_bins.csv to recreate the original plot.", call. = FALSE)
  for (field in c("activity_sem", "sleep_sem")) {
    if (any(x[[field]] < 0, na.rm = TRUE) || any(is.na(x[[field]]) & x$n > 1 & !gap))
      stop(field, " has missing or negative values.", call. = FALSE)
    x[[field]][x$n == 1] <- NA_real_
  }
  x$group <- factor(x$group, levels = unique(as.character(x$group)))
  slot <- round(x$ZT * 60 / width)
  if (any(abs(x$ZT * 60 - slot * width) > 1e-6 | slot < 0 | slot >= k) ||
      any(table(x$group, factor(slot, levels = seq_len(k) - 1L)) != 1) ||
      any(vapply(split(x$n, x$group), function(v) length(unique(v)) != 1L, logical(1))))
    stop("Every group must cover a full LD day with a constant sample size across all bins.", call. = FALSE)
  if (any(vapply(split(x$phase, slot), function(v) length(unique(v)) != 1L, logical(1))))
    stop("Lighting schedules differ between groups.", call. = FALSE)
  # Start the reference plot at ZT18 unless it falls inside a bin. In that case, start at ZT0.
  origin <- if (1080 %% width == 0) 1080 else 0
  x$pos <- ((slot * width - origin) %% 1440) / 60
  x[order(x$group, x$pos), , drop = FALSE]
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

# LD_bins preserves the original bin width and gaps. If only hourly data are available, redraw in
# 60-minute bins.
# For raw TXT input only, reuse the legacy binning rules from continuous_auto() and the 12
# measures from dam_auto().
ld_legacy <- local({
ct_stop <- function(...) stop(...,call.=FALSE)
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

metrics <- list(
  key=c("tac","ama","active_pct","amr","rest_pct","wai","nob","mlt","mac","max_active","mean_rest","max_rest"),
  legacy=c("Total Activity","amount of Time active","%of time active","amount of time resting",
    "%of time resting","waking activeity index","Number of activity-rest bouts",
    "Mean length of time of one activity period","Mean activity during one activity period",
    "Maximum time of one activity period","Mean length of time of one resting period",
    "Maximum time of one resting period"))
# Score each uninterrupted stretch once. Use 1,440 minutes per full day and 720 per half day.
# In legacy mode, reproduce LDseparate_aquibin and DAMrestcalcHd by joining like phases across
# days before scoring sleep.
# In split mode, retain each minute’s state and split bouts at light transitions. Always keep the
# two sides of an excluded day separate.
calc12 <- function(x, blocks, half, method) {
  width <- if(half==0L) 1440L else 720L
  presplit <- identical(method,"presplit")
  if(presplit && half==0L)ct_stop("Full-day measures require the original, unsplit recording.")
  nday <- sum(lengths(blocks))/(if(presplit)720L else 1440L)
  stopifnot(nday>0,nday==floor(nday))
  parts <- list()
  for(ii in blocks){
    a <- x[ii,,drop=FALSE]
    if(any(!is.finite(a)))ct_stop("Some counts cannot be read. Choose complete days shared by all groups.")
    if(half==0L || presplit){
      # Pass previously separated records directly to the DAMrestcalcHd calculation. Do not split
      # them a second time.
      parts[[length(parts)+1L]] <- list(x=a,rest=ct_rest(a))
    } else {
      take <- which((seq_len(nrow(a))-1L)%%1440L %/% 720L == (half-1L))
      if(method=="legacy"){
        h <- a[take,,drop=FALSE]
        parts[[length(parts)+1L]] <- list(x=h,rest=ct_rest(h))
      } else {
        state <- ct_rest(a)
        for(k in split(take,(take-1L)%/%1440L))
          parts[[length(parts)+1L]] <- list(x=a[k,,drop=FALSE],rest=state[k,,drop=FALSE])
      }
    }
  }
  stopifnot(sum(vapply(parts,function(p)nrow(p$x),integer(1)))==nday*width)
  channel <- function(j){
    bouts <- do.call(rbind,lapply(parts,function(p){
      u <- rle(p$rest[,j])
      counts <- diff(c(0,cumsum(p$x[,j])[cumsum(u$lengths)]))
      cbind(sleep=u$values,duration=u$lengths,counts=counts)
    }))
    R <- bouts[,"sleep"]==1
    AD <- bouts[!R,"duration"]
    RD <- bouts[R,"duration"]
    AC <- bouts[!R,"counts"]
    av <- function(v) if(length(v)) mean(v) else NA_real_
    stopifnot(sum(AD)+sum(RD)==nday*width,all(bouts[R,"counts"]==0))
    c(sum(AC)/nday, sum(AD)/60/nday, sum(AD)/60/nday/(width/60)*100,
      sum(RD)/60/nday, sum(RD)/60/nday/(width/60)*100,
      if(length(AD)) (sum(AC)/nday)/(sum(AD)/nday) else NA_real_,
      length(AD)/nday,av(AD),av(AC[AC>0]),max(c(0,AD))/60,av(RD),max(c(0,RD))/60)
  }
  ans <- t(vapply(seq_len(ncol(x)),channel,numeric(12)))
  colnames(ans) <- metrics$key
  ans
}


ct_legacy <- function(fit,sub) {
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
    "旧表按连续时间排列。LD 主表按 ZT 跨日平均，请分开使用。")
  writeLines(enc2utf8(note),file.path(sub,"Legacy_readme.txt"),useBytes=TRUE)
}

  function(z, dates, light_min, out) {
    legacy <- file.path(out, "Legacy")
    if(!dir.create(legacy)) ct_stop("Could not create the Legacy folder.")
    times <- z[[1]]$t[z[[1]]$rows]
    stopifnot(length(times)==1440L*length(dates),
      all(vapply(z,function(m) identical(m$t[m$rows],times),logical(1))))
    spans <- split(seq_along(times),cumsum(c(TRUE,diff(times)!=1)))
    info <- data.frame(group=vapply(z,"[[",character(1),"name"),
      file=vapply(z,"[[",character(1),"file"),
      n=vapply(z,function(m)length(m$keep),integer(1)),
      kept=vapply(z,function(m)paste(m$keep,collapse=","),character(1)),row.names=NULL)
    meta_note <- c("LD 旧版对照表", paste("所选 LD 日",paste(dates,collapse=", ")),
      "旧表按所选日期的 TXT 原计数生成。异常状态的可读计数予以保留，异常零值不能据此判断静止或睡眠。",
      "LD 主图和主表仍执行原有异常筛选。核对日期时请看上一级 LD_settings.txt 和 LD_status.csv。",
      "LD_24h 中为 DAMrestcalc 的全天结果，12 行指标 × 原始 32 通道，包含从组均值中排除的通道。",
      if(light_min==720L) "LD_Light 与 LD_Dark 分别为明期与暗期。按旧版先拼接各连续区间内的同一明暗期，再按 DAMrestcalcHd 计算。"
      else "实际明暗时长不符合 12 h + 12 h，已跳过固定为 12 小时的 DAMrestcalcHd。",
      "指标只用所选日，不含曲线末尾的附加记录。非连续日期不跨缺口合并行为段。缺失或无定义的指标为 NA。",
      "旧版曲线按原始时间顺序输出，固定 30 分钟，不做跨天折叠。多日平均曲线的均值与 SEM 请用上一级 LD_bins.csv。")
    b <- 30L
    # Process each continuous block separately, aligning monitors by clock time. Use the next
    # minute to complete the final legacy bin only if all groups recorded it.
    for(k in seq_along(spans)) {
      ii <- spans[[k]]
      sub <- if(length(spans)==1L) legacy else file.path(legacy,sprintf("Block_%02d",k))
      if(!dir.exists(sub) && !dir.create(sub)) ct_stop("Could not create the folder for this block of legacy tables.")
      extra <- all(vapply(z,function(m) {
        last <- m$rows[tail(ii,1)]
        last < length(m$t) && m$t[last+1L]==m$t[last]+1
      },logical(1)))
      stamp <- times[ii]
      if(extra) stamp <- c(stamp,tail(stamp,1)+1)
      pos <- seq.int(1L,length(stamp),b)
      raw <- z[[1]]$metadata[z[[1]]$rows[ii[1]]-1L+pos,2:3,drop=FALSE]
      old <- list(activity=raw,sleep=raw,n=raw)
      detail <- reports <- vector("list",length(z))
      for(j in seq_along(z)) {
        m <- z[[j]]
        r <- m$rows[ii]
        if(extra) r <- c(r,tail(r,1)+1L)
        stopifnot(all(m$t[r]==stamp))
        one <- ct_old(m$original[r,,drop=FALSE],b,m$keep)
        for(nm in names(old)) old[[nm]][[j+2L]] <- one[[nm]]
        meta <- m$metadata[r[pos],,drop=FALSE]
        detail[[j]] <- list(Active=cbind(meta,one$all_activity),sleep=cbind(meta,one$all_sleep))
        reports[j] <- list(ct_issues(list(m),r))
      }
      issues <- do.call(rbind,reports)
      if(!is.null(issues)) {
        row_id <- 1L+ceiling((match(issues$time,ct_fmt(stamp))-1L)/b)
        issues$legacy_row <- ifelse(row_id<=length(pos),row_id,NA_integer_)
        issues$legacy_time <- ct_fmt(stamp[pos])[row_id]
      }
      ct_legacy(list(old=old,info=info,b=b,legacy_detail=detail,legacy_issues=issues,
                     legacy_short=!extra),sub)
      if(length(spans)>1L) meta_note <- c(meta_note,
        paste(basename(sub),ct_fmt(times[ii[1]]),"至",ct_fmt(times[tail(ii,1)])))
    }
    for(h in if(light_min==720L) 0:2 else 0L) {
      dest <- file.path(legacy,c("LD_24h","LD_Light","LD_Dark")[h+1L])
      if(!dir.create(dest)) ct_stop("Could not create the folder for the behavioural measures.")
      for(m in z) {
        blocks <- lapply(spans,function(i) m$rows[i])
        use <- m$rows
        if(h>0L) use <- use[((seq_along(use)-1L)%%1440L)%/%720L==h-1L]
        valid <- colSums(!is.finite(m$original[use,,drop=FALSE]))==0
        a <- matrix(NA_real_,32L,12L)
        if(any(valid)) a[valid,] <- calc12(m$original[,valid,drop=FALSE],blocks,h,"legacy")
        if(!all(valid)) meta_note <- c(meta_note,
          paste(basename(dest),m$file,"计数缺失，以下通道留为 NA",paste(which(!valid),collapse=",")))
        old <- as.data.frame(t(a))
        rownames(old) <- metrics$legacy
        names(old) <- paste0("V",1:32)
        stem <- tools::file_path_sans_ext(m$file)
        tag <- c("","light","dark")[h+1L]
        utils::write.csv(old,file.path(dest,paste0("result",tag,stem,".csv")),
                         row.names=TRUE,quote=FALSE,na="NA")
      }
    }
    note <- file.path(legacy,"Legacy_readme.txt")
    if(file.exists(note)) meta_note <- c(meta_note,"",readLines(note,encoding="UTF-8",warn=FALSE))
    writeLines(enc2utf8(meta_note),note,useBytes=TRUE)
    cat("  Legacy contains the original 30-minute time series and measures for all 32 channels.\n")
    if(length(spans)>1L) cat("  The dates are not consecutive. Each continuous block is saved separately under Legacy/Block_*.\n")
    if(light_min!=720L) cat("  The phases are not both 12 hours long. Legacy measures are available for the full day only.\n")
    invisible(legacy)
  }
})

ld_saved <- function(path,ask,config=NULL){
  if(!grepl("^(LD_bins|LD_hourly|hourly)[.]csv$",basename(path),ignore.case=TRUE))
    stop("Select LD_bins.csv, LD_hourly.csv or hourly.csv.",call.=FALSE)
  x <- utils::read.csv(path,fileEncoding="UTF-8-BOM",colClasses="character",
                       na.strings="",check.names=FALSE,comment.char="",fill=FALSE)
  if(anyDuplicated(names(x)))stop("The LD table has duplicate column headings. Select the original export.",call.=FALSE)
  if(!"phase" %in% names(x) && "ZT" %in% names(x))
    message("No phase labels were found. The plot will use light from ZT0 to ZT12 and darkness from ZT12 to ZT24.")
  if(!"bin_min" %in% names(x))cat("Hourly tables contain only 60-minute bins. To restore a different bin width, select LD_bins.csv.\n")
  z <- ld_normalize(x)
  cat("\nRedrawing mean LD profiles using the saved group means, sample sizes and SEMs.\nBin width ",z$bin_min[1]," min.\n",sep="")
  print(unique(z[c("group","n")]),row.names=FALSE)
  if(anyNA(z$activity_counts_bin))cat("Gaps in the curves indicate missing data.\n")
  opt <- curve_options(ask,config,replot=TRUE)
  ld_packages()
  out <- curve_folder(path,"LD")
  figs <- ld_export(x,out,preview=interactive() && is.null(config),layout=opt$layout,look=opt$look)
  curve_done(out)
  if(dir.exists(file.path(dirname(path),"Legacy"))) cat("The existing Legacy folder and its tables are unchanged.\n")
  else cat("There is no Legacy folder for this summary. To generate legacy tables, rerun the analysis with the original Monitor TXT files.\n")
  invisible(list(folder=out,bins=z,plots=figs))
}

ld_plot <- function(hourly, style = c("paper", "reference"), colours = NULL, panel_type = c("combined","activity","sleep"), look=curve_default()) {
  panel_type <- match.arg(panel_type)
  ld_packages()
  style <- match.arg(style)
  d <- ld_normalize(hourly)
  ids <- levels(d$group)
  ng <- length(ids)
  magnify <- max(1,look$x_pt/8,look$y_pt/8,look$title_pt/9.25,look$legend_pt/8.3)
  size_factor <- 1+.48*(magnify-1)
  labs <- paste0(ids, " (n = ", d$n[match(ids, d$group)], ")")
  if (is.null(colours)) {
    # Use the Okabe–Ito palette. The first four groups are blue, vermilion, bluish green and
    # reddish purple.
    colours <- c("#0072B2", "#D55E00", "#009E73", "#B95C95",
                 "#222222", "#E69F00", "#56B4E9")
    if (ng > length(colours)) colours <- grDevices::hcl.colors(ng, "Dark 3")
  }
  if (length(colours) < ng) stop("There are fewer colours than groups.")
  pal <- setNames(colours[seq_len(ng)], ids)
  paper <- style == "paper"
  # Each point marks the start of its bin. Keep the time order and phase shading of the original
  # hourly plot.
  width <- d$bin_min[1]
  step <- width / 60
  k <- 1440L %/% width
  phase <- rle(as.character(d$phase[seq_len(k)]))
  ends <- cumsum(phase$lengths) * step
  offset <- if (paper) step/2 else 0
  xr <- if (paper) c(-offset, 24-offset) else c(0, 24-step)
  blocks <- data.frame(left = ends - phase$lengths * step - offset,
                       right = pmin(ends - offset, xr[2]), state = phase$values)
  night <- subset(blocks, state == "D" & left < right)
  last <- 24 - step
  marks <- if (k <= 6) d$pos[seq_len(k)] else c(seq(0, last - 2, 6), last)
  mt <- round(marks * 60 + d$ZT[1] * 60) %% 1440L
  mark_labels <- ifelse(mt %% 60 == 0, as.character(mt %/% 60),
                        sprintf("%d:%02d", mt %/% 60, mt %% 60))
  legend_cols <- max(1L, min(ng, 4L, floor((if(panel_type=="combined")96 else 64) * size_factor * 8.3 / look$legend_pt / (max(nchar(labs, type = "width")) + 6))))
  legend_cols <- ceiling(ng / ceiling(ng / legend_cols))
  key <- ggplot2::guide_legend(ncol = legend_cols, byrow = TRUE,
                              override.aes = list(linewidth = 0.78))
  panel <- function(sleep) {
    z <- d
    z$y <- if (sleep) z$sleep_min_bin else z$activity_counts_bin
    err <- if (sleep) z$sleep_sem else z$activity_sem
    z$lo <- z$y - err
    z$hi <- z$y + err
    unit <- if (width == 60) "h" else paste(width, "min")
    axis_label <- sprintf(if (sleep) "Sleep time (min / %s)" else "Activity (counts / %s)", unit)
    ymax <- max(1, z$y, z$hi, na.rm = TRUE)
    ticks <- if (sleep) {
      if (width == 60L) seq(0, 60, 10) else {
        t <- pretty(c(0, width), n = 5)
        c(t[t >= 0 & t <= width * .90], width)
      }
    } else pretty(c(0, ymax), n = 5)
    # Extend the ticks to cover the highest observation and its error band. Reserve the upper
    # margin for the light–dark bar.
    if (max(ticks) < ymax - 1e-7) ticks <- pretty(c(0, ymax), n = 5)
    unit_y <- max(ymax, ticks)
    low <- min(-unit_y * 0.018, z$lo, na.rm = TRUE)
    high <- unit_y * if (paper) 1.122 else 1.048
    z$trace <- if (anyNA(z$y)) interaction(z$group,cumsum(is.na(z$y)),drop=TRUE) else z$group
    p <- ggplot2::ggplot(z[!is.na(z$y),], ggplot2::aes(x = pos, y = y, group = trace, colour = group))
    if (paper) {
      p <- p +
        ggplot2::annotate("rect", xmin = xr[1], xmax = xr[2], ymin = 1.070*unit_y,
                          ymax = 1.115*unit_y, colour = "#202020", fill = "white", linewidth = .24) +
        ggplot2::geom_rect(data = night, ggplot2::aes(xmin = left, xmax = right),
                           inherit.aes = FALSE, ymin = 1.070*unit_y, ymax = 1.115*unit_y,
                           fill = "#202020", colour = NA)
    } else {
      p <- p +
        ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
                          fill = "#FFF9E3") +
        ggplot2::geom_rect(data = night, ggplot2::aes(xmin = left, xmax = right),
                           inherit.aes = FALSE, ymin = -Inf, ymax = Inf, fill = "#ECEDEF")
    }
    band <- z[!is.na(z$lo) & !is.na(z$hi), , drop = FALSE]
    if (nrow(band)) p <- p + ggplot2::geom_ribbon(
      data = band, ggplot2::aes(ymin = lo, ymax = hi, fill = group),
      alpha = (if (paper) .15 else .16)*look$band_pct/100, colour = NA, show.legend = FALSE)
    p <- p + ggplot2::geom_line(linewidth = (if (paper) .47 else .57)*look$line_pct/100, lineend = "round")
    if (paper && width >= 15) p <- p + ggplot2::geom_point(size = if (width >= 30) .78 else .48, shape = 16, show.legend = FALSE)
    p +
      ggplot2::scale_colour_manual(values = pal, breaks = ids, labels = labs, name = NULL, guide = key) +
      ggplot2::scale_fill_manual(values = pal, guide = "none") +
      ggplot2::scale_x_continuous(breaks = marks, labels = mark_labels) +
      ggplot2::scale_y_continuous(breaks = ticks, guide = ggplot2::guide_axis(cap = "upper")) +
      ggplot2::coord_cartesian(xlim = xr, ylim = c(low, high), expand = FALSE) +
      ggplot2::labs(x = "Zeitgeber time (h)", y = axis_label) +
      ggprism::theme_prism(base_size = 9, base_fontface = "plain", base_family = "sans",
                           base_line_size = .31, base_rect_size = .31) +
      ggplot2::theme(
        axis.text = ggplot2::element_text(colour = "#151515", size = 8),
        axis.text.x = ggplot2::element_text(size=look$x_pt),
        axis.text.y = ggplot2::element_text(size=look$y_pt),
        axis.title = ggplot2::element_text(size = look$title_pt, face = "plain", colour = "#101010"),
        axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 4)),
        axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 5)),
        axis.ticks.length = grid::unit(1.1, "mm"),
        plot.tag = ggplot2::element_blank(),
        plot.margin = ggplot2::margin(2, 8, 3, 3))
  }
  panels <- switch(panel_type, combined = list(panel(FALSE),panel(TRUE)),
                   activity = list(panel(FALSE)), sleep = list(panel(TRUE)))
  fig <- patchwork::wrap_plots(panels, ncol = length(panels), guides = "collect")
  fig <- fig & ggplot2::theme(
    legend.position = "bottom", legend.title = ggplot2::element_blank(),
    legend.text = ggplot2::element_text(size = look$legend_pt, face = "plain", colour = "black"),
    legend.key.width = grid::unit(6, "mm"), legend.key.height = grid::unit(3, "mm"),
    legend.margin = ggplot2::margin(1, 0, 1, 0), legend.box.spacing = grid::unit(1.3, "mm"),
    legend.key.spacing.x = grid::unit(4, "mm"))
  attr(fig, "ld_width") <- (if(panel_type=="combined")180 else 122)*size_factor
  attr(fig, "ld_height") <- (if(panel_type=="combined")85 else 90)*size_factor + (ceiling(ng / legend_cols) - 1) * 6*max(1,look$legend_pt/8.3)
  fig
}

ld_export <- function(hourly, folder, colours = NULL, preview = interactive(), layout = 1L, look=curve_default()) {
  if (length(layout)!=1L || !layout %in% 1:3) stop("Choose 1, 2 or 3 for the output format.", call.=FALSE)
  if (!dir.exists(folder)) stop("Results folder not found.")
  save_one <- function(fig, name, kind) {
    h <- attr(fig, "ld_height") / 25.4
    w <- attr(fig,"ld_width") / 25.4
    f <- file.path(folder, paste0(name, ".", kind))
    if (kind == "png") {
      grDevices::png(f, width = w, height = h, units = "in", res = 600, bg = "white")
    } else if (capabilities("aqua")) {
      grDevices::quartz(type = "pdf", file = f, width = w, height = h)
    } else if (capabilities("cairo")) {
      grDevices::cairo_pdf(f, width = w, height = h, bg = "white")
    } else grDevices::pdf(f, width = w, height = h, useDingbats = FALSE)
    on.exit(grDevices::dev.off())
    print(fig)
  }
  types <- c(if(layout!=2L)"combined",if(layout!=1L)c("activity","sleep"))
  figs <- list()
  styles <- switch(look$background,c("paper","reference"),"reference","paper")
  for(type in types)for(style in styles){
    stem <- if(style=="paper")"LD" else "LD_reference"
    if(type!="combined") stem <- paste0(stem,"_",type)
    figs[[stem]] <- ld_plot(hourly, style, colours, type,look)
  }
  for (name in names(figs)) {
    save_one(figs[[name]], name, "png")
    tryCatch(save_one(figs[[name]], name, "pdf"),
             error = function(e) message("Could not export the PDF. The PNG was saved. ", conditionMessage(e)))
  }
  if (preview) tryCatch({
    for (fig in figs) print(fig)
  }, error = function(e) message("Open the saved figure to view it."))
  invisible(figs)
}

# ---- Minute-by-minute scoring and 12 behavioural measures from the lab’s DAMrestcalc() ----
# The matrix x contains the selected one-minute counts, with one row per minute and one column
# per channel.
# The minute vector gives an absolute minute index for each row. Adjacent LD days form one
# continuous record.
# Apply the boundary rules once per continuous block. Restart scoring after any gap between
# selected days.
ld_damrestcalc <- function(x, minute) {
  x <- as.matrix(x)
  n <- nrow(x)
  if (!is.numeric(x) || !ncol(x) || !n || n != length(minute) ||
      any(!is.finite(x)) || any(x < 0) || any(x != floor(x)) ||
      any(!is.finite(minute)) || any(diff(minute) <= 0))
    stop("Use one-minute readings in chronological order with no missing or negative counts.", call. = FALSE)

  period <- 5L
  blocks <- split(seq_len(n), cumsum(c(TRUE, diff(minute) != 1)))
  if (any(lengths(blocks) %% 1440L != 0L))
    stop("Each continuous block must contain complete LD days.", call. = FALSE)
  days <- n / 1440
  rest <- matrix(FALSE, n, ncol(x))

  for (ii in blocks) {
    # These steps correspond to e[1,t] = "R" and act = rbind(a, s) in the original code.
    # The five trailing rows of zeros are for look-ahead only. They contribute neither time nor
    # activity to the totals.
    a <- x[ii, , drop = FALSE]
    act <- rbind(a, matrix(0, period, ncol(a)))
    # Sum the current count and the next four counts, as in the original five-minute sum() loop.
    ahead <- matrix(0, nrow(a), ncol(a))
    for (k in 0:(period - 1L))
      ahead <- ahead + act[seq_len(nrow(a)) + k, , drop = FALSE]
    prev_rest <- rep(TRUE, ncol(a))
    for (i in seq_len(nrow(a))) {
      # A resting fly (R) stays at rest if the current count is zero.
      # An active fly (A) switches to rest only if the current count and the next four counts are
      # all zero.
      now <- (prev_rest & a[i, ] == 0) | (!prev_rest & ahead[i, ] == 0)
      rest[ii[i], ] <- now
      prev_rest <- now
    }
  }

  # DAMrestcalc has already assigned R or A. Use rle() only to measure the length of each bout.
  # A gap between selected days always separates bouts, even if the state is the same on both
  # sides.
  one <- function(j) {
    pieces <- lapply(blocks, function(ii) {
      b <- rle(rest[ii, j])
      end <- cumsum(b$lengths)
      counts <- diff(c(0, cumsum(x[ii, j])[end]))
      data.frame(rest = b$values, len = b$lengths, counts = counts)
    })
    bouts <- do.call(rbind, pieces)
    AD <- bouts$len[!bouts$rest]
    RD <- bouts$len[bouts$rest]
    AC <- bouts$counts[!bouts$rest]
    # If there are no bouts of a given type, keep the legacy maximum of zero. Leave undefined
    # means and ratios blank in the CSV.
    c(activity_counts_day = sum(AC) / days,
      active_h_day = sum(AD) / 60 / days,
      active_pct = sum(AD) / 60 / days / 24 * 100,
      rest_h_day = sum(RD) / 60 / days,
      rest_pct = sum(RD) / 60 / days / 24 * 100,
      waking_activity_index = if (length(AD)) (sum(AC) / days) / (sum(AD) / days) else NA_real_,
      active_bouts_day = length(AD) / days,
      mean_active_min = if (length(AD)) mean(AD) else NA_real_,
      mean_counts_active_bout = if (length(AC)) mean(AC[AC > 0]) else NA_real_,
      max_active_h = max(c(0, AD)) / 60,
      mean_rest_min = if (length(RD)) mean(RD) else NA_real_,
      max_rest_h = max(c(0, RD)) / 60)
  }
  metrics <- as.data.frame(t(vapply(seq_len(ncol(x)), one, numeric(12))))
  stopifnot(all(x[rest] == 0), all(colSums(x) / days == metrics$activity_counts_day),
            all(abs(colSums(rest) / days - 60 * metrics$rest_h_day) < 1e-8))
  list(activity = x, rest = rest, metrics = metrics)
}

# ---- LD analysis and summary statistics ----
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

ld_auto <- function(path = NULL, config = NULL) {
  # Read from the RStudio Console with readline() or from standard input under Rscript.
  if (!interactive()) {
    con <- file("stdin", open = "r")
    on.exit(close(con), add = TRUE)
  }
  ask <- function(label, default = "") {
    prompt <- paste0(label, if (nzchar(default)) paste0(" [", default, "]"), " > ")
    if (interactive()) {
      s <- readline(prompt)
    } else {
      cat(prompt)
      flush.console()
      s <- readLines(con, n = 1L, warn = FALSE)
      if (!length(s) && nzchar(default))return(default)
      if (!length(s)) stop("End of input. Click Source in RStudio or run the file with Rscript.", call. = FALSE)
    }
    s <- trimws(s)
    if (tolower(s) == "q") stop("Stopped. The original data are unchanged.", call. = FALSE)
    if (nzchar(s)) s else default
  }
  number <- function(label, default, lo, hi) {
    repeat {
      s <- ask(label, as.character(default))
      if (grepl("^[0-9]+$", s) && as.numeric(s) >= lo && as.numeric(s) <= hi)
        return(as.integer(s))
      cat(sprintf("  Enter an integer from %d to %d.\n", lo, hi))
    }
  }
  clock <- function(minutes) sprintf("%02d:%02d", (minutes %/% 60) %% 24, minutes %% 60)
  ask_clock <- function(label, default) {
    repeat {
      s <- gsub("：", ":", ask(label, default), fixed = TRUE)
      if (grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$", s)) {
        hm <- as.integer(strsplit(s, ":", fixed = TRUE)[[1]])
        return(60L * hm[1] + hm[2])
      }
      cat("  Enter the time in 24-hour format, e.g. 08:00.\n")
    }
  }
  # Parse only numbers, ranges and separators. Never evaluate the input as R code.
  parse_ids <- function(s, limit, zeros = NULL) {
    if (!nzchar(s)) return(integer())
    s <- gsub("[，、；;]", ",", toupper(s))
    s <- gsub("[[:space:]]*[-~～:：—–至][[:space:]]*", "-", s)
    tokens <- strsplit(s, "[,[:space:]]+")[[1]]
    ids <- integer()
    for (tok in tokens) {
      if (tok == "Z" && !is.null(zeros)) {
        ids <- c(ids, zeros)
      } else {
        if (!grepl("^[0-9]+(-[0-9]+)?$", tok)) return(NULL)
        v <- as.numeric(strsplit(tok, "-", fixed = TRUE)[[1]])
        if (any(v < 1 | v > limit) || v[1] > v[length(v)]) return(NULL)
        ids <- c(ids, seq.int(v[1], v[length(v)]))
      }
    }
    sort(unique(as.integer(ids)))
  }
  collapse_ids <- function(x, empty = "None") {
    if (!length(x)) return(empty)
    x <- sort(unique(x))
    blocks <- split(x, cumsum(c(TRUE, diff(x) != 1)))
    paste(vapply(blocks, function(b) {
      if (length(b) == 1) as.character(b) else paste0(b[1], "-", tail(b, 1))
    }, character(1)), collapse = ", ")
  }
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
  read_monitor <- function(path) {
    fail <- function(msg) stop(basename(path), "  ", msg, call. = FALSE)
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    line_no <- which(nzchar(trimws(lines)))
    lines <- lines[line_no]
    if (!length(lines)) fail("This file is empty.")
    if (any(lengths(strsplit(lines, "\t", fixed = TRUE)) != 42L))
      fail("Expected 42 tab-separated columns, with 10 fields of recording information followed by 32 channels.")
    d <- read.delim(text = lines, header = FALSE, quote = "", comment.char = "",
                    colClasses = "character", strip.white = TRUE, na.strings = c("", "NA"))
    status <- d[[4]]
    status[is.na(status)] <- "(missing)"
    valid <- status == "1"
    if (anyNA(d[, 2:3]) || any(!tolower(d[[8]][valid]) %in% "ct"))
      fail("A date or time is missing, or a valid record is not in Ct format.")
    if (any(!grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:00$", d[[3]])))
      fail("Use whole-minute timestamps such as 08:00:00.")
    dates <- parse_dates(d[[2]])
    if (anyNA(dates)) fail("Unrecognised date format. An example of a valid date is 23 Nov 26.")
    # Use integer minutes to avoid shifts due to local time zones or daylight saving time.
    mins <- as.numeric(dates) * 1440 + 60 * as.numeric(sub(":.*", "", d[[3]])) +
      as.numeric(sub("^[0-9]+:([0-9]+):00$", "\\1", d[[3]]))
    step <- diff(mins)
    if (any(step <= 0)) fail("Timestamps are duplicated or out of order. Check the original recording.")
    if (!any(step == 1)) fail("No consecutive one-minute readings were found. Sleep cannot be scored minute by minute.")
    if (any(step > 1)) cat("  Gaps detected. LD days with missing timestamps cannot be selected. Sleep bouts will not be joined across gaps.\n")
    raw <- as.matrix(d[, 11:42])
    x <- matrix(suppressWarnings(as.numeric(raw)), ncol = 32L)
    bad <- which(valid & (!is.finite(x) | x < 0 | x != floor(x)), arr.ind = TRUE)
    if (nrow(bad)) fail(sprintf("Record %d, channel %d has a missing or invalid count. Check the original value. It will not be replaced with zero.",
                                bad[1, 1], bad[1, 2]))
    invalid <- !is.finite(x) | x < 0 | x != floor(x)
    if(any(invalid)) x[invalid] <- NA_real_
    original <- x
    if(any(!valid)) x[!valid, ] <- NA_real_
    light <- d[[10]]
    light[!valid] <- NA_character_
    list(file = basename(path), t = mins, x = x, light = light,
         original = original, metadata = d[,1:10,drop=FALSE],
         status = status, record = d[[1]], line = line_no)
  }
  timestamp <- function(t) paste(as.Date(t %/% 1440, origin = "1970-01-01"), clock(t))
  # Only allow complete days that start at ZT0 and contain 1,440 distinct one-minute timestamps.
  complete_days <- function(m, on) {
    freq <- table((m$t - on) %/% 1440)
    as.numeric(names(freq)[freq == 1440L])
  }
  cat("\n  LD   ·   Mean activity and sleep profiles across days   ·   DAMrestcalc\n",
      "  Press Enter to accept the default in brackets. Type Q and press Enter to quit.\n",
      "\nStep 1   Select a Monitor TXT file or Channel_selection.csv for a new analysis. To redraw plots, select LD_bins.csv.\n",
      "  You can also use LD_hourly.csv or hourly.csv. Redrawing uses the saved groups and bin width. No TXT files are needed.\n", sep = "")
  # Open a file picker in RStudio. Batch jobs can supply the path directly or use standard input.
  if (is.null(path)) {
    if (interactive()) {
      path <- tryCatch(file.choose(), error = function(e) NULL)
      if (!length(path) || is.na(path) || !nzchar(path)) {
        cat("Selection cancelled. No files were changed.\n")
        return(invisible(NULL))
      }
    } else {
      path <- ask("Monitor TXT file, folder or LD_bins.csv")
      if (!nzchar(path)) path <- getwd()
    }
  }
  path <- path.expand(gsub("^[\"']|[\"']$", "", path))
  if (!file.exists(path)) stop("The selected file or folder could not be found. Run ld_auto() again.", call. = FALSE)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  chosen_qc <- NULL
  if(length(path)==1L&&tolower(basename(path))=="channel_selection.csv"){
    chosen_qc <- qc_selection(path)
    path <- chosen_qc$path[1]
  }
  if(!dir.exists(path) && grepl("[.]csv$",path,ignore.case=TRUE))
    return(invisible(ld_saved(path,ask,config)))
  folder <- if (dir.exists(path)) path else dirname(path)
  pattern <- "^Monitor[0-9]+.*[.]txt$"
  paths <- list.files(folder, pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  paths <- paths[!dir.exists(paths)]
  if (!dir.exists(path)) {
    if (!grepl(pattern, basename(path), ignore.case = TRUE))
      stop("Select a numbered Monitor TXT file such as Monitor24.txt.", call. = FALSE)
    suffix <- function(v) sub("^monitor[0-9]+", "", tolower(basename(v)))
    paths <- paths[suffix(paths) == suffix(path)]
  }
  if (!length(paths)) stop("No matching Monitor TXT files were found in this folder.", call. = FALSE)
  ids <- as.numeric(sub("^monitor([0-9]+).*", "\\1", tolower(basename(paths))))
  paths <- paths[order(ids, basename(paths))]
  if(!is.null(chosen_qc))paths <- chosen_qc$path
  cat("  Folder  ", folder, "\n  Files in this batch  ", paste(basename(paths), collapse = ", "), "\n", sep = "")
  ld_packages()
  monitors <- lapply(paths, function(path) {
    cat("  Reading ", basename(path), "  ", sep = "")
    m <- read_monitor(path)
    cat(timestamp(m$t[1]), " to ", timestamp(tail(m$t, 1)), "  |  ",
        length(m$t), " rows   ·   32 channels\n", sep = "")
    m
  })

  # Retain the source line numbers and all timestamps. Handle monitor errors after the user
  # selects a time window.
  issues <- do.call(rbind, lapply(monitors, function(m) {
    i <- which(m$status != "1")
    if (!length(i)) return(NULL)
    data.frame(file=m$file, line=m$line[i], record=m$record[i],
               time=timestamp(m$t[i]), status=m$status[i], minute=m$t[i])
  }))
  if (!is.null(issues)) {
    cat("  These records have no valid readings. Column 4 gives the status of the entire monitor.\n")
    for (i in seq_len(min(8L,nrow(issues)))) {
      d <- issues[i, ]
      cat("  ", d$file, "  line ", d$line, "  ", d$time, "  status ", d$status, "\n", sep="")
    }
    if (nrow(issues)>8) cat("  Only the first eight records are shown. All flagged records will be listed in LD_status.csv.\n")
    if ("50" %in% issues$status) cat("  Status 50 indicates a problem with the power supply interface connection. Invalid zeros are excluded from sleep scoring.\n")
  }
  cat("\nStep 2   Check the light–dark cycle and choose the number of minutes per point\n")
  # Show the transitions recorded in column 10 so the user can check their timing against the
  # planned lighting schedule.
  m <- monitors[[1]]
  if (length(m$light)>1 && all(m$light[m$status=="1"] %in% c("0", "1"))) {
    changes <- head(which(m$light[-1] != m$light[-length(m$light)]) + 1L, 4L)
    if (length(changes)) cat("  First light transitions in column 10 of the first file  ",
      paste(paste0(clock(m$t[changes]), "→", m$light[changes]), collapse = "  "), "\n", sep = "")
  }
  cat("  Use the scheduled times. Each day starts at lights-on (ZT0) and ends one minute before the next lights-on.\n")
  repeat {
    on <- ask_clock("Daily lights-on time", "08:00")
    repeat {
      off <- ask_clock("Daily lights-off time", clock(on + 720))
      light_min <- (off - on) %% 1440L
      if (light_min > 0L) break
      cat("  Lights-on and lights-off times must differ. Enter them again.\n")
    }
    days <- sort(Reduce(intersect, lapply(monitors, complete_days, on = on)))
    if (length(days)) break
    cat("  No complete LD day is shared by all groups. Check the recordings or adjust the lights-on time. Enter Q to quit.\n")
  }
  cat("  Sleep is always scored using the 5-minute DAMrestcalc rule. The bin width only changes how much time each point represents.\n")
  widths <- seq_len(720L)
  widths <- widths[1440L %% widths == 0L & light_min %% widths == 0L]
  default_bin <- max(widths[widths <= 60L])
  repeat {
    bin <- number("Minutes per point (e.g. 5, 10, 15, 30 or 60)", default_bin, 1, 720)
    if (bin %in% widths) break
    cat("  The bin width must divide both phases evenly. Available widths in minutes ", paste(widths, collapse = ", "), ".\n", sep = "")
  }
  cat(sprintf("  Points per group  %d. The first bin starts at %s and excludes the reading at %s.\n",
              1440L %/% bin, clock(on), clock(on + bin)))
  cat("  Recorded zeros are retained, including inactivity at the end of the recording. Use your experimental notes to exclude invalid channels.\n")

  cat("\nStep 3   Choose the days to analyse\n")
  if (!is.null(issues)) {
    issues$day_no <- (issues$minute - on) %/% 1440
    issues$ld_day <- as.character(as.Date(issues$day_no,origin="1970-01-01"))
    start <- issues$minute - (issues$minute - on) %% bin
    issues$bin_start <- timestamp(start)
    issues$bin_end <- timestamp(start+bin)
  }
  for (i in seq_along(days)) {
    t0 <- days[i] * 1440 + on
    flag <- if (days[i] %in% issues$day_no) "  [invalid readings]" else ""
    cat(sprintf("  Day %d   %s to %s%s\n", i, timestamp(t0), timestamp(t0 + 1439),flag))
  }
  cat("  For consecutive days, enter the first day and then the number of days. You can also enter 1-3 for the first three days or 1,3 for days 1 and 3 only.\n")
  repeat {
    first <- ask("Start day or list of days", "1")
    chosen <- parse_ids(first, length(days))
    if (!length(chosen)) {
      cat("  Choose from the day numbers above.\n")
      next
    }
    if (grepl("^[0-9]+$", first)) {
      maxdays <- length(days) - chosen + 1L
      n <- number(sprintf("How many days should be included starting on day %d? (maximum %d)", chosen, maxdays),
                  maxdays, 1, maxdays)
      chosen <- seq.int(chosen, length.out = n)
    }
    break
  }
  start_minutes <- days[chosen] * 1440 + on
  dates <- as.Date(days[chosen], origin = "1970-01-01")
  nd <- length(dates)
  if (!is.null(issues)) issues$selected_day <- issues$day_no %in% days[chosen]
  idx <- unlist(lapply(start_minutes, function(t0) t0 + 0:1439), use.names = FALSE)
  cat("  Days selected  ", nd, " —  ", paste(dates, collapse = ", "), "\n", sep = "")
  if (any(diff(days[chosen]) != 1)) cat("  The dates are not consecutive. DAMrestcalc scores each continuous block separately. Each day has equal weight in the mean.\n")

  if (!is.null(chosen_qc)) cat("\nStep 4   Using the group names and exclusions from Channel_selection.csv.\n") else cat("\nStep 4   Choose channels to exclude from each group for this analysis only\n",
      "  For example, 1,3,5-8 excludes channels 1, 3 and 5 through 8. Spaces and full-width commas are also accepted.\n",
      "  Press Enter to keep all channels. Enter Z to exclude the listed all-zero channels or Z,2,9 to exclude channels 2 and 9 as well.\n",
      "  An all-zero channel counts as a full day of sleep if retained. Check your notes. Enter S to skip the entire group.\n", sep = "")
  for (i in seq_along(monitors)) {
    m <- monitors[[i]]
    r <- match(idx, m$t)
    stopifnot(!anyNA(r))
    monitors[[i]]$rows <- r
    mat <- matrix(m$x[r, , drop=FALSE], nrow=1440L)
    totals <- matrix(colSums(mat,na.rm=TRUE), nrow=nd)
    observed <- matrix(colSums(!is.na(mat)),nrow=nd)
    monitors[[i]]$zero <- which(colSums(observed)>0 & colSums(totals)==0)
    monitors[[i]]$partial <- which(colSums(totals==0 & observed==1440L)>0 & colSums(totals)>0)
  }
  repeat {
    labels <- character()
    for (i in seq_along(monitors)) {
      m <- monitors[[i]]
      cat(sprintf("\n  [%d/%d] %s   ·   Channels 1–32\n", i, length(monitors), m$file))
      cat("  Channels with zero counts in every valid reading during this period  ", collapse_ids(m$zero), "\n", sep = "")
      if (length(m$partial)) cat("  Check these channels with zero counts for one or more full days  ", collapse_ids(m$partial), "\n", sep = "")
      repeat {
        label <- if(!is.null(chosen_qc))chosen_qc$q$group[i] else ask("Group name for the plot", tools::file_path_sans_ext(m$file))
        if (!label %in% labels && !grepl("^[=+@-]|[[:cntrl:]]", label)) break
        cat("  Group names must be unique and cannot start with =, +, @ or -.\n")
      }
      repeat {
        s <- if(!is.null(chosen_qc))chosen_qc$q$exclude[i] else ask(paste0("Channels to exclude from ", label, " (press Enter to keep all)"))
        if(identical(s,"0"))s <- ""
        remove <- if (toupper(s) == "S") 1:32 else parse_ids(s, 32L, m$zero)
        if (!is.null(remove) && (length(remove) < 32 || toupper(s) == "S")) break
        cat("  Use numbers from 1 to 32 or ranges in ascending order. Enter S to skip the group.\n")
      }
      keep <- setdiff(1:32, remove)
      if (length(keep)) labels <- c(labels, label)
      monitors[[i]]$name <- label
      monitors[[i]]$keep <- keep
      cat("  Channels retained ", length(keep), " —  ", collapse_ids(keep), "\n", sep = "")
    }
    active <- Filter(function(m) length(m$keep) > 0L, monitors)
    if (!length(active)) {
      cat("  Keep at least one group. Select the channels again.\n")
      next
    }
    cat("\nStep 5   Confirm the settings and generate results\n")
    cat(sprintf("  Days selected  %d   ·   Lights on %s   ·   Lights off %s   ·   DAMrestcalc 5-minute rule\n",
                nd, clock(on), clock(off)))
    cat(sprintf("  %d minutes per point, %d points per group. Both measures use the same channels. Values are averaged across days for each fly before calculating the group mean and SEM.\n",
                bin, 1440L %/% bin))
    cat("  Selected LD dates  ", paste(dates, collapse = ", "), "\n", sep = "")
    for (m in active) {
      z <- intersect(m$keep, m$zero)
      cat(sprintf("  %s  →  %s   n = %d   Excluded channels  %s\n", m$file, m$name,
                  length(m$keep), collapse_ids(setdiff(1:32, m$keep))))
      if (length(z)) cat("    All-zero channels still included  ", collapse_ids(z), "\n", sep = "")
    }
    bad_days <- numeric()
    if (!is.null(issues)) {
      issues$active_group <- issues$file %in% vapply(active, function(m) m$file, character(1))
      bad_days <- sort(unique(issues$day_no[issues$selected_day & issues$active_group]))
    }
    good <- !(days[chosen] %in% bad_days)
    by_bin <- FALSE
    if (any(!good)) {
      cat("  LD dates with invalid readings in the selected groups  ", paste(dates[!good], collapse=", "), "\n", sep="")
      if (any(good)) {
        cat("  C  Exclude these dates for every group. Number of complete days for both plots and tables — ", sum(good), ".\n", sep="")
        cat("  B  For each bin, use days with valid readings in every group. Daily totals and the 12 measures use only complete days.\n")
      } else {
        cat("  No complete days are shared by all groups. B plots valid bins and leaves gaps elsewhere. Daily totals and the 12 measures will be skipped.\n")
      }
      repeat {
        mode <- toupper(ask("Choose how to handle invalid readings, or enter Q to quit", if (any(good)) "C" else "B"))
        if (mode=="B" || (mode=="C" && any(good))) break
        cat("  Enter one of the options above.\n")
      }
      by_bin <- mode=="B"
      if (by_bin) cat("  Affected bins are excluded for all groups. The days column shows how many days contributed to each point.\n")
      cat("  Days used for full-day statistics ", sum(good), " —  ", paste(dates[good], collapse=", "), "\n", sep="")
    } else if (!is.null(issues)) cat("  All readings are valid for the selected groups and dates. The analysis can proceed.\n")
    ans <- toupper(ask("Press Enter to run the analysis or N to edit group names and channels", "Y"))
    if (ans %in% c("Y", "YES")) break
    chosen_qc <- NULL
    if (!ans %in% c("N", "NO")) cat("  Returning to channel selection.\n")
  }

  # Score rest minute by minute before binning. Each column represents one day for one fly.
  # For each fly, average across days at the same Zeitgeber time (ZT). Then calculate the group
  # mean and SEM across flies.
  opt <- curve_options(ask,config)
  layout <- opt$layout
  sem <- function(x) if (length(x) > 1L) sd(x) / sqrt(length(x)) else NA_real_
  bin_sums <- function(x, width) {
    stopifnot(nrow(x) == nd * 1440L, 1440 %% width == 0)
    matrix(colSums(matrix(x, nrow = width)), nrow = 1440L %/% width)
  }
  across_days <- function(a, partial=FALSE) {
    stopifnot(ncol(a) %% nd == 0L)
    vapply(seq_len(ncol(a) %/% nd), function(j) {
      ii <- (j - 1L) * nd + seq_len(nd)
      v <- rowMeans(a[, ii, drop = FALSE], na.rm=partial)
      v[is.nan(v)] <- NA_real_
      v
    }, numeric(nrow(a)))
  }
  phase_sums <- function(a) {
    bright <- seq_len(light_min %/% bin)
    dark <- (length(bright) + 1L):nrow(a)
    rbind(total = colSums(a), light = colSums(a[bright, , drop = FALSE]),
          dark = colSums(a[dark, , drop = FALSE]))
  }
  summarize_group <- function(m, fit=NULL) {
    ch <- m$keep
    n <- length(ch)
    partial <- !is.null(fit)
    if (!partial) {
      fit <- ld_damrestcalc(m$x[m$rows, ch, drop = FALSE], m$t[m$rows])
      dam <- data.frame(group = m$name, file = m$file, channel = ch, days = nd,
                        fit$metrics, row.names = NULL)
    }
    a <- bin_sums(fit$activity, bin)
    s <- bin_sums(fit$rest, bin)
    ah <- across_days(a, partial)
    sh <- across_days(s, partial)
    stopifnot(all(sh >= 0 & sh <= bin, na.rm=TRUE))
    profile <- function(A, S, width, raw_bins) {
      day_count <- if (partial) rowSums(!is.na(raw_bins[,seq_len(nd),drop=FALSE])) else nd
      z <- (seq_len(nrow(A)) - 1L) * width
      phase <- ifelse(z >= light_min, "D", ifelse(z + width <= light_min, "L", "M"))
      data.frame(group = m$name, n = n, days = day_count, ZT = z/60,
                 clock_start = clock(on + z), phase = phase, bin_min = width,
                 clock_end = clock(on + z + width),
                 activity_counts_bin = rowMeans(A), activity_sem = apply(A, 1, sem),
                 sleep_min_bin = rowMeans(S), sleep_sem = apply(S, 1, sem))
    }
    bins <- profile(ah, sh, bin, a)
    # Compute the legacy hourly means and SEMs directly from the same minute records. SEMs from
    # shorter bins cannot be added.
    hourly <- if (bin == 60L) bins else {
      hourly_counts <- bin_sums(fit$activity, 60L)
      profile(across_days(hourly_counts, partial), across_days(bin_sums(fit$rest, 60L),partial),
              60L, hourly_counts)
    }
    hourly <- hourly[, c("group","n","days","ZT","clock_start","phase",
                         "activity_counts_bin","activity_sem","sleep_min_bin","sleep_sem")]
    names(hourly)[c(7,9)] <- c("activity_counts_h","sleep_min_h")
    # Export each fly’s mean daily profile so the group means, SEMs and differences between
    # channels can be checked by hand.
    individual <- data.frame(group = m$name, file = m$file, channel = rep(ch, each = nrow(bins)),
        days = rep(bins$days,n), bins[rep(seq_len(nrow(bins)), n), c("ZT","clock_start","clock_end","phase","bin_min")],
        activity_counts_bin = as.vector(ah), sleep_min_bin = as.vector(sh), row.names = NULL)
    if (partial) return(list(bins=bins,individual=individual,hourly=hourly))
    totals <- rbind(phase_sums(a), phase_sums(s))
    rownames(totals) <- c("activity_counts", "activity_light", "activity_dark",
                          "sleep_min", "sleep_light", "sleep_dark")
    per_day <- data.frame(group = m$name, channel = rep(ch, each = nd),
                          LD_day = rep(as.character(dates), n), t(totals), row.names = NULL)
    av <- across_days(totals)
    rownames(av) <- rownames(totals)
    per_fly <- data.frame(group = m$name, channel = ch, days = nd, t(av), row.names = NULL)
    # For each channel, cross-check the LD profile, the 12 legacy measures and the daily totals.
    stopifnot(all(abs(per_fly$activity_counts - dam$activity_counts_day) < 1e-8),
              all(abs(per_fly$sleep_min - 60 * dam$rest_h_day) < 1e-8),
              all(abs(colSums(ah) - dam$activity_counts_day) < 1e-8),
              all(abs(colSums(sh) - 60 * dam$rest_h_day) < 1e-8))
    group <- data.frame(group = m$name, n = n, days = nd)
    for (k in rownames(av)) {
      group[[k]] <- mean(av[k, ])
      group[[paste0(k, "_sem")]] <- sem(av[k, ])
    }
    list(bins = bins, individual = individual, hourly = hourly, group = group, per_day = per_day, per_fly = per_fly, dam = dam)
  }
  # Use the same set of days for all groups at each ZT. Check both extremes for missing minutes
  # to see whether adjacent sleep scores are unambiguous.
  # Neither the trial counts (0 or 1) nor any behavioural measures from these checks enter the
  # results.
  legacy_input <- active
  selected_dates <- dates
  curve_results <- NULL
  if (by_bin) {
    trials <- lapply(active, function(m) {
      x <- m$x[m$rows, m$keep, drop=FALSE]
      missing <- is.na(x)
      check <- function(code) {
        a <- x
        a[missing] <- code
        ld_damrestcalc(a, idx)$rest
      }
      rest <- check(1)
      if (any(missing)) rest[missing | rest != check(0)] <- NA
      list(activity=x, rest=rest)
    })
    invalid <- Reduce("|", lapply(trials, function(a) !complete.cases(a$rest, a$activity)))
    if (!any(colSums(matrix(invalid,nrow=bin))==0L))
      stop("No complete bins are available in the selected period. Choose different dates or a shorter bin width.",call.=FALSE)
    curve_results <- lapply(seq_along(active), function(j) {
      fit <- trials[[j]]
      fit$activity[invalid, ] <- NA_real_
      fit$rest[invalid, ] <- NA
      summarize_group(active[[j]], fit)
    })
  }

  # Include a day in the daily summaries only if it is complete for every group. Use the actual
  # dates to split the record at excluded days.
  if (any(!good)) {
    keep_rows <- rep(good,each=1440L)
    dates <- dates[good]
    nd <- length(dates)
    for (i in seq_along(active)) active[[i]]$rows <- active[[i]]$rows[keep_rows]
  }
  results <- if (nd) lapply(active, summarize_group) else list()
  curves <- if (by_bin) curve_results else results
  combine <- function(key, src=results) do.call(rbind, lapply(src, "[[", key))
  bins <- combine("bins", curves)
  hourly <- combine("hourly", curves)
  daily <- combine("group")
  dam <- combine("dam")
  # Give each run its own folder to preserve previous analyses.
  base <- file.path(folder, paste0("LD_DAMrestcalc_", bin, "min_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  out <- base
  counter <- 1L
  while (file.exists(out)) {
    counter <- counter + 1L
    out <- paste0(base, "_", counter)
  }
  if (!dir.create(out, showWarnings = FALSE))
    stop("Could not create a results folder. Copy the original data to a writable folder and try again.", call. = FALSE)
  # Write a UTF-8 BOM so Excel reads Chinese group names correctly. Leave the SEM blank for a
  # single channel.
  save_csv <- function(d, filename) {
    f <- file(file.path(out, filename), "wb")
    on.exit(close(f))
    writeBin(as.raw(c(239, 187, 191)), f)
    txt <- capture.output(write.csv(d, row.names = FALSE, na = ""))
    writeLines(enc2utf8(txt), f, sep = "\r\n", useBytes = TRUE)
  }
  if (nd>0L) {
    save_csv(dam, "LD_DAMrestcalc.csv")
    save_csv(daily, "LD_daily.csv")
    save_csv(combine("per_fly"), "LD_channel_means.csv")
    save_csv(combine("per_day"), "LD_channel_days.csv")
  }
  save_csv(bins, "LD_bins.csv")
  save_csv(combine("individual",curves), "LD_channel_bins.csv")
  save_csv(hourly, "LD_hourly.csv")
  if (!is.null(issues)) {
    report <- issues[,c("file","line","record","time","status","ld_day","bin_start","bin_end",
                        "selected_day","active_group")]
    report$action <- ifelse(!report$selected_day | !report$active_group, "outside selection",
                           if (by_bin) "omit affected bins and skip day for daily metrics" else "omit day")
    save_csv(report,"LD_status.csv")
    cat("  See LD_status.csv for all invalid readings in the files.\n")
  }
  settings <- c(
    "LD 活动与睡眠分析", paste("绘图输出", c("合图","每项单图","合图与单图")[layout]), paste("LD 日（以开灯日期命名）", paste(dates, collapse = ", ")),
    sprintf("开灯 %s，关灯 %s，明期 %d 分钟，暗期 %d 分钟。", clock(on), clock(off),
            light_min, 1440L - light_min),
    sprintf("绘图每段 %d 分钟，每组 %d 个点。分箱为左闭右开，ZT 和 clock_start 是起点，clock_end 不计入该段。", bin, 1440L %/% bin),
    "先对分钟序列判定睡眠，再分箱。分箱不重置状态。所选通道的末尾零值保留，不用于判定死亡。",
    "LD_bins.csv 为活动与睡眠曲线使用的组均值与个体间 SEM，LD_channel_bins.csv 为个体跨天平均曲线。",
    "activity_counts_bin 是每段的活动计数，sleep_min_bin 是每段的睡眠分钟，两项均未换算为小时速率。",
    "LD_hourly.csv 另按整小时重算，用于和旧版核对。若关灯落在小时内，该小时 phase 为 M，绘图请用 LD_bins.csv。",
    "时间戳按该分钟的起点处理。一天包括当日开灯时刻，截止次日开灯之前。第 10 列仅供核对。",
    "计算方式为实验室 DAMrestcalc，按每分钟计数判定。每个完整 LD 日取从开灯开始的 1440 行。",
    "先截取所选时段。连续日之间不中断，非连续日期按连续区间分开计算。每个区间开头设为 R。",
    "在 R 中，计数为零则继续 R。处于 A 时，本分钟及后四分钟计数之和为零即从本分钟起转为 R。",
    "每个区间末尾按旧版补 5 个零辅助判定。边界不足 5 分钟的静止也可能计入休息。补零本身不计时。",
    "LD 睡眠分钟对应旧表的休息小时 × 60。全部活动和睡眠采用同一批分钟，不使用 act2sleep 的偏移分箱。",
    "LD_DAMrestcalc.csv 为每个保留通道一行。前四列为组名、文件、原通道号、天数，其后对应旧表第 1 至 12 项。",
    "1 至 5 项为日均活动计数、日均清醒小时、清醒百分比、日均休息小时、休息百分比。",
    "6 至 9 项为清醒每分钟计数、日均活动段数、平均活动段分钟、每段平均活动计数。",
    "10 至 12 项为最长活动段小时、平均休息段分钟、最长休息段小时。无对应段时最长时长为 0，未定义的均值和比值留空。",
    "非连续日期的段长按全部实际段汇总，不跨缺口合并。日均计数、时长和段数均除以所选总天数。",
    "以通道为单位跨天取平均，再跨通道取均值。SEM 为通道均值的样本标准差除以 n 的平方根。",
    sprintf("图从 ZT%d 开始，CSV 按从 ZT0 开始的顺序保存。n 为保留通道数，n=1 时 SEM 留空。", if (1080 %% bin == 0) 18L else 0L),
    "活动按计数求和，睡眠按分钟求和。light 与 dark 分别为相应明期、暗期的总量。",
    "", "文件与通道选择")
  for (m in monitors) {
    settings <- c(settings, paste0(m$file, "  /  ", m$name, "  /  n = ", length(m$keep)),
                  paste("  保留", collapse_ids(m$keep, "无")),
                  paste("  排除", collapse_ids(setdiff(1:32, m$keep), "无")),
                  paste("  全程为零", collapse_ids(m$zero, "无")),
                  paste("  部分整天为零", collapse_ids(m$partial, "无")))
  }
  if (!is.null(issues)) settings <- c(settings,"","采集状态与有效天数",
    paste("用户选择",paste(selected_dates,collapse=", ")),
    paste("日均总量及 12 项指标使用的共同完整日",if(nd) paste(dates,collapse=", ") else "无，已跳过"),
    if(by_bin) "B 模式。曲线只取同一时间段各组均有有效数据的日期。days 列为实际日数。日均表仅使用整日，勿将曲线加总代替日均。"
    else "C 模式。曲线和日均表都只使用各组共同有效的完整日。",
    "非 1 状态视为缺测，不将其作为静止。LD_status.csv 中列出了异常分钟及其所在分箱。")
  settings <- c(settings,"","Legacy 旧版对照表按所选日期保留原始计数。旧版连续曲线固定为 30 分钟，详见 Legacy/Legacy_readme.txt。")
  writeLines(enc2utf8(settings), file.path(out, "LD_settings.txt"), useBytes = TRUE)
  tryCatch(ld_legacy(legacy_input,selected_dates,light_min,out),error=function(e){
    msg <- paste("Legacy export is incomplete. Do not use the partial tables. ",conditionMessage(e))
    message(msg)
    writeLines(enc2utf8(msg),file.path(out,"Legacy_ERROR.txt"),useBytes=TRUE)
  })

  # Both figure styles use the same summary table at the selected bin width.
  ld_export(bins, out, layout=layout,look=opt$look)
  if (by_bin) cat("  The number of valid days per point ranges from ",min(bins$days)," to ",max(bins$days),
                  ". See the days column in LD_bins.csv.\n",sep="")
  if (nd==0L) {
    cat("  No complete days are shared by all groups. Saved the curves and binned data. Full-day summaries and the 12 measures were skipped.\nResults folder  ",out,"\n")
    return(invisible(list(folder=out,daily=NULL,hourly=hourly,dam=NULL,bins=bins)))
  }
  cat("\nDone. Averaged each fly’s measurements over ",nd," complete days, then averaged across flies within each group.\n",sep="")
  for (i in seq_len(nrow(daily))) {
    cat(sprintf("  %s   n = %d   Activity %.2f counts/day   Sleep %.2f min/day\n",
                daily$group[i], daily$n[i], daily$activity_counts[i], daily$sleep_min[i]))
  }
  cat("\nResults folder  ", out, "\n",
      "  LD uses a black and white bar. LD_reference uses pale yellow and grey shading. Both are available as PNG and PDF.\n",
      if(layout!=1L)"  Separate plots have filenames ending in _activity or _sleep.\n" else "",
      "  LD_DAMrestcalc.csv     12 legacy measures per retained channel, with rest time in hours\n",
      "  LD_daily.csv           Group means and SEMs for the full day and each phase\n",
      "  LD_bins.csv            Mean and SEM at each plotted point (bin width ", bin, " min)\n",
      "  LD_channel_bins.csv    Mean across days for each retained channel and bin\n",
      "  LD_hourly.csv          Hourly data for comparison with earlier results\n",
      "  LD_channel_means.csv   Mean across days for each retained channel\n",
      "  LD_channel_days.csv    Daily light-phase, dark-phase and full-day totals per channel\n",
      "  LD_settings.txt        Analysis settings, dates and channels\n", sep = "")
  invisible(list(folder = out, daily = daily, hourly = hourly, dam = dam, bins = bins))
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
    ld_auto = "0e153b553d684aec57a6686dc0f79bdb",
    ld_normalize = "aee14b0274302b56ddcc4df1997baa00",
    ld_plot = "81ef49feee5993c05de65cc479a0d18b",
    ld_auto = "b8a537b16440fd063199c042a4dd22c2",
    ld_plot = "286c93ebc91f75bc1b573dff2f8711d5",
    ld_export = "6defb0fe0c9b88cd93f14e42d2d90323")
  # Check only the names listed in this script against objects in the current workspace.
  # Compare arguments, function bodies and constants directly. Source paths and byte compilation
  # may differ.
  known <- c(known, c(ld_auto = "3c44cf29abf0598f0b2191d1970fa102", ld_export = "45904eed3faa743d75a6e8385e59484c", 
ld_plot = "bf5d174aca05d4dcc786381371766891"))
  known <- c(known, c(ld_auto = "c877a97692dc375dbafaba51207e9321"))
  known <- c(known, c(ld_auto = "a9c0825836d604fd962298ae766dcb22"))
  known <- c(known, ld_auto = "1b62531250a2a10e41b0d001e35e285e", ld_auto = "9d414507088c5b99fd5178947401c220", ld_auto = "e6b8ff5baf9e5c44ae7e55cca7071ec1")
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
    message("Loaded  ", entry, "()", " 1.8 — Legacy tables included. Select LD_bins.csv to redraw plots.",
            if (length(matched)) paste0("    Old helper objects removed ", length(matched), "") else "")
    invisible(TRUE)
  }
  install(ld, "ld_auto")
  invisible(NULL)
})
