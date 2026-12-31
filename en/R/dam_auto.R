# To reuse group names and exclusions in version 1.8, select the Channel_selection.csv saved by
# actgraph_auto().
# DAM behavioural measures 1.8  |  R 4.1+  |  UTF-8
# For two independent groups, run an F test for each measure and time window. By default, use
# Welch’s t-test if p < 0.05 and Student’s t-test otherwise.
# In RStudio, click Source, then run dam_auto() in the Console. The script leaves the input files
# and other modules untouched.
# Accepts complete Monitor recordings and TXT files already split into lightMonitor and
# darkMonitor records.
# To redraw plots, select a saved Individuals.csv. You can also import legacy resultMonitor*.csv
# files.
# Set font sizes in points and bar width as a percentage of the automatic width. Layout changes
# leave the statistics unchanged.
# To redraw plots in batch mode, replace the example path below with the path to your file.
# dam_auto("D:/result/Data/Individuals.csv", config = list(ids=4, layout=2,
#   x_pt=10, y_pt=10, title_pt=12, star_pt=16, width_pct=100))
# Plotting uses the public APIs of ggplot2, ggprism and patchwork. Statistical tests use R’s
# stats package.
# https://ggplot2.tidyverse.org/  https://csdaw.github.io/ggprism/  https://patchwork.data-imaginist.com/
dam_auto <- local({
options_needed <- c(ggplot2="3.4.0",ggprism="1.0.5",patchwork="1.1.0",openxlsx="4.2.0")
metrics <- data.frame(
  id=1:12,
  key=c("tac","ama","active_pct","amr","rest_pct","wai","nob","mlt","mac","max_active","mean_rest","max_rest"),
  title=c("Total activity","Active time","Active fraction","Sleep time","Sleep fraction",
          "Waking activity index","Active bouts","Mean active bout length","Activity per active bout",
          "Longest active bout","Mean sleep bout length","Longest sleep bout"),
  unit=c("counts","h","%","h","%","counts / active min","bouts","min","counts / bout","h","min","h"),
  name=c("总活动量","清醒时间","清醒占比","睡眠时间","睡眠占比","清醒活动指数","活动段次数",
         "平均活动段时长","每活动段平均计数","最长活动段","平均睡眠段时长","最长睡眠段"),
  rule=c("总计数 / 天数","清醒分钟 / 60 / 天数","清醒时间占分析时长的百分比","睡眠分钟 / 60 / 天数",
    "睡眠时间占分析时长的百分比","总计数 / 清醒分钟","活动段数 / 天数","所有活动段的平均分钟数",
    "计数大于 0 的活动段平均计数","所有活动段中最长一段的小时数","所有睡眠段的平均分钟数","所有睡眠段中最长一段的小时数"),
  legacy=c("Total Activity","amount of Time active","%of time active","amount of time resting",
    "%of time resting","waking activeity index","Number of activity-rest bouts",
    "Mean length of time of one activity period","Mean activity during one activity period",
    "Maximum time of one activity period","Mean length of time of one resting period",
    "Maximum time of one resting period"), stringsAsFactors=FALSE)
old7 <- c(1L,2L,4L,6L,7L,8L,9L)
bind <- function(x) {
  x <- Filter(function(a)!is.null(a) && NROW(a)>0,x)
  if(!length(x)) return(NULL)
  ans <- do.call(rbind,unname(x))
  rownames(ans) <- NULL
  ans
}
csv_in <- function(f) read.csv(f,fileEncoding="UTF-8-BOM",check.names=FALSE,
                                  stringsAsFactors=FALSE,na.strings=c("","NA","NaN"),colClasses="character")
clean_ids <- function(s,n=32L) {
  if(length(s)!=1 || is.na(s))return(NA_integer_)
  if(s %in% c("","0"))return(integer())
  v <- ct_delete(gsub("。",",",s,fixed=TRUE))
  if(anyNA(v) || any(v>n))return(NA_integer_)
  sort(v)
}
keep_ids <- function(s) {
  d <- clean_ids(s)
  if(anyNA(d) || length(d)>=32)ct_stop("删除名单应为 1–32，至少保留一个通道。")
  setdiff(1:32,d)
}
as_settings <- function(x) data.frame(item=names(x),value=unname(as.character(x)))

# Recognise split files by the lab’s naming convention. Apply the usual continuity checks to all
# other Monitor files.
input_phase <- function(path) {
  x <- tolower(basename(path))
  ifelse(grepl("^lightmonitor[0-9]+.*\\.txt$",x),"light",
         ifelse(grepl("^darkmonitor[0-9]+.*\\.txt$",x),"dark","full"))
}
ct_batch <- function(path) {
  pattern <- "^(light|dark)?monitor[0-9]+.*\\.txt$"
  if(!grepl(pattern,tolower(basename(path))))return(path)
  f <- list.files(dirname(path),pattern=pattern,ignore.case=TRUE,full.names=TRUE)
  key <- function(x)sub("monitor[0-9]+","monitor",tolower(basename(x)))
  f <- f[key(f)==key(path)]
  f[order(as.numeric(sub("^(light|dark)?monitor([0-9]+).*","\\2",tolower(basename(f)))))]
}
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
    if (!length(lines)) fail("文件为空。")
    if (any(lengths(strsplit(lines, "\t", fixed = TRUE)) != 42L))
      fail("需要 42 列制表符分隔的数据，前 10 列为记录信息，之后为 32 个通道。")
    d <- read.delim(text = lines, header = FALSE, quote = "", comment.char = "",
                    colClasses = "character", strip.white = TRUE, na.strings = c("", "NA"))
    # Column 4 gives the monitor status. Only code 1 indicates a successful read (DAMSystem3
    # manual, pp. 6–7).
    status <- d[[4]]
    status[is.na(status)] <- "(missing)"
    valid <- status=="1"
    if (anyNA(d[, 2:3]) || any(!tolower(d[[8]][valid]) %in% "ct"))
      fail("日期、时间缺失或有效记录不属于 Ct 活动计数格式。")
    if (any(!grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:00$", d[[3]])))
      fail("需要分钟级时间，例如 08:00:00。")
    dates <- parse_dates(d[[2]])
    if (anyNA(dates)) fail("日期格式无法识别。示例为 23 Nov 26。")
    # Use integer minutes to avoid shifts due to local time zones or daylight saving time.
    mins <- as.numeric(dates) * 1440 + 60 * as.numeric(sub(":.*", "", d[[3]])) +
      as.numeric(sub("^[0-9]+:([0-9]+):00$", "\\1", d[[3]]))
    step <- diff(mins)
    if (any(step <= 0)) fail("时间戳重复或倒序，请核对原始记录。")
    phase <- input_phase(path)
    if(phase=="full"){
      if(!length(step) || any(step!=1))
        fail("需要连续的一分钟数据。已拆分的 12 小时文件请保留 lightMonitor 或 darkMonitor 前缀。")
    } else {
      # Each segment spans 720 consecutive minutes. Successive segments start 1,440 minutes
      # apart. Dark periods may cross midnight.
      i <- seq_along(mins)-1L
      expected <- mins[1] + (i %/% 720L)*1440L + i %% 720L
      wrong <- which(mins!=expected)
      if(length(wrong)){
        j <- wrong[1L]
        fail(sprintf("第 %d 行时间不符，预期 %s，实际 %s。拆分文件只能在每满 720 分钟后跳过 12 小时。请检查缺行或改用完整 Monitor TXT。",
                     line_no[j],ct_fmt(expected[j]),ct_fmt(mins[j])))
      }
      if(length(mins) %% 720L != 0L)
        fail(sprintf("最后一个半天只有 %d 行。每段须有 720 个连续分钟，请核对文件。",length(mins) %% 720L))
    }
    raw <- as.matrix(d[, 11:42])
    x <- matrix(suppressWarnings(as.numeric(raw)), ncol = 32L)
    invalid_count <- !is.finite(x) | x < 0 | x != floor(x)
    bad <- which(valid & invalid_count, arr.ind = TRUE)
    if (nrow(bad)) fail(sprintf("第 %d 条记录、通道 %d 计数缺失或异常。请核对，不会自动补零。",
                                bad[1, 1], bad[1, 2]))
    # Legacy exports retain the original counts regardless of monitor status. Leave invalid or
    # nonnumeric counts missing.
    if(any(invalid_count)) x[invalid_count] <- NA_real_
    original <- x
    if(any(!valid)) x[!valid,] <- NA_real_
    list(file = basename(path), phase = phase, t = mins, x = x, light = d[[10]], date = d[[2]], clock = d[[3]],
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
    ct_stop("请输入 24 小时制时间，例如 08:00。")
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
  cat("第 4 列有 ",nrow(report)," 条无效记录，涉及 ",length(unique(report$time))," 个不同的分钟。\n",sep="")
  for(i in seq_len(min(nrow(report),6))) {
    d <- report[i,]
    cat("  ",d$file,"  第 ",d$line," 行  ",d$time,"  状态 ",d$status,
        if(!is.null(d$bin_start)) paste0("  所在时段 ",d$bin_start," 至 ",d$bin_end),"\n",sep="")
  }
  if(nrow(report)>6) cat("仅显示前 6 条。\n")
  if("50" %in% report$status) cat("状态 50 表示与供电接口失去连接，该分钟没有有效读数。\n")
}
ct_quiet <- function(x) {
  which(colSums(!is.na(x))>0 & colSums(x,na.rm=TRUE)==0)
}
ct_check <- function(z) {
  if(!length(z)) ct_stop("未找到 Monitor 文件。")
  if(any(!vapply(z,function(d) identical(d$t,z[[1]]$t),logical(1))))
    ct_stop("各组起止时间不完全一致，请先选取相同时间段。")
}
ct_days <- function(z,on) {
  ct_check(z)
  t <- z[[1]]$t
  first <- which(t%%1440==ct_clock(on))[1]
  if(is.na(first) || length(t)-first+1<1440) ct_stop("按此起点无法截取完整的 24 小时。")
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

# Score each uninterrupted stretch once. Use 1,440 minutes per full day and 720 per half day.
# In legacy mode, reproduce LDseparate_aquibin and DAMrestcalcHd by joining like phases across
# days before scoring sleep.
# In split mode, retain each minute’s state and split bouts at light transitions. Always keep the
# two sides of an excluded day separate.
calc12 <- function(x, blocks, half, method) {
  width <- if(half==0L) 1440L else 720L
  presplit <- identical(method,"presplit")
  if(presplit && half==0L)ct_stop("拆分文件不能计算全天指标。")
  nday <- sum(lengths(blocks))/(if(presplit)720L else 1440L)
  stopifnot(nday>0,nday==floor(nday))
  parts <- list()
  for(ii in blocks){
    a <- x[ii,,drop=FALSE]
    if(any(!is.finite(a)))ct_stop("所选记录含无法读取的计数，请改用共同完整日。")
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

plan_days <- function(z,on,ld,days,policy) {
  presplit <- z[[1]]$phase!="full"
  width <- if(presplit)720L else 1440L
  span <- if(presplit)list(start=1L,days=length(z[[1]]$t)%/%720L) else ct_days(z,on)
  if(length(ld)!=1 || !ld %in% 0:span$days || !length(days) || any(!days %in% seq_len(span$days)))
    ct_stop("天数或 LD 长度超出完整记录。")
  days <- sort(unique(days))
  starts <- span$start+(days-1L)*width
  rows <- lapply(starts,function(s)s-1L+seq_len(width))
  issues <- ct_issues(z,unlist(rows))
  bad <- vapply(rows,function(v)any(vapply(z,function(x)any(x$status[v]!="1"),logical(1))),logical(1))
  use <- if(policy=="raw") rep(TRUE,length(days)) else !bad
  table <- data.frame(day=days,start=ct_fmt(z[[1]]$t[starts]),regime=ifelse(days<=ld,"LD","DD"),
                      abnormal=bad,included=use)
  if(presplit){
    table$phase <- z[[1]]$phase
    table$last_minute <- ct_fmt(z[[1]]$t[starts+719L])
  }
  plans <- list()
  for(l in unique(table$regime[use])){
    k <- which(use & table$regime==l)
    chunks <- split(k,cumsum(c(TRUE,diff(days[k])!=1)))
    plans[[l]] <- list(blocks=lapply(chunks,function(b)unlist(rows[b],use.names=FALSE)),days=days[k])
  }
  list(plans=plans,dates=table,issues=issues,rows=unlist(rows[use],use.names=FALSE))
}

# For legacy result*.csv files, verify the order of all 12 measures and the channel layout before
# importing.
read_legacy <- function(f) {
  d <- csv_in(f)
  norm <- function(x)tolower(gsub("[^a-zA-Z0-9]","",gsub("activeity","activity",x,ignore.case=TRUE)))
  if(nrow(d)!=12L || ncol(d)!=33L || !identical(norm(d[[1]]),norm(metrics$legacy)))
    ct_stop(basename(f)," 不是原版 DAMrestcalc 或 DAMrestcalcHd 的 12 行 × 32 通道结果。")
  raw <- as.matrix(d[,-1,drop=FALSE])
  x <- matrix(suppressWarnings(as.numeric(raw)),12L,32L)
  if(any(is.na(x)&!is.na(raw)) || any(is.infinite(x)))ct_stop("旧表含非数字或无穷值。")
  x <- t(x)
  colnames(x) <- metrics$key
  x
}
import_batch <- function(path){
  pattern <- "^result(light|dark)?monitor[0-9]+.*\\.csv$"
  suffix <- function(x)sub("monitor[0-9]+","monitor",tolower(basename(x)))
  f <- list.files(dirname(path),pattern=pattern,ignore.case=TRUE,full.names=TRUE)
  f <- f[suffix(f)==suffix(path)]
  if(!length(f))return(path)
  f[order(as.numeric(sub("^.*monitor([0-9]+).*","\\1",tolower(basename(f)))))]
}
# Each file represents one group. Calculate all 32 channels first, then apply the exclusions for
# that file before group analysis.
derive <- function(files,source,sets,groups,exclude) {
  if(length(groups)!=length(files)||length(exclude)!=length(files)||anyNA(groups)||
     anyDuplicated(groups)||any(!nzchar(trimws(groups))))ct_stop("每个文件需一个不同的非空组名和一份删除名单。")
  keep <- lapply(exclude,keep_ids)
  info <- data.frame(group=groups,file=basename(files),n=lengths(keep),
             excluded=vapply(keep,function(k)paste(setdiff(1:32,k),collapse=","),character(1)),
             kept=vapply(keep,paste,collapse=",",character(1)))
  all <- details <- list()
  for(task in sets){
    for(j in seq_along(groups)){
      if(!is.null(task$blocks)) a <- calc12(source[[j]]$original,task$blocks,task$half,task$method)
      else a <- source[[j]]
      ix <- keep[[j]]
      all[[length(all)+1L]] <- data.frame(section=task$name,group=groups[j],file=basename(files[j]),
                      channel=ix,days=task$n,a[ix,,drop=FALSE],check.names=FALSE)
      if(!is.null(task$blocks)){
        old <- as.data.frame(t(a))
        rownames(old) <- metrics$legacy
        names(old) <- paste0("V",1:32)
        stem <- tools::file_path_sans_ext(basename(files[j]))
        tag <- if(task$method=="presplit")"" else c("","light","dark")[task$half+1L]
        details[[file.path(task$name,paste0("result",tag,stem,".csv"))]] <- old
      }
    }
  }
  list(individual=bind(all),channels=info,detail=details)
}
make_tasks <- function(plan,part,method) {
  tasks <- list()
  for(s in names(plan$plans)) {
    p <- plan$plans[[s]]
    for(h in part) {
      label <- if(s=="LD") c("24h","Light","Dark") else c("24h","Subjective_day","Subjective_night")
      tasks[[length(tasks)+1L]] <- list(name=paste(s,label[h+1L],sep="_"),
              n=length(p$days),blocks=p$blocks,half=h,method=method)
    }
  }
  tasks
}
# To redraw, read the saved values for each fly, rerun the statistical tests and write the
# results to a new folder.
read_individual <- function(path){
  x <- csv_in(path)
  if(!identical(names(x),c("section","group","file","channel","days",metrics$key)) ||
     !nrow(x) || anyNA(x[,1:4]) || anyDuplicated(x[,1:4]))ct_stop("请使用本工具导出的 Individuals.csv。")
  for(k in names(x)[4:ncol(x)]){
    v <- suppressWarnings(as.numeric(x[[k]]))
    if(any(!is.finite(v)&!is.na(x[[k]])))ct_stop("个体表中存在非数字。")
    x[[k]] <- v
  }
  if(!all(x$channel %in% 1:32)||anyDuplicated(x[c("section","group","channel")])||
     !all(grepl("^[A-Za-z0-9_]+$",x$section)))ct_stop("个体表的通道或时段有误。")
  groups <- unique(x$group)
  if(any(vapply(unique(x$section),function(sec)!setequal(groups,x$group[x$section==sec]),logical(1))))
    ct_stop("各时段组别不一致。")
  first <- x[x$section==x$section[1],]
  info <- bind(lapply(groups,function(g) {
    k<-first[first$group==g,]
    data.frame(group=g,file=k$file[1],n=nrow(k),excluded=paste(setdiff(1:32,k$channel),collapse=","),
                kept=paste(k$channel,collapse=","))
  }))
  list(individual=x,channels=info,detail=list())
}

# Run this two-sided test for independent groups once per measure and time window.
# The default follows the lab’s Excel F.TEST and T.TEST workflow. Paired and repeated-measures
# designs require a different model.
dam_t_method <- function(f_p) {
  if(length(f_p)!=1L || !is.finite(f_p) || f_p<0 || f_p>1)
    stop("F-test p value is undefined.",call.=FALSE)
  if(f_p < 0.05) "welch" else "student"
}
dam_two_group <- function(a,b,mode=c("auto","welch","student")) {
  mode <- match.arg(mode)
  a <- a[is.finite(a)]
  b <- b[is.finite(b)]
  ans <- data.frame(mode=mode,variance_A=stats::var(a),variance_B=stats::var(b),
    F=NA_real_,F_df1=NA_real_,F_df2=NA_real_,F_p=NA_real_,method="Not tested",
    t=NA_real_,df=NA_real_,p=NA_real_,lower95=NA_real_,upper95=NA_real_,
    note="",stringsAsFactors=FALSE)
  failed <- function(msg){
    ans$note <- msg
    ans
  }
  if(min(length(a),length(b))<2L)return(failed("Fewer than 2 finite values in a group"))
  v <- c(ans$variance_A,ans$variance_B)
  if(!all(is.finite(v)))return(failed("Non-finite sample variance"))
  if(all(v==0))return(failed("Both groups have zero variance"))
  if(mode=="auto"){
    # As in Excel’s F.TEST, the variance test is undefined if either group has zero variance.
    if(any(v==0))return(failed("F-test undefined: zero variance in one group"))
    ft <- tryCatch(stats::var.test(a,b,ratio=1,alternative="two.sided"),error=identity)
    if(inherits(ft,"error"))return(failed(conditionMessage(ft)))
    ans$F <- unname(ft$statistic)
    ans$F_df1 <- unname(ft$parameter[1L])
    ans$F_df2 <- unname(ft$parameter[2L])
    ans$F_p <- ft$p.value
    if(!is.finite(ans$F_p) || !is.finite(ans$F))return(failed("Undefined F-test result"))
    mode <- dam_t_method(ans$F_p)
  }
  # Keep the B − A convention for both the mean difference and t. For F, divide the variance of A
  # by the variance of B.
  tt <- tryCatch(stats::t.test(b,a,paired=FALSE,var.equal=(mode=="student"),
                               alternative="two.sided",conf.level=.95),error=identity)
  if(inherits(tt,"error"))return(failed(conditionMessage(tt)))
  if(!all(is.finite(c(tt$statistic,tt$parameter,tt$p.value,tt$conf.int))))
    return(failed("Undefined t-test result"))
  ans$method <- if(mode=="student")"Student t" else "Welch t"
  ans$t <- unname(tt$statistic)
  ans$df <- unname(tt$parameter)
  ans$p <- tt$p.value
  ans$lower95 <- tt$conf.int[1L]
  ans$upper95 <- tt$conf.int[2L]
  ans
}

# Treat each channel as one observation. Test each measure separately within each time window.
sig_star <- function(p) ifelse(is.na(p),"",ifelse(p<.001,"***",ifelse(p<.01,"**",
                         ifelse(p<.05,"*",ifelse(p<.1,".","ns")))))
stats_one <- function(d,key,groups,ttest="auto"){
  xs <- lapply(groups,function(g)d[[key]][d$group==g & is.finite(d[[key]])])
  n <- lengths(xs)
  k <- length(groups)
  m <- vapply(xs,function(x)if(length(x))mean(x) else NA_real_,numeric(1))
  sd <- vapply(xs,stats::sd,numeric(1))
  tag <- data.frame(section=d$section[1],metric=key)
  desc <- data.frame(section=d$section[1],metric=key,group=groups,n=n,mean=m,SD=sd,SEM=sd/sqrt(n),
                     excluded_NA=vapply(groups,function(g)sum(d$group==g),integer(1))-n,row.names=NULL)
  if(k==2L){
    z <- dam_two_group(xs[[1L]],xs[[2L]],ttest)
    z$significance <- sig_star(z$p)
    audit <- z[c("mode","variance_A","variance_B","F","F_df1","F_df2","F_p")]
    # Retain the statistic and df1 columns in Overall. Report t and df explicitly in Comparisons
    # for cross-checking.
    who <- data.frame(A=groups[1],B=groups[2],n_A=n[1],n_B=n[2])
    test <- data.frame(tag,who,audit,method=z$method,statistic=z$t,df1=z$df,df2=NA_real_,
                       p=z$p,significance=z$significance,note=z$note)
    pair <- data.frame(tag,who,audit,method=z$method,t=z$t,df=z$df,
                       diff_B_minus_A=m[2]-m[1],lower95=z$lower95,upper95=z$upper95,
                       p=z$p,p_adj=NA_real_,significance=z$significance,note=z$note)
    return(list(summary=desc,test=test,pairs=pair))
  }
  method <- if(k>2L)"One-way ANOVA" else "Descriptive"
  test <- data.frame(tag,method=method,statistic=NA_real_,df1=NA_real_,df2=NA_real_,
                     p=NA_real_,significance="",note="",stringsAsFactors=FALSE)
  pair <- NULL
  if(k>=2L) {
    xy <- t(utils::combn(seq_len(k),2))
    pair <- data.frame(section=d$section[1],metric=key,method=if(k>2L)"Tukey HSD" else method,
             A=groups[xy[,1]], B=groups[xy[,2]],n_A=n[xy[,1]],n_B=n[xy[,2]],diff_B_minus_A=m[xy[,2]]-m[xy[,1]],
             lower95=NA_real_,upper95=NA_real_,p=NA_real_,p_adj=NA_real_,significance="",note="",
             stringsAsFactors=FALSE)
  }
  skipped <- function(msg){
    test$note <- msg
    if(!is.null(pair))pair$note <- msg
    list(summary=desc,test=test,pairs=pair)
  }
  if(k==1L)return(skipped("Only one group"))
  if(any(n<2L))return(skipped("Fewer than 2 finite values in a group"))
  if(all(sd==0))return(skipped("All within-group variances are zero"))
  run <- tryCatch({
      # Use numeric group codes so hyphens in group names do not interfere with Tukey contrast
      # labels.
      id <- sprintf("G%04d",seq_len(k))
      td <- data.frame(value=unlist(xs,use.names=FALSE),group=factor(rep(id,n),levels=id))
      model <- stats::aov(value~group,data=td)
      tab <- summary(model)[[1L]]
      test$statistic <- tab[["F value"]][1]
      test$df1 <- tab[["Df"]][1]
      test$df2 <- tab[["Df"]][2]
      test$p <- tab[["Pr(>F)"]][1]
      post <- stats::TukeyHSD(model,"group",conf.level=.95)$group
      keys <- paste(id[xy[,2]],id[xy[,1]],sep="-")
      tk <- post[keys,,drop=FALSE]
      stopifnot(isTRUE(all.equal(unname(tk[,"diff"]),pair$diff_B_minus_A,tolerance=1e-8)))
      pair$lower95 <- tk[,"lwr"]
      pair$upper95 <- tk[,"upr"]
      pair$p_adj <- tk[,"p adj"]
    probabilities <- pair$p_adj
    if(!all(is.finite(c(probabilities,test$p))))ct_stop("Undefined p value")
    test$significance <- sig_star(test$p)
    pair$significance <- sig_star(probabilities)
    list(summary=desc,test=test,pairs=pair)
  },error=function(err)skipped(conditionMessage(err)))
  run
}
summarise_all <- function(fit,ttest="auto"){
  records <- list()
  for(s in unique(fit$individual$section)){
    d <- fit$individual[fit$individual$section==s,,drop=FALSE]
    for(key in metrics$key)records[[length(records)+1L]] <- stats_one(d,key,fit$channels$group,ttest)
  }
  for(nm in c("summary","test","pairs"))fit[[nm]] <- bind(lapply(records,"[[",nm))
  fit
}

# Read significance labels from the comparison table. Plotting never reruns a test.
# https://csdaw.github.io/ggprism/reference/add_pvalue.html
designs <- c("Bar + points","Points","Bar","Box + points","Violin + points")
# Put the measure and its units on the y-axis and the time window in the filename. Omit the plot
# title and test name.
metric_axis <- function(j,s) {
  unit <- metrics$unit[j]
  if(j %in% c(1,2,4,7))unit <- paste0(unit,if(grepl("24h",s))" / day" else " / 12 h")
  # Break long axis labels before the units so they fit in a multi-panel figure.
  paste0(metrics$title[j], if(j %in% c(6L,9L))"\n(" else " (", unit, ")")
}
palette_for <- function(k,colours=NULL) {
  basic <- c("#0072B2","#D55E00","#009376","#B94E8D","#6754A5","#B97E09","#283C4D","#419EA9")
  if(!is.null(colours)){
    if(length(colours)<k)ct_stop("配色数量小于组数。")
    grDevices::col2rgb(colours)
    return(unname(colours[seq_len(k)]))
  }
  if(k<=length(basic))basic[seq_len(k)] else grDevices::hcl.colors(k,"Dark 3")
}
annotations <- function(fit,s,key,opt){
  a <- fit$pairs
  if(is.null(a) || opt$sig==4L)return(NULL)
  a <- a[a$section==s & a$metric==key & a$note=="",,drop=FALSE]
  if(!nrow(a))return(NULL)
  a$pv <- ifelse(is.finite(a$p_adj),a$p_adj,a$p)
  if(opt$scope==2L)a <- a[a$A==fit$channels$group[1],,drop=FALSE]
  if(opt$sig==2L)a <- a[a$significance!="ns",,drop=FALSE]
  if(opt$sig==3L)a <- a[a$pv<.05,,drop=FALSE]
  if(!nrow(a))return(NULL)
  a$label <- if(opt$numbers) ifelse(a$pv<.0001,"p < 0.0001",
                                    paste0("p = ",formatC(a$pv,format="f",digits=4))) else a$significance
  a$group1 <- match(a$A,fit$channels$group)
  a$group2 <- match(a$B,fit$channels$group)
  a <- a[order(a$group2-a$group1,a$group1),]
  # Place non-overlapping brackets at the same height and stack wider comparisons above them.
  a$level <- integer(nrow(a))
  heights <- integer(nrow(fit$channels))
  for(i in seq_len(nrow(a))){
    span <- a$group1[i]:a$group2[i]
    a$level[i] <- max(heights[span])+1L
    heights[span] <- a$level[i]
  }
  a
}
# Font sizes are in points. Convert to millimetres for the label.size argument of
# ggprism::add_pvalue().
figure_options <- function(opt){
  standard <- list(x_pt=9,y_pt=9,title_pt=10.5,star_pt=12,p_pt=8.5,width_pct=100)
  for(key in names(standard))if(is.null(opt[[key]]))opt[[key]] <- standard[[key]]
  opt
}
# In the reference figure, a bar spans 0.61 / 4.12 of the panel width. Keep this proportion for
# fewer than four groups.
# For two groups, move the bars slightly towards the centre. For five or more, scale the width to
# the spacing between groups.
horizontal_layout <- function(k,pct=100){
  span <- if(k<4L)c(2.25,2.65,3.36)[k] else k+.12
  list(limits=(k+1)/2+c(-.5,.5)*span,ratio=min(1,span/4.12)*pct/100)
}
time_cap <- function(j,s){
  if(!j %in% c(2L,4L))return(NULL)
  if(grepl("24h",s))return(24)
  if(grepl("_(Light|Dark|Half|Subjective_day|Subjective_night)$",s))return(12)
  NULL
}
# Set the y-axis range from the measure, individual values and error bars. Reserve separate space
# above it for comparison brackets.
metric_ticks <- function(j,s,vals,style){
  cap <- if(j %in% c(3L,5L))100 else time_cap(j,s)
  lo <- min(vals)
  hi <- max(vals)
  if(!is.null(cap)){
    if(lo>=-1e-7 && hi<=cap+1e-7)
      return(if(cap==100)seq(0,100,20) else seq(0,cap,length.out=7L))
    warning(s," / ",metrics$key[j]," 有值超出理论范围。保留原值并自动扩展纵轴，请检查原始表格。",call.=FALSE)
  }
  # For measures without a fixed maximum, such as counts or bout duration, round up to the next
  # tick.
  if(lo==0 && hi==0)return(seq(0,1,.2))
  bottom <- if(style %in% c(1L,3L) || lo<0)min(0,lo) else
    max(0,lo-max(.15*(hi-lo),.04*hi))
  if(bottom>=hi)bottom <- hi-max(1,abs(hi)*.1)
  upper <- hi+.05*(hi-bottom)
  ticks <- pretty(c(bottom,upper),n=5L)
  if(bottom>=0)ticks <- ticks[ticks>=0]
  ticks
}
tilted_names <- function(groups){
  length(groups)>5L || max(nchar(groups,type="width"))>if(length(groups)<=2L)15 else 10
}
draw_metric <- function(fit,s,j,opt){
  opt <- figure_options(opt)
  groups <- fit$channels$group
  k <- length(groups)
  horizontal <- horizontal_layout(k,opt$width_pct)
  r <- horizontal$ratio
  cols <- palette_for(k,opt$colours)
  key <- metrics$key[j]
  x <- fit$individual[fit$individual$section==s,,drop=FALSE]
  d <- data.frame(x=match(x$group,groups),g=factor(x$group,levels=groups),y=x[[key]])
  d <- d[is.finite(d$y),,drop=FALSE]
  m <- fit$summary[fit$summary$section==s & fit$summary$metric==key,,drop=FALSE]
  m$x <- match(m$group,groups)
  m$g <- factor(m$group,levels=groups)
  labels <- paste0(groups,"\n(n = ",m$n[match(groups,m$group)],")")
  m <- m[m$n>0,,drop=FALSE]
  a <- annotations(fit,s,key,opt)
  level <- if(is.null(a))0L else max(a$level)
  style <- opt$style
  # Use a fixed seed for horizontal jitter. The y-coordinate always shows the measured value.
  jitter <- ggplot2::position_jitter(width=.158*r,height=0,seed=813L)
  p <- ggplot2::ggplot()
  if(style %in% c(1,3))p <- p+ggplot2::geom_col(data=m,
    ggplot2::aes(x=x,y=mean,colour=g,fill=g),width=.61*r,alpha=if(style==3).73 else .22,
    linewidth=.65,show.legend=FALSE)
  if(style==5L){
    ok <- m$x[is.finite(m$SD)&m$SD>0]
    v <- d[d$x %in% ok,,drop=FALSE]
    if(nrow(v))p <- p+ggplot2::geom_violin(data=v,ggplot2::aes(x=x,y=y,group=g,fill=g,colour=g),
                      trim=TRUE,scale="width",width=min(.96,.83*r),alpha=.22,linewidth=.5,show.legend=FALSE)
  }
  if(style %in% c(4,5) && nrow(d))p <- p+ggplot2::geom_boxplot(data=d,
    ggplot2::aes(x=x,y=y,group=g,fill=g,colour=g),outlier.shape=NA,
    width=r*(if(style==5).21 else .55),alpha=.24,linewidth=.55,show.legend=FALSE)
  if(style!=3L && nrow(d))p <- p+ggplot2::geom_point(data=d,ggplot2::aes(x=x,y=y,fill=g),
    shape=21,size=1.85,stroke=.19,colour="#182430",alpha=.79,position=jitter,show.legend=FALSE)
  if(style<=3L && nrow(m)){
    p <- p+ggplot2::geom_errorbar(data=m[is.finite(m$SEM),,drop=FALSE],
      ggplot2::aes(x=x,ymin=mean-SEM,ymax=mean+SEM),colour="#17232B",width=.24*r,linewidth=.51)
    if(style==2L)p <- p+ggplot2::geom_segment(data=m,
      ggplot2::aes(x=x-.225*r,xend=x+.225*r,y=mean,yend=mean),colour="#17232B",linewidth=.83)
  }
  vals <- c(d$y,m$mean,if(style<=3L)c(m$mean-m$SEM,m$mean+m$SEM))
  vals <- vals[is.finite(vals)]
  if(!length(vals))vals <- 0
  breaks <- metric_ticks(j,s,vals,style)
  y0 <- min(breaks)
  cap <- max(breaks)
  top <- max(vals)
  span <- cap-y0
  ymax <- cap
  if(level>0){
    mark_pt <- if(opt$numbers)opt$p_pt else opt$star_pt
    space <- max(1,mark_pt/(if(opt$numbers)9 else 12))
    # Allow brackets above the top tick without extending the y-axis.
    a$y.position <- top+span*(.085+.106*space*(a$level-1))
    ymax <- max(ymax,max(a$y.position)+span*.115*space)
    p <- p+ggprism::add_pvalue(data=a,label="label",xmin="group1",xmax="group2",
           y.position="y.position",tip.length=.018,bracket.size=.37,
           label.size=mark_pt/(72.27/25.4),colour="#18232B",inherit.aes=FALSE)
  }
  if(!nrow(d))p <- p+ggplot2::annotate("text",x=(k+1)/2,y=(y0+ymax)/2,label="No valid values",size=3.3)
  axis_guide <- "axis"
  legacy_axis <- FALSE
  if("cap" %in% names(formals(ggplot2::guide_axis))){
    axis_guide <- ggplot2::guide_axis(cap="upper")
  }else legacy_axis <- ymax>cap
  # Centre the y-axis label along the visible part of the axis.
  axis_centre <- max(.04,.5-.76*(ymax-cap)/(ymax-y0))
  angle <- if(tilted_names(groups))32 else 0
  p <- p+ggplot2::scale_colour_manual(values=cols,limits=groups,guide="none")+
    ggplot2::scale_fill_manual(values=cols,limits=groups,guide="none")+
    ggplot2::scale_x_continuous(breaks=seq_len(k),labels=labels,limits=horizontal$limits,expand=c(0,0))+
    ggplot2::scale_y_continuous(breaks=breaks,expand=c(0,0),guide=axis_guide)+
    ggplot2::coord_cartesian(ylim=c(y0,ymax),clip="off")+
    ggplot2::labs(x=NULL,y=metric_axis(j,s))+
    ggprism::theme_prism(base_size=11,base_fontface="plain",base_line_size=.5,base_family="sans")+
    ggplot2::theme(plot.title=ggplot2::element_blank(),plot.subtitle=ggplot2::element_blank(),
       plot.tag=ggplot2::element_blank(),
       axis.text.x=ggplot2::element_text(size=opt$x_pt,angle=angle,hjust=if(angle)1 else .5,vjust=if(angle)1 else .95,
                 lineheight=.98,margin=ggplot2::margin(t=5)),
       axis.text.y=ggplot2::element_text(size=opt$y_pt),axis.title.y=ggplot2::element_text(size=opt$title_pt,hjust=axis_centre,lineheight=1.02,margin=ggplot2::margin(r=7)),
       axis.ticks.length=grid::unit(3,"pt"),plot.margin=ggplot2::margin(10,12,8,10),
       legend.position="none",plot.background=ggplot2::element_rect(fill="white",colour=NA))
  # ggplot2 3.4 lacks the cap argument to guide_axis(). Draw a matching axis line manually when
  # needed.
  if(legacy_axis)p <- p+ggplot2::theme(axis.line.y=ggplot2::element_blank())+
    ggplot2::annotate("segment",x=horizontal$limits[1],xend=horizontal$limits[1],
                      y=y0,yend=cap,linewidth=.5,colour="black")
  attr(p,"levels_used") <- level
  p
}
plot_page <- function(fit,s,ids,opt){
  opt <- figure_options(opt)
  pp <- lapply(ids,function(j)draw_metric(fit,s,j,opt))
  k <- nrow(fit$channels)
  ncol <- if(k>5L)min(2L,length(pp)) else if(length(pp)==4L)2L else min(3L,length(pp))
  nrow <- ceiling(length(pp)/ncol)
  nh <- max(vapply(pp,function(p)attr(p,"levels_used"),numeric(1)))
  chars <- max(nchar(fit$channels$group,type="width"))
  text_scale <- max(1,opt$x_pt/9,opt$y_pt/9,opt$title_pt/10.5)
  mark_scale <- max(1,if(opt$numbers)opt$p_pt/9 else opt$star_pt/12)
  width <- max(4.25,.89*k+.6, .085*chars*k+.5, .073*max(9,chars)*k*opt$x_pt/9+.85)
  height <- 3.32+(.24*mark_scale)*nh+2.35*(text_scale-1)+
            if(tilted_names(fit$channels$group)) .63*opt$x_pt/9 else 0
  fig <- patchwork::wrap_plots(pp,ncol=ncol)
  single <- length(ids)==1L
  list(plot=fig,w=max(if(single)5.4 else 0,width*ncol),
       h=(height+if(single).46 else .16)*nrow)
}

# Write each run to a new folder to preserve the original TXT files and earlier results.
new_dir <- function(parent) {
  stem <- file.path(parent,paste0("DAM_metrics_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  f <- stem
  i <- 1L
  while(file.exists(f)){ f<-paste0(stem,"_",i); i<-i+1L }
  f
}
write_utf <- function(d,path){
  h <- file(path,"wb")
  on.exit(close(h))
  writeBin(as.raw(c(239,187,191)),h)
  lines <- capture.output(utils::write.csv(d,row.names=FALSE,na=""))
  writeLines(enc2utf8(lines),con=h,sep="\r\n",useBytes=TRUE)
}
write_book <- function(tabs,path){
  w <- openxlsx::createWorkbook(creator="DAM metrics")
  header <- openxlsx::createStyle(fgFill="#20475E",fontColour="white",textDecoration="bold",halign="center",valign="center")
  value <- openxlsx::createStyle(numFmt="0.0000")
  pstyle <- openxlsx::createStyle(numFmt="0.0000E+00")
  sigstyle <- openxlsx::createStyle(fgFill="#DCF3EB",fontColour="#14574C",textDecoration="bold")
  for(sheet in names(tabs)){
    d <- tabs[[sheet]]
    openxlsx::addWorksheet(w,sheet,gridLines=FALSE)
    openxlsx::writeData(w,sheet,d,headerStyle=header,withFilter=TRUE,keepNA=FALSE)
    openxlsx::setRowHeights(w,sheet,1,24)
    openxlsx::freezePane(w,sheet,firstActiveRow=2,firstActiveCol=if(ncol(d)>4)3 else 2)
    widths <- vapply(names(d),function(k) max(12,nchar(k)+5L,if(is.numeric(d[[k]]))15 else
                     max(nchar(as.character(d[[k]]),type="width"),na.rm=TRUE)+4),numeric(1))
    widths[!is.finite(widths)] <- 16
    widths <- pmin(95,widths)
    openxlsx::setColWidths(w,sheet,seq_along(widths),widths)
    rows <- 1+seq_len(nrow(d))
    for(j in seq_along(d)){
      k <- names(d)[j]
      if(is.numeric(d[[k]]) && !k %in% c("id","days","day","channel","line","n","n_A","n_B","excluded_NA","F_df1","F_df2"))
        openxlsx::addStyle(w,sheet,if(k %in% c("p","p_adj","F_p"))pstyle else value,
                           rows=rows,cols=j,gridExpand=TRUE,stack=TRUE)
      if(k=="significance"){
        ix <- which(d[[k]] %in% c("*","**","***"))
        if(length(ix))openxlsx::addStyle(w,sheet,sigstyle,rows=rows[ix],cols=j,gridExpand=TRUE,stack=TRUE)
      }
    }
  }
  openxlsx::saveWorkbook(w,path,overwrite=FALSE)
}
draw_files <- function(fit,out,opt,preview=interactive()){
  if(!length(opt$ids))return(invisible(NULL))
  if(!dir.create(out,recursive=TRUE))ct_stop("无法创建图像目录。")
  first <- TRUE
  for(s in unique(fit$individual$section)){
    which_ids <- opt$ids
    size <- if(nrow(fit$channels)>5L)4L else 6L
    batches <- split(which_ids,ceiling(seq_along(which_ids)/size))
    # A single plot on the last page already serves as the individual figure. Avoid saving it
    # twice.
    if(opt$layout==2L)batches <- as.list(which_ids)
    if(opt$layout==3L){
      members <- unlist(batches[lengths(batches)>1L],use.names=FALSE)
      batches <- c(batches,as.list(members))
    }
    for(k in seq_along(batches)){
      ids <- batches[[k]]
      g <- plot_page(fit,s,ids,opt)
      stem <- if(length(ids)==1L) paste0(s,"_",sprintf("%02d",ids),"_",metrics$key[ids]) else paste0(s,"_",sprintf("%02d",k))
      cat("  ",stem,"\n",sep="")
      if(g$w>48 || g$h>48)ct_stop("组数或组名过多，请缩短组名或减少图中比较，统计表已保存。")
      fp <- file.path(out,stem)
      for(ext in c("png","pdf")){
        dev <- if(ext=="png") grDevices::png else if(capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
        tryCatch(ggplot2::ggsave(paste0(fp,".",ext),plot=g$plot,device=dev,width=g$w,height=g$h,
                         units="in",bg="white",dpi=400),
                 error=function(e)ct_stop("导出 ",stem,".",ext," 失败。统计表已保存。",conditionMessage(e)))
      }
      if(first && preview)tryCatch(print(g$plot),error=function(e)message("请直接查看 Figures 内的图片。"))
      first <- FALSE
    }
  }
  invisible(NULL)
}
save_analysis <- function(fit,dir,opt,preview=interactive()){
  if(file.exists(dir) || !dir.create(dir,recursive=TRUE))ct_stop("请使用新的结果目录，以免覆盖之前的结果。")
  output <- normalizePath(dir,winslash="/")
  cat("\n保存到 ",output,"\n",sep="")
  settings <- as_settings(c(
    version="DAM metrics 1.8",fit$meta,
    unit="One kept channel = one individual. Days are repeated measurements.",
    two_groups=if(nrow(fit$channels)!=2L)"Not applicable" else switch(opt$ttest,
      auto="Per section and metric, two-sided F test. F_p < 0.05: Welch. Otherwise Student.",
      welch="Fixed Welch t-test, unpaired, two-sided",
      student="Fixed Student t-test, unpaired, two-sided"),
    if(nrow(fit$channels)==2L)c(
      variance_test="Auto only. F = variance A / variance B. Unrounded two-sided F_p selects the test.",
      t_test="Independent, two-sided. Overall statistic = t, df1 = t df. Stars use final p, not F_p.",
      undefined_F="Auto requires at least 2 finite values and positive variance per group. See note."),
    multiple_groups="One-way ANOVA + Tukey HSD, all pairs, per section and metric.",
    adjustment="Tukey p_adj within each analysis only. No correction across metrics or phases.",
    direction="B minus A, 95% CI. Pairwise p for t-test, p_adj for Tukey.",
    symbols="*** p < 0.001, ** p < 0.01, * p < 0.05, . p < 0.1, ns otherwise.",
    unavailable="Undefined values are blank. Check n, excluded_NA and test notes.",
    display=if(length(opt$ids))designs[opt$style] else "No figures",
    figure_metrics=paste(metrics$key[opt$ids],collapse=", "),
    labels=c("All","Hide ns, retain dot","Only p < 0.05","No comparisons")[opt$sig],
    annotation=if(opt$numbers)"Numerical p values" else "Significance symbols",
    scope=if(opt$scope==2L)"First group as reference, display only" else "All pairs",
    layout=if(length(opt$ids))c("Panels","Separate figures","Panels and separate figures")[opt$layout] else "No figures",
    if(length(opt$ids))c(x_pt=opt$x_pt,y_pt=opt$y_pt,title_pt=opt$title_pt,
      star_pt=opt$star_pt,p_pt=opt$p_pt,width_pct=opt$width_pct,
      duration_axis="Sleep and active time (h), 0-12 per half or 0-24 per day.",
      vertical_axis="Fractions 0-100%. Other axes round up over individual values and error bars. Brackets do not change the scale."),
    software=paste(R.version.string,paste(sapply(names(options_needed),function(p)paste(p,utils::packageVersion(p))),collapse=", "))))
  tabs <- list(Summary=fit$summary,Overall=fit$test,Comparisons=fit$pairs,Individuals=fit$individual,
               Channels=fit$channels,Metrics=metrics,Days=fit$dates,Status=fit$issues,Settings=settings)
  tabs <- Filter(Negate(is.null),tabs)
  for(nm in names(tabs)){
    fld <- if(nm %in% c("Summary","Overall","Comparisons","Individuals"))"Data" else "Records"
    d <- file.path(output,fld)
    if(!dir.exists(d))dir.create(d)
    write_utf(tabs[[nm]],file.path(d,paste0(nm,".csv")))
  }
  if(length(fit$detail))for(f in names(fit$detail)){
    dest <- file.path(output,"Legacy",f)
    if(!dir.exists(dirname(dest)))dir.create(dirname(dest),recursive=TRUE)
    utils::write.csv(fit$detail[[f]],dest,row.names=TRUE,quote=FALSE,na="NA")
  }
  write_book(tabs,file.path(output,"DAM_metrics.xlsx"))
  nskip <- sum(nzchar(fit$test$note))
  if(nskip)cat("有 ",nskip," 项只做描述统计。原因见 Overall 的 note 列。\n",sep="")
  draw_files(fit,file.path(output,"Figures"),opt,preview)
  cat("完成。查看 DAM_metrics.xlsx 和 Figures。切换图形可重新运行并选择 Data/Individuals.csv。\n")
  if(.Platform$OS.type=="windows" && interactive() && preview)try(shell.exec(normalizePath(output)),silent=TRUE)
  fit$folder <- output
  invisible(fit)
}

# This function collects and confirms user input. Separate functions handle calculations,
# statistical tests and plotting.
# For batch runs, pass a vector of file paths to dam_auto(path = files, config = list(...)).
qc_selection <- function(path) {
  q <- utils::read.csv(path,fileEncoding="UTF-8-BOM",colClasses="character",check.names=FALSE,
                       na.strings=character(),comment.char="")
  required <- c("file","group","exclude","n","md5","start","end_inclusive","confirmed")
  if(!all(required %in% names(q)) || !nrow(q) || anyNA(q[,required]) ||
     any(q$confirmed!="yes") || anyDuplicated(q$file) || anyDuplicated(q$group) ||
     any(!nzchar(q$group)) || any(grepl("^[=+@-]|[[:cntrl:]]",q$group)) ||
     any(q$group %in% c("Day","Phase","Start","End","NA","NaN")) || any(!grepl("^Monitor[0-9]+.*[.]txt$",q$file,ignore.case=TRUE)) ||
     any(grepl("[/\\\\]",q$file))) stop("请选择本工具已确认的 Channel_selection.csv。",call.=FALSE)
  for(i in seq_len(nrow(q))) {
    s <- q$exclude[i]
    if(!grepl("^[0-9]+(,[0-9]+)*$",s))stop("名单通道格式错误。",call.=FALSE)
    drop <- if(s=="0")integer() else as.integer(strsplit(s,",",fixed=TRUE)[[1]])
    if(any(!drop %in% 1:32)||anyDuplicated(drop)||length(drop)>=32L||q$n[i]!=as.character(32-length(drop)))
      stop("名单中的删除通道与样本量不一致，请核对。",call.=FALSE)
  }
  here <- dirname(normalizePath(path,winslash="/"))
  for(root in unique(c(here,dirname(here)))) {
    paths <- file.path(root,q$file)
    if(all(file.exists(paths)) && identical(tolower(unname(tools::md5sum(paths))),tolower(q$md5))) {
      cat("已核对原始 TXT。名单复核时段为 ",q$start[1]," 至 ",q$end_inclusive[1],"。切换分析天数后请复核。\n",sep="")
      print(q[c("file","group","exclude","n")],row.names=FALSE)
      return(list(path=paths,q=q))
    }
  }
  stop("原始文件不存在或内容已变化。请将名单保留在对应 TXT 同目录或其一级子文件夹，重新核对。",call.=FALSE)
}

function(path=NULL, config=NULL) {
  scripted <- !is.null(config)
  cfg <- function(k,default=NULL)if(is.null(config[[k]]))default else config[[k]]
  if(!interactive() && !scripted) {
    con <- file("stdin",open="r")
    on.exit(close(con),add=TRUE)
    read <- function(prompt) {
      cat(prompt)
      x <- readLines(con,n=1,warn=FALSE)
      if(!length(x))ct_stop("输入已结束。")
      x
    }
  } else read <- base::readline
  ask <- function(title,def=""){
    if(scripted)return(as.character(def))
    txt <- trimws(read(paste0(title,if(nzchar(as.character(def)))paste0(" [",def,"]")," > ")))
    if(toupper(txt)=="Q")ct_stop("已退出。")
    if(nzchar(txt))txt else as.character(def)
  }
  invalid <- function(msg){
    if(scripted)ct_stop(msg)
    cat(msg,"\n")
  }
  choose <- function(title,def,choices){
    repeat{
      x <- toupper(ask(title,def))
      if(x %in% as.character(choices)){
        if(is.numeric(choices))return(as.integer(x))
        return(x)
      }
      invalid(paste("可选",paste(choices,collapse=", ")))
    }
  }
  num <- function(title,def,lo,hi){
    repeat{
      x<-ask(title,def)
      if(grepl("^[0-9]+$",x) && as.numeric(x)>=lo && as.numeric(x)<=hi)return(as.integer(x))
      invalid(sprintf("请输入 %d 至 %d 的整数。",lo,hi))
    }
  }
  size_value <- function(label,def,lo,hi){
    repeat{
      x <- suppressWarnings(as.numeric(ask(label,def)))
      if(length(x)==1L && is.finite(x) && x>=lo && x<=hi)return(x)
      invalid(sprintf("请输入 %g 到 %g 之间的数字，可用小数。",lo,hi))
    }
  }
  cat("\nDAM 行为指标    |    全天、明期与暗期    |    12 项指标\n",
      "回车采用方括号内的值，输入 Q 可退出。每个 Monitor 是一个独立组。\n",sep="")
  cat("\n第 1 步  选择 Channel_selection.csv 或 Monitor、lightMonitor、darkMonitor 的 TXT，或旧版 resultMonitor CSV、Individuals.csv。\n")
  if(is.null(path))path <- file.choose()
  if(!length(path)||!all(file.exists(path)) || any(dir.exists(path)))ct_stop("请选择数据文件。")
  path <- normalizePath(path,winslash="/",mustWork=TRUE)
  chosen_qc <- NULL
  if(length(path)==1L&&tolower(basename(path))=="channel_selection.csv"){
    chosen_qc <- qc_selection(path)
    path <- chosen_qc$path[1]
  }
  again <- tolower(basename(path[1]))=="individuals.csv"
  from_csv <- tolower(tools::file_ext(path[1]))=="csv"
  files <- if(!is.null(chosen_qc))chosen_qc$path else if(length(path)>1L||again||scripted)path else if(from_csv)import_batch(path) else ct_batch(path)
  if(!from_csv && length(unique(input_phase(files)))!=1L)
    ct_stop("不能把全天、明期和暗期 TXT 混作不同组，请一次只选同类文件。")
  if(anyDuplicated(basename(files)))ct_stop("文件名重复，请核对分组。")
  if(!again && !scripted && length(files)>1L){
    cat("发现的文件按 Monitor 编号排序\n")
    for(j in seq_along(files))cat(sprintf("  %d   %s\n",j,basename(files[j])))
    repeat{
      text <- ask("要跳过的文件序号（不是通道号），0 全部分析","0")
      a <- if(text=="0")integer() else clean_ids(text,length(files))
      if(!anyNA(a)&&length(a)<length(files)){
        files <- files[setdiff(seq_along(files),a)]
        break
      }
      invalid("请输入文件序号，如 2,4。至少保留一个文件。")
    }
  }
  for(f in files)cat("  ",basename(f),"\n",sep="")
  needs <- function() names(options_needed)[!vapply(names(options_needed),function(p)
    requireNamespace(p,quietly=TRUE)&&utils::packageVersion(p)>=options_needed[[p]],logical(1))]
  needed <- needs()
  if(length(needed)){
    cat("缺少或需更新的包  ",paste(needed,collapse=", "),"\n")
    if(!scripted && choose("从 CRAN 安装这些包？Y 安装，N 退出","Y",c("Y","N"))=="Y")
      utils::install.packages(needed,repos="https://cloud.r-project.org")
    if(length(needs()))ct_stop("请安装或升级列出的 R 包后重新加载脚本。")
  }
  if(again){
    fit <- read_individual(files[1])
    fit$meta <- c(source="Reanalysis of exported individual values",input=files[1])
    previous <- file.path(dirname(dirname(files[1])),"Records")
    for(t in c("Days","Status","Settings")){
      f <- file.path(previous,paste0(t,".csv"))
      if(file.exists(f)){
        tab <- csv_in(f)
        if(t=="Days")fit$dates <- tab
        if(t=="Status")fit$issues <- tab
        if(t=="Settings") {
          use <- tab$item %in% c("onset","LD_days","status_policy","half_rule","sample","day_numbers","phase","old_window")
          fit$meta <- c(fit$meta,setNames(tab$value[use],tab$item[use]))
        }
      }
    }
    groups <- fit$channels$group
    cat("沿用原来的个体、通道和时段，仅重算统计和出图。\n")
    print(fit$channels[,1:3],row.names=FALSE)
  } else {
    if(!from_csv){
      z <- lapply(files,ct_read)
      ct_check(z)
      tt <- z[[1]]$t
      pre <- z[[1]]$phase!="full"
      if(pre){
        h <- if(z[[1]]$phase=="light")1L else 2L
        title <- if(h==1L)"明期" else "暗期"
        on <- substr(ct_fmt(tt[1]),12,16)
        span <- list(start=1L,days=length(tt)%/%720L)
        ld <- span$days
        cat("第 2 步  已识别拆分的",title,"文件。",span$days," 段，每段 720 分钟，",
            on," 至 ",substr(ct_fmt(tt[720]),12,16),"。\n",
            "只计算所选的",title,"，沿用 DAMrestcalcHd 拼接法。每段之间跳过的 12 小时不算缺测。\n",
            "若要按全天连续判定睡眠、区分 LD / DD 或同时算明暗期，请选择原始 Monitor TXT。\n",sep="")
        if(scripted && (cfg("half",1)!=1 || !cfg("part",h+3L) %in% c(1L,h+3L) || cfg("ld_days",ld)!=ld))
          ct_stop("拆分 TXT 只支持单一 LD 明期或暗期的 DAMrestcalcHd 算法，请改用完整 Monitor 文件。")
      } else {
        cat("第 2 步  选择完整天。数据为 ",ct_fmt(tt[1])," 至 ",ct_fmt(tail(tt,1)),"。\n",sep="")
        cat("要求 1 分钟一行。明暗期按 12 h : 12 h 划分，DD 沿用原开灯时间投影，实际恒暗。\n")
        repeat{
          on <- gsub("：",":",ask("开灯时刻或参考起点",cfg("on","08:00")),fixed=TRUE)
          span <- tryCatch(ct_days(z,on),error=function(e){invalid(conditionMessage(e));NULL})
          if(!is.null(span))break
        }
        off <- (ct_clock(on)+720L)%%1440L
        cat("起点 ",ct_fmt(tt[span$start]),"；关灯或参考分界 ",sprintf("%02d:%02d",off%/%60,off%%60),
            "。可用 ",span$days," 个完整日，按实验方案确认 LD 天数。\n",sep="")
        ld <- num("文件开头连续几天为 LD？全 DD 输入 0",cfg("ld_days",if(is.na(span$ld))"" else span$ld),0L,span$days)
      }
      repeat{
        start <- num(if(pre)"从第几段开始" else "从第几天开始",cfg("start",1),1,span$days)
        count <- num(if(pre)"连续分析几段（每天一段）" else "连续分析几天",cfg("days",span$days-start+1L),1,span$days-start+1L)
        days <- seq.int(start,length.out=count)
        policy <- "complete"
        plan <- plan_days(z,on,ld,days,policy)
        if(!is.null(plan$issues)){
          ct_show_issues(plan$issues)
          bad <- plan$dates$day[plan$dates$abnormal]
          cat("异常涉及第 ",paste(bad,collapse="、"),if(pre)" 段。\n" else " 天。\n",
              if(pre)"C  各组共同剔除含异常记录的 12 小时段，缺口两侧分别判定\n" else "C  各组共同剔除异常日，缺口两侧分别判定\n",
              "L  旧版复现，直接使用异常行的原计数。其零值不能证明睡眠\n",
              "R  重选天数\n",sep="")
          allowed <- if(length(bad)==length(days))c("L","R") else c("C","L","R")
          decision <- choose("异常处理",cfg("status",if("C" %in% allowed)"C" else "R"),allowed)
          if(decision=="R"){
            if(scripted)ct_stop("没有共同完整日，请重选天数，或明确用 status='L' 复现。")
            next
          }
          if(decision=="L"){
            policy <- "raw"
            plan <- plan_days(z,on,ld,days,policy)
          }
        }
        if(!length(plan$plans))ct_stop("所选范围没有完整可用的记录。")
        print(plan$dates,row.names=FALSE)
        break
      }
      if(pre){
        sets <- make_tasks(plan,h,"presplit")
        cat("按 ",length(plan$rows)%/%720L," 个",title,"进行统计，每个 12 小时。\n",sep="")
        meta <- c(source="Pre-separated Monitor TXT",sample="1 minute, 32 channels, 720 minutes per half-day",
          onset=on,day_numbers=paste(plan$dates$day[plan$dates$included],collapse=","),
          phase=paste(z[[1]]$phase,"only, based on file prefix and 12 h timestamps"),
          status_policy=if(policy=="raw")"Legacy raw counts including abnormal status. Inspect Status." else "Shared complete half-days only.",
          half_rule="DAMrestcalcHd. Join consecutive selected half-days of the same phase. No second split.",
          sleep="5 min. Initial state rest. Zero lookahead at end. Restart across dropped days.")
      } else {
        part <- choose("统计时段  1 全部  2 全天  3 明暗期  4 仅明期  5 仅暗期",cfg("part",1),1:5)
        phases <- list(0:2,0L,1:2,1L,2L)[[part]]
        method <- "legacy"
        if(any(phases>0)){
          cat("1  沿用旧版。先拼接各天的同一明暗期，再判定睡眠。拼接处可能合并两段活动或睡眠。\n",
              "2  在连续记录上判定睡眠，明暗交界剪开。此法的明暗睡眠总时长可加回全天。\n",sep="")
          method <- c("legacy","split")[choose("半天算法",cfg("half",1),1:2)]
        }
        sets <- make_tasks(plan,phases,method)
        meta <- c(source="Monitor TXT",sample="1 minute, 32 channels, first minute included, endpoint excluded",
          onset=on,LD_days=ld,day_numbers=paste(plan$dates$day[plan$dates$included],collapse=","),
          phase="12 h / 12 h. DD uses projected day/night. LD and DD are analysed separately.",
          status_policy=if(policy=="raw")"Legacy raw counts including abnormal status. Inspect Status." else "Shared complete days only.",
          half_rule=if(!any(phases>0))"Not used" else if(method=="legacy")"Concatenate same phases within continuous days, then DAMrestcalcHd." else
          "Score uninterrupted minutes then cut bouts at phase boundaries.",
          sleep="5 min. Initial state rest. Zero lookahead at end. Restart across dropped days and LD/DD boundary.")
      }
      if(any(vapply(z,function(d)anyNA(d$original[plan$rows,,drop=FALSE]),logical(1))))
        ct_stop("原始计数含空白或无效值。请选择共同完整日。")
      defaults <- tools::file_path_sans_ext(basename(files))
      if(pre)defaults <- sub("^(light|dark)","",defaults,ignore.case=TRUE)
      default_drop <- rep("0",length(files))
      # Reuse the confirmed settings only for byte-for-byte matches to the three-day example
      # files.
      ref <- c("1999894d349aa44d7e521215a5699eea","891ea35c7ec4fd54a12377d7accda6e7","041328b1e990e17e52aba17a45883eb7","90b86e70fe127a0460313e4901996d73")
      idx <- match(unname(tools::md5sum(files)),ref)
      ok <- !is.na(idx)
      if(is.null(chosen_qc)&&any(ok)){
        defaults[ok] <- c("CS-H","IR-MTK","KENKEN","OOGIMI")[idx[ok]]
        default_drop[ok] <- c("3,5,19,23,28,32","3-8,12,17,26-27","12,14-16,21,23-24,29","1-24,32")[idx[ok]]
        cat("识别到先前 3 天 LD 示例，预填当时的通道名单，请复核。\n")
      }
    } else {
      z <- lapply(files,read_legacy)
      prefix <- tolower(basename(files[1]))
      def <- if(grepl("^resultlight",prefix))2L else if(grepl("^resultdark",prefix))3L else 1L
      part <- choose("这些旧表属于  1 全天  2 明期  3 暗期  4 其他半天",cfg("old_phase",def),1:4)
      day_n <- num("这些旧表原来分析几天？不确定填 0",cfg("days",0),0,9999)
      sets <- list(list(name=c("Legacy_24h","Legacy_Light","Legacy_Dark","Legacy_Half")[part],
                        n=if(day_n==0)NA_integer_ else day_n))
      meta <- c(source="Original 12-by-32 DAMrestcalc result CSV",
                old_window=sets[[1]]$name,half_rule="Values as supplied. No new sleep classification.")
      defaults <- sub("^result(light|dark)?","",tools::file_path_sans_ext(basename(files)),ignore.case=TRUE)
      default_drop <- rep("0",length(files))
    }
    if(!is.null(chosen_qc)){
      map <- match(basename(files),chosen_qc$q$file)
      defaults <- chosen_qc$q$group[map]
      default_drop <- chosen_qc$q$exclude[map]
    }
    groups <- cfg("groups",defaults)
    exclude <- as.character(cfg("exclude",if(scripted&&is.null(chosen_qc))rep("0",length(files)) else default_drop))
    if(length(groups)!=length(files)||length(exclude)!=length(files))ct_stop("请为每组提供组名和删除名单。")
    repeat{
      cat("\n第 3 步  每个文件单独删除通道。输入 0 全保留，例如 2,5,10-12。\n")
      if(is.null(chosen_qc))for(j in seq_along(files)){
        cat("\n[",j,"/",length(files),"]  ",basename(files[j]),"\n",sep="")
        if(!from_csv){
          sample <- z[[j]]$x[plan$rows,,drop=FALSE]
          quiet <- ct_quiet(sample)
          ending <- setdiff(ct_quiet(tail(sample,720)),quiet)
          if(length(quiet))cat("有效记录全程为零，建议复核  ",paste(quiet,collapse=","),"\n")
          if(length(ending))cat("最后 12 小时有效记录为零，仅供复核  ",paste(ending,collapse=","),"\n")
        }
        repeat{
          g <- ask("图例组名",groups[j])
          if(nzchar(g)&&!g %in% c(groups[seq_len(j-1L)],"NA","NaN")&&!grepl("^[0-9]+([,，、 -][0-9]+)+$",g))break
          invalid("请输入不同的组名，通道删除名单在下一步填写。")
        }
        groups[j]<-g
        repeat{
          s <- ask(paste0(g,"  删除哪些通道"),exclude[j])
          drop <- clean_ids(s)
          if(!anyNA(drop)&&length(drop)<32L)break
          invalid("请输入 1–32 内的编号或范围，至少保留一个通道。")
        }
        exclude[j] <- s
        cat("保留 ",32-length(drop)," 个通道\n",sep="")
      }
      print(data.frame(file=basename(files),group=groups,excluded=exclude,n=lengths(lapply(exclude,keep_ids))),row.names=FALSE)
      if(choose("确认分组？N 返回修改","Y",c("Y","N"))=="Y")break
      chosen_qc <- NULL
    }
    fit <- derive(files,z,sets,groups,exclude)
    fit$meta <- meta
    if(!from_csv){fit$dates<-plan$dates;fit$issues<-plan$issues}
  }
  cat("\n第 4 步  按每只果蝇计算，天数不并入样本量。各时段均汇总 12 项。\n")
  k <- length(groups)
  t_mode <- "auto"
  if(k==2L){
    cat("两组独立样本双侧 t 检验，每个时段和指标单独判断。\n",
        "1  自动。双侧 F 检验的 p < 0.05 用 Welch，p ≥ 0.05 用 Student\n",
        "2  固定 Welch（不假设方差相等）\n",
        "3  固定 Student（假设方差相等）\n",sep="")
    modes <- c("auto","welch","student")
    default <- tolower(as.character(cfg("ttest","auto")))
    if(default %in% modes) default <- match(default,modes)
    selected <- choose("选择检验方法",default,1:3)
    t_mode <- modes[selected]
    if(scripted && is.numeric(config$ttest))
      message("从 1.2 版起数字选项为 1 自动，2 Welch，3 Student。本次使用 ",t_mode,"。")
  }
  if(k>=3L)cat("自动使用单因素 ANOVA + Tukey HSD 全组两两比较。图使用校正后的 p 值。\n")
  if(k==1L)cat("仅一组，输出描述统计。\n")
  fit <- summarise_all(fit,t_mode)
  if(k==2L){
    cat("本次采用的检验（按时段和指标计数）\n")
    print(table(fit$test$method))
    cat("Comparisons 表中的 p 是最终双侧 t 检验的 p 值，图中显著性以此为准。\n")
    if(t_mode=="auto")cat("F_p 用于选择方法，F 检验无法计算时保留描述统计，详见 note。\n")
  }
  print(metrics[,c("id","name","key")],row.names=FALSE)
  repeat{
    pick <- toupper(ask("绘图指标  A 全部  T 原统计的 7 项  0 只导出表格  也可输入 1,4,7-9",
                       paste(cfg("ids","A"),collapse=",")))
    ids <- if(pick=="A")1:12 else if(pick=="T")old7 else clean_ids(pick,12)
    if(!anyNA(ids))break
    invalid("请输入 A、T、0 或 1–12 的编号。")
  }
  opt <- list(ids=ids,style=1L,sig=4L,numbers=FALSE,scope=1L,layout=1L,ttest=t_mode,colours=config$colours)
  if(length(ids)){
    cat("\n第 5 步  选择绘图风格\n",
      "1  柱状图 + 个体点    2  散点图    3  柱状图（以上三种均显示 Mean ± SEM）\n",
      "4  箱线图 + 个体点    5  小提琴图 + 箱线图 + 个体点（中位数和四分位数）\n",sep="")
    opt$style <- choose("图形编号",cfg("style",1),1:5)
    if(k>=2L){
      cat("显著性沿用原代码，p < 0.001 为 ***，< 0.01 为 **，< 0.05 为 *，< 0.1 为点，其余为 ns。\n")
      opt$sig <- choose("1 含 ns  2 隐藏 ns 保留点  3 只显示 p < 0.05  4 无标注",cfg("sig",2),1:4)
      if(opt$sig!=4L){
        opt$numbers <- choose("标注  1 星号  2 具体 p 值",cfg("label",1),1:2)==2L
        if(k>2L)opt$scope <- choose("图中比较  1 全部组合  2 仅与第一组比较",cfg("scope",if(k>5)2 else 1),1:2)
      }
    }
    opt$layout <- choose("输出  1 合图  2 每项单独一张  3 两种都保存",cfg("layout",1),1:3)
    cat("\n第 6 步  调整字号和柱宽（所有选中的图共用）\n",
        "字号单位 pt。两组和三组会自动收窄柱子、误差线和散点分布。\n",
        "纵轴上限自动标明。清醒和睡眠时长为 12 或 24 小时，占比为 100%，其他指标按数据定标。\n",sep="")
    preset <- choose("版式  1 标准  2 放大  3 自定义字号和柱宽",cfg("preset",1),1:3)
    opt <- figure_options(opt)
    if(preset==2L){
      opt$x_pt <- 12; opt$y_pt <- 12; opt$title_pt <- 14
      opt$star_pt <- 18; opt$p_pt <- 11
    }
    adjust <- function(key,label,lo=6,hi=22){
      if(preset==3L || !is.null(config[[key]])) opt[[key]] <<- size_value(label,cfg(key,opt[[key]]),lo,hi)
    }
    adjust("x_pt","横轴组名和样本量字号（6–22 pt）")
    adjust("y_pt","纵轴刻度字号（6–22 pt）")
    adjust("title_pt","纵轴指标名和单位字号（6–22 pt）")
    if(opt$sig!=4L){
      if(opt$numbers)adjust("p_pt","p 值字号（6–22 pt）")
      else adjust("star_pt","显著性星号、点及 ns 字号（6–30 pt）",6,30)
    }
    adjust("width_pct","柱宽占自动宽度的百分比（60–130，100 为自动）",60,130)
    cat(sprintf("组名 %g pt，刻度 %g pt，纵轴名称 %g pt，柱宽 %g%%。",opt$x_pt,opt$y_pt,opt$title_pt,opt$width_pct))
    if(opt$sig!=4L)cat(sprintf("显著性标注 %g pt。",if(opt$numbers)opt$p_pt else opt$star_pt))
    cat("\n")
  }
  parent <- if(again && basename(dirname(files[1]))=="Data") dirname(dirname(files[1])) else dirname(files[1])
  folder <- cfg("out",new_dir(parent))
  save_analysis(fit,folder,opt,preview=cfg("preview",interactive() && !scripted))
}
})
message("已加载 dam_auto() 1.8（全部指标标明纵轴上限）。输入 dam_auto() 开始分析。")
