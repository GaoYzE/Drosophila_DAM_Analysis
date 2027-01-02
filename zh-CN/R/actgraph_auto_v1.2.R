# 果蝇 DAM 通道检查 1.2  |  Source 后输入 actgraph_auto()
# 只导出 actgraph_auto()，不需要旧脚本。选择一份 Monitor TXT 或上次的 Channel_selection.csv。
# 图层参考 https://rethomics.github.io/ggetho.html 与 doi:10.1371/journal.pone.0209331
# 明细和五分钟概览保留全部通道，筛选只写入新名单。输入 0 全部保留，Q 退出。
actgraph_auto <- local({
# 单文件版。计算与 1.1 输出兼容，内部函数在本地作用域中，不会覆盖其他模块。
# ── 通道计算 ─────────────────────────────────────────────────────────
# x 是一只果蝇每分钟的计数。0 是有效读数，NA 是仪器异常或时间戳缺失。
my_counts <- function(x) {
  valid_min <- sum(!is.na(x))
  missing_min <- length(x) - valid_min
  total_counts <- if (valid_min > 0L) sum(x, na.rm = TRUE) else NA_real_
  # 只用有效时间作分母。先乘后除，与 1.1 的舍入顺序一致。
  counts_per_valid_hour <- if (valid_min > 0L) 60 * total_counts / valid_min else NA_real_
  list(valid_min = valid_min, missing_min = missing_min,
       total_counts = total_counts, counts_per_valid_hour = counts_per_valid_hour)
}

# 每个非零读数和每个缺测点都会截断一段零计数。
# 例如 c(2,0,0,NA,0) 的分隔位置为 1、4，最长零段 2 分钟，末尾零段 1 分钟。
zero_intervals <- function(x) {
  size <- length(x)
  separators <- which(is.na(x) | x != 0)
  # 在序列两端各放一个界标，首尾以及整列为零都用同一条公式。
  lengths <- diff(c(0L, separators, size + 1L)) - 1L
  ending <- lengths[length(lengths)]
  active <- which(x > 0)
  list(longest = as.double(max(lengths)),
       terminal = ending,
       terminal_start = if (ending > 0L) size - ending + 1L else NA_integer_,
       last_seen = if (length(active)) active[length(active)] else NA_integer_)
}

# 每个通道只取优先级最高的零计数提示。名单仍由人工决定。
zero_flag <- function(counts, runs, limit_min) {
  if (counts$valid_min == 0L) return("no_data")
  if (is.na(runs$last_seen)) {
    if (counts$missing_min > 0L) return("zero_with_gaps")
    return("all_zero")
  }
  if (runs$terminal >= limit_min) return("terminal_zero")
  if (runs$longest >= limit_min) return("long_zero")
  ""
}

# 在本台 Monitor 内，以非零且有限的每小时计数估计高值上限。
# 保留已有的零计数提示。例如长时间末尾静止与活动过高可以同时出现。
add_rate_flags <- function(flags, rates) {
  positive <- rates[is.finite(rates) & rates > 0]
  if (length(positive) < 8L) return(flags)
  spread <- stats::IQR(positive)
  if (spread <= 0) return(flags)
  upper <- stats::quantile(positive, probs = 0.75, names = FALSE) + 3 * spread
  high <- which(rates > upper)
  if (length(high)) {
    prefix <- flags[high]
    flags[high] <- ifelse(nzchar(prefix), paste0(prefix, "+high_rate"), "high_rate")
  }
  flags
}

# 只对经过时间对齐的分钟数据计算。保留原通道编号、字段类型、顺序和空白时间。
review <- function(d, group, threshold) {
  first <- ct_fmt(d$t[1L])
  last <- ct_fmt(d$t[length(d$t)])
  at_minute <- function(i) if (is.na(i)) "" else ct_fmt(d$t[i])
  limit <- threshold * 60
  rows <- lapply(seq_len(ncol(d$x)), function(channel) {
    x <- d$x[, channel]
    counts <- my_counts(x)
    runs <- zero_intervals(x)
    data.frame(
      file = d$file, group = group, channel = channel,
      first_minute = first, last_minute = last,
      valid_min = counts$valid_min, missing_min = counts$missing_min,
      total_counts = counts$total_counts,
      counts_per_valid_hour = counts$counts_per_valid_hour,
      last_activity = at_minute(runs$last_seen),
      terminal_zero_start = at_minute(runs$terminal_start),
      terminal_zero_min = runs$terminal, longest_zero_min = runs$longest,
      flag = zero_flag(counts, runs, limit), stringsAsFactors = FALSE
    )
  })
  tab <- do.call(rbind, rows)
  tab$flag <- add_rate_flags(tab$flag, tab$counts_per_valid_hour)
  tab
}

# 将“分钟 × 通道”重排为“箱内分钟 × 时间箱 × 通道”，只沿第一维求和。
# 主图遇到缺测就把整箱留空；上面的总计数仍计入该箱其余有效分钟。
sum_bin <- function(x, b) {
  stopifnot(nrow(x) %% b == 0)
  dim(x) <- c(b, nrow(x) %/% b, ncol(x))
  colSums(x, dims = 1L, na.rm = FALSE)
}

# 从 42 列原始记录中取 11 至 42 列。保留两套矩阵供主分析和五分钟概览使用。
monitor_counts <- function(d, valid, fail) {
  values <- as.matrix(d[, 11:42, drop = FALSE])
  dimnames(values) <- NULL
  suppressWarnings(storage.mode(values) <- "double")
  bad <- !is.finite(values) | values < 0 | values != floor(values)
  # 按原顺序报告首个有效记录中的错误，保留原版去掉空行后的记录序号和通道号。
  idx <- which(bad & valid, arr.ind = TRUE)
  if (nrow(idx) > 0L) {
    fail(sprintf("第 %d 条记录、通道 %d 计数缺失或异常。请核对，不会自动补零。",
                 idx[1L, 1L], idx[1L, 2L]))
  }
  values[bad] <- NA_real_
  original <- values
  values[!valid, ] <- NA_real_
  list(clean = values, original = original)
}

ct_read <- function(path) {
  # 不依赖操作系统语言，能在中文/日文系统中读取 23 Nov 26。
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
    # DAMSystem3 手册第 6–7 页。第 4 列为整机状态，只有 1 表示成功读取。
    status <- d[[4]]
    status[is.na(status)] <- "(missing)"
    valid <- status=="1"
    if (anyNA(d[, 2:3]) || any(!tolower(d[[8]][valid]) %in% "ct"))
      fail("日期、时间缺失或有效记录不属于 Ct 活动计数格式。")
    if (any(!grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:00$", d[[3]])))
      fail("需要分钟级时间，例如 08:00:00。")
    dates <- parse_dates(d[[2]])
    if (anyNA(dates)) fail("日期格式无法识别。示例为 23 Nov 26。")
    # 用整数分钟计算，不受计算机时区和夏令时的影响。
    mins <- as.numeric(dates) * 1440 + 60 * as.numeric(sub(":.*", "", d[[3]])) +
      as.numeric(sub("^[0-9]+:([0-9]+):00$", "\\1", d[[3]]))
    step <- diff(mins)
    if (any(step <= 0)) fail("时间戳重复或倒序，请核对原始记录。")
    if (!length(step) || !any(step==1)) fail("需要一分钟采集数据。")
    counts <- monitor_counts(d, valid, fail)
    list(file = basename(path), t = mins, x = counts$clean, light = d[[10]], date = d[[2]], clock = d[[3]],
         original = counts$original, metadata = d[,1:10,drop=FALSE],
         status = status, line = line_no, record = d[[1]])
}

# 支持单个通道、区间和组合，例如 3,5,8-10。外层交互单独处理全保留指令 0。
ct_delete <- function(x) {
  s <- gsub("[，、;；[:space:]]+", ",", trimws(x))
  s <- gsub("[～~–—至]", "-", s)
  if (!nzchar(s)) return(integer())
  if (!grepl("^[0-9]{1,2}(-[0-9]{1,2})?(,[0-9]{1,2}(-[0-9]{1,2})?)*$", s))
    return(NA_integer_)
  sections <- strsplit(s, ",", fixed = TRUE)[[1L]]
  bounds <- strsplit(sections, "-", fixed = TRUE)
  ids <- lapply(bounds, function(pair) {
    ends <- as.integer(pair)
    seq.int(ends[1L], ends[length(ends)])
  })
  ids <- unique(unlist(ids, use.names = FALSE))
  if (any(ids < 1L | ids > 32L)) return(NA_integer_)
  ids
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
  # 第 10 列仅用于预填连续 LD 天数，用户的灯控计划优先。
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

fmt_ids <- function(x) if(length(x)) paste(x,collapse=",") else "0"
write_excel_csv <- function(d,path) {
  f <- file(path,"wb")
  on.exit(close(f))
  writeBin(as.raw(c(239,187,191)),f)
  writeLines(enc2utf8(capture.output(utils::write.csv(d,row.names=FALSE,na=""))),
             f,sep="\r\n",useBytes=TRUE)
}
frame <- function(a,t) {
  i <- match(t,a$t)
  list(file=a$file,t=t,light=a$light[i],status=ifelse(is.na(i),"gap",a$status[i]),
    record=a$record[i],line=a$line[i],x=a$x[i,,drop=FALSE],original=a$original[i,,drop=FALSE],
    date=a$date[i],clock=a$clock[i])
}

# ── 出图与交互 ──────────────────────────────────────────────────────
# 五分钟原始计数概览。保留原实验室工作流的数据口径和输出路径。
# 使用 grid 的页面坐标绘制整页，不调用外部 actgraph()。
write_overview <- function(d, dest) {
  name <- tools::file_path_sans_ext(d$file)
  if (any(d$status == "gap")) {
    writeLines("Missing timestamps. See Status.csv. The 5-minute overview was skipped.",
               file.path(dest, paste0(name, "_gap.txt")))
    return(invisible(FALSE))
  }

  # 原始行中能识别的计数（含仪器状态异常行）用于概览。复核表、主图另外按有效分钟计算。
  bins <- sum_bin(d$original, 5L)
  totals <- colSums(bins, na.rm = FALSE)
  ids <- seq_len(ncol(bins))
  pages <- split(ids, (ids - 1L) %/% 16L)
  target <- file.path(dest, paste0(name, " acto.pdf"))
  if (isTRUE(capabilities("cairo"))) {
    grDevices::cairo_pdf(target, width = 9, height = 11.7, onefile = TRUE)
  } else {
    grDevices::pdf(target, width = 9, height = 11.7, useDingbats = FALSE)
    name <- iconv(name, to = "ASCII", sub = "?")
  }
  on.exit(grDevices::dev.off(), add = TRUE)

  # 以左下角为 (0,0)，右上角为 (1,1)。所有通道共用时间轴。
  ink <- "#17354A"
  muted <- "#486376"
  active <- "#087A77"
  clipped <- "#C25024"
  label <- function(s, x, y, size = 9, color = ink, weight = "plain", align = "left") {
    grid::grid.text(s, x, y, just = c(align, "centre"),
                    gp = grid::gpar(fontsize = size, col = color, fontface = weight))
  }
  rule <- function(x1, y1, x2, y2, color, width) {
    grid::grid.segments(x1, y1, x2, y2,
                        gp = grid::gpar(col = color, lwd = width, lineend = "butt"))
  }
  x_at <- function(i) 0.104 + 0.748 * i / nrow(bins)
  days <- nrow(bins) %/% 288L
  day_step <- max(1L, ceiling(days / 12))
  days_printed <- seq.int(0L, days - 1L, by = day_step)
  markers <- seq.int(0L, nrow(bins), by = 72L)
  daily <- markers %% 288L == 0L
  shown <- if (nchar(name, type = "width") > 38L) paste0(substr(name, 1L, 18L), "...") else name
  span <- paste(ct_fmt(d$t[1L]), " to ", ct_fmt(tail(d$t, 1L)))
  for (p in seq_along(pages)) {
    grid::grid.newpage()
    ch <- pages[[p]]
    values <- bins[, ch, drop = FALSE]
    floor_y <- 0.863 - (seq_along(ch) - 1L) * 0.051
    height <- 0.041
    label("DAM    /    RAW ACTIVITY", 0.045, 0.963, 9, active, "bold")
    label(shown, 0.045, 0.937, 14, ink, "bold")
    label(span, 0.955, 0.937, 9, muted, align = "right")
    label(sprintf("PAGE   %d / %d", p, length(pages)), 0.955, 0.963, 9, muted, "bold", "right")
    label("CH", 0.045, 0.910, 8, muted, "bold")
    label("RAW TOTAL", 0.955, 0.910, 8, muted, "bold", "right")
    label(paste("Day", days_printed + 1L), x_at(days_printed * 288L) + 0.004, 0.910, 8, muted)
    rule(x_at(markers), min(floor_y), x_at(markers), max(floor_y) + height,
         ifelse(daily, "#AFC3CC", "#E6EDF0"), ifelse(daily, 0.9, 0.45))
    rule(x_at(0), floor_y, x_at(nrow(bins)), floor_y, "#C4D4DA", 0.7)
    label(sprintf("%02d", ch), 0.045, floor_y + height / 2, 10, ink, "bold")
    label(format(totals[ch], scientific = FALSE, trim = TRUE, big.mark = ","),
          0.955, floor_y + height / 2, 9, ink, align = "right")

    # 非零时间箱一次绘制。只截断显示高度，右侧总数不受影响。
    pos <- which(is.finite(values) & values > 0, arr.ind = TRUE)
    if (nrow(pos)) {
      count <- values[pos]
      x <- x_at(pos[, 1L] - 0.5)
      y <- floor_y[pos[, 2L]]
      rule(x, y, x, y + height * pmin(count, 50) / 50,
           ifelse(count > 50, clipped, active), min(1.6, 600 / nrow(bins)))
    }
    label("5 min per bin    /    6 h grid    /    0-50 counts", 0.045, 0.065, 9, muted)
    label("Orange bars exceed 50", 0.955, 0.065, 9, clipped, "bold", "right")
    label("Raw totals include status-flagged readings. Use Channel_review.csv for valid counts.",
          0.045, 0.040, 8, muted)
  }
  invisible(TRUE)
}

channel_plot <- function(a,ids,days,ld,light,b,pt,shade=TRUE,totals) {
  one <- length(ids)==1L
  h <- length(ids)
  dur <- 86400*length(days)
  # 只限制显示高度。总活动数沿用 Channel_review.csv 中按有效分钟求和的原值。
  cap <- 50
  track <- if(one)1 else .80
  stopifnot(length(totals)==ncol(a))
  counts <- totals[rev(ids)]
  total_label <- ifelse(is.na(counts),"NA",formatC(counts,format="f",digits=0,big.mark=","))
  ch_label <- sprintf("CH %02d\nTotal %s",rev(ids),total_label)
  x <- (seq_len(nrow(a))-.5)*60*b
  r <- data.frame(sec=rep(x,h),row=rep(rev(seq_along(ids)),each=length(x)),
                  n=as.numeric(a[,ids,drop=FALSE]))
  gap <- unique(r$sec[is.na(r$n)])
  r <- r[is.finite(r$n) & r$n>0,,drop=FALSE]
  day <- data.frame(left=(seq_along(days)-1)*86400,lab=ifelse(days<=ld,paste("LD",days),paste("DD",days-ld)))
  day$mid <- day$left+43200
  day$split <- day$left+light*60
  day$right <- day$left+86400
  phase <- rbind(data.frame(left=day$left,right=day$split,col=ifelse(days<=ld,"#FFF8DE","#F1F2F4")),
                 data.frame(left=day$split,right=day$right,col=ifelse(days<=ld,"#E4E7EB","#D6DAE0")))
  by <- if(length(days)>18) 2 else 1
  mark <- unique(c(seq(0,dur,by=86400*by),dur))
  if(length(days)<=2)mark <- seq(0,dur,21600)
  labs <- day[seq(1,nrow(day),by=by),]
  # 全零或全缺测的单通道同样保留完整坐标，避免副轴在无柱时无法定位。
  p <- ggplot2::ggplot()+ggplot2::expand_limits(x=c(0,dur),y=c(0,h))
  if(shade)p <- p+ggplot2::geom_rect(data=phase,ggplot2::aes(xmin=left,xmax=right,fill=col),
       ymin=-Inf,ymax=Inf,colour=NA)+ggplot2::scale_fill_identity()
  p <- p+ggplot2::geom_vline(xintercept=day$left,colour="#B6C0C8",linewidth=.24)
  if(ld %in% days && ld<max(days))p <- p+ggplot2::geom_vline(xintercept=86400*sum(days<=ld),colour="#535F70",linewidth=.54)
  if(length(gap))p <- p+ggplot2::geom_vline(xintercept=gap,colour="#D95F40",linewidth=.38)
  if(!one) p <- p+ggplot2::geom_hline(yintercept=0:h,colour="#B3BFC8",linewidth=.24)
  if(nrow(r)){
    # ggetho 对每个 x、y 位置汇总 z。此处每个位置只有一个已求和的分箱。
    # ggplot2 用同一计数标尺绘制所有行，关闭默认按页最高柱归一化。
    layer <- ggetho::stat_bar_tile_etho(geom="rect",data=r,method=sum,inherit.aes=FALSE,
       mapping=ggplot2::aes(x=sec,y=row,z=n,xmin=ggplot2::after_stat(x-30*b),
         xmax=ggplot2::after_stat(x+30*b),ymin=ggplot2::after_stat(y-1),
         ymax=ggplot2::after_stat(y-1+pmin(value,cap)*track/cap)),fill="#113F56",colour=NA)
    # z 已由统计层汇总为 value，显式声明被消费的映射。
    parent_stat <- layer$stat
    layer$stat <- ggplot2::ggproto(NULL,parent_stat,dropped_aes="z")
    p <- p+layer
  }
  ylabel <- sprintf("Activity (counts / %d min)",b)
  if(one) {
    vals <- seq(0,cap,by=10)
    p <- p+ggplot2::scale_y_continuous(ylabel,breaks=vals/cap,labels=vals,expand=c(0,0),
        sec.axis=ggplot2::dup_axis(name=NULL,breaks=.5,labels=ch_label))
  } else p <- p+ggplot2::scale_y_continuous(ylabel,breaks=seq_len(h)-.5,
      labels=ch_label,expand=c(0,0),
      sec.axis=ggplot2::dup_axis(name=NULL,breaks=as.numeric(outer(c(0,track),0:(h-1),"+")),
          labels=rep(c("0",as.character(cap)),h)))
  # 横坐标保持真实秒数，标签显示经过的小时。
  p+ggplot2::scale_x_continuous("Time (h)",breaks=mark,labels=mark/3600,expand=c(0,0),
         sec.axis=ggplot2::dup_axis(name=NULL,breaks=labs$mid,labels=labs$lab))+
    ggplot2::coord_cartesian(xlim=c(0,dur),ylim=c(0,h),expand=FALSE)+
    ggplot2::theme_classic(base_size=pt)+ggplot2::theme(
      axis.title=ggplot2::element_text(size=pt*1.12,colour="#172C3B"),
      axis.title.x=ggplot2::element_text(margin=ggplot2::margin(t=8)),
      axis.title.y=ggplot2::element_text(margin=ggplot2::margin(r=10)),
      axis.text=ggplot2::element_text(colour="#203744",size=pt*.9),
      axis.text.x.top=ggplot2::element_text(face="bold",size=pt*.91,margin=ggplot2::margin(b=6)),
      axis.text.y.left=ggplot2::element_text(size=pt*.86,lineheight=1.0,hjust=if(one)1 else .5,margin=ggplot2::margin(r=9)),
      axis.text.y.right=ggplot2::element_text(size=pt*(if(one).9 else .65),lineheight=1.0,
          hjust=if(one).5 else 0,colour="#405869",margin=ggplot2::margin(l=if(one)9 else 4)),
      axis.ticks.y=ggplot2::element_blank(),axis.ticks.x.top=ggplot2::element_blank(),
      axis.line=ggplot2::element_blank(),axis.line.x.bottom=ggplot2::element_line(linewidth=.35),
      axis.ticks.x.bottom=ggplot2::element_line(linewidth=.35),
      plot.margin=ggplot2::margin(14,20,12,14))
}
save_panel <- function(plots,dest,stem,w,h) {
  grDevices::pdf(NULL,width=w,height=h)
  tryCatch(force(plots),finally=grDevices::dev.off())
  grDevices::pdf(file.path(dest,paste0(stem,".pdf")),width=w,height=h,onefile=TRUE,useDingbats=FALSE)
  tryCatch(for(i in seq_along(plots)) {grid::grid.newpage(); grid::grid.draw(plots[[i]])},finally=grDevices::dev.off())
  for(i in seq_along(plots)){
    tag <- if(length(plots)==1L)"" else c("_01-16","_17-32")[i]
    ggplot2::ggsave(file.path(dest,paste0(stem,tag,".png")),plot=plots[[i]],
      width=w,height=h,units="in",dpi=300,bg="white")
  }
}
make_plots <- function(d,days,ld,light,b,pt,shade,layout,sel,dest,totals) {
  stem <- tools::file_path_sans_ext(d$file)
  a <- sum_bin(d$x,b)
  w <- max(9,min(22,5+length(days)*.69))
  draw <- function(ids) ggplot2::ggplotGrob(channel_plot(a,ids,days,ld,light,b,pt,shade,totals))
  if(layout!=2L)save_panel(list(draw(1:16),draw(17:32)),dest,stem,w,max(9,pt*.84))
  if(layout!=1L)for(ch in sel)save_panel(list(draw(ch)),dest,sprintf("%s_CH%02d",stem,ch),w,3.5)
}

function(path=NULL,config=NULL) {
  batch <- !is.null(config)
  if(batch&&!is.list(config))ct_stop("config 需要 list。")
  if(!interactive()&&!batch){con <- file("stdin",open="r");on.exit(close(con),add=TRUE)}
  ask <- function(k,title,def="") {
    if(batch) return(if(is.null(config[[k]]))as.character(def) else as.character(config[[k]]))
    label <- paste0(title," [",def,"] > ")
    if(interactive()) ans <- readline(label) else {
      cat(label);ans <- readLines(con,n=1L,warn=FALSE)
      if(!length(ans))ct_stop("输入结束。已有结果保留。")
    }
    ans <- trimws(ans)
    if(toupper(ans)=="Q")ct_stop("已退出，已有结果保留。")
    if(nzchar(ans))ans else as.character(def)
  }
  invalid <- function(t)if(batch)ct_stop(t) else cat(t,"\n")
  number <- function(k,title,def,allow) repeat{
    s <- ask(k,title,def)
    if(length(s)==1L && grepl("^[0-9]+$",s) && as.numeric(s)%in%allow)return(as.integer(s))
    invalid(paste("请核对",title))
  }
  clock <- function(k,title,def) repeat{
    s <- gsub("：",":",ask(k,title,def),fixed=TRUE)
    if(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",s))return(s)
    invalid("请用 24 小时制填写。")
  }
  cat("\nDAM  通道活动检查   |   Q 退出   |   原始 TXT 只读\n")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path))return(invisible(NULL))
  path <- normalizePath(path,winslash="/",mustWork=TRUE)
  old <- NULL
  if(tolower(basename(path))=="channel_selection.csv"){
    old <- qc_selection(path)
    files <- old$path
    old <- old$q
  } else {
    if(!grepl("^monitor[0-9]+.*[.]txt$",tolower(basename(path))))ct_stop("请选择一份 Monitor TXT 或 Channel_selection.csv。")
    files <- ct_batch(path)
  }
  needs <- c(ggplot2="3.4.0",ggetho="0.3.7")
  miss <- names(needs)[!vapply(names(needs),function(k)requireNamespace(k,quietly=TRUE)&&
    utils::packageVersion(k)>=needs[[k]],logical(1))]
  if(length(miss)){
    cat("绘图需要 ",paste(miss,collapse=", "),"。\n",sep="")
    if(!batch&&toupper(ask("install","从 CRAN 安装所需绘图包？Y 安装，N 退出","Y"))=="Y")
      utils::install.packages(miss,repos="https://cloud.r-project.org")
    if(any(!vapply(names(needs),function(k)requireNamespace(k,quietly=TRUE)&&
       utils::packageVersion(k)>=needs[[k]],logical(1)))) ct_stop("请安装 ggplot2 和 ggetho，重启 R 并重新 Source。")
  }
  cat("第 1 步  核对文件与组名\n")
  fingerprint <- unname(tools::md5sum(files))
  groups <- tools::file_path_sans_ext(basename(files))
  if(!is.null(old))groups <- old$group
  if(!is.null(config$groups)){
    if(length(config$groups)!=length(files))ct_stop("组名数量和文件数量不符。")
    groups <- as.character(config$groups)
  }
  for(j in seq_along(files)) {
   repeat{
    g <- ask(paste0("group",j),basename(files[j]),groups[j])
    if(nzchar(g)&&!grepl("^[=+@-]|[[:cntrl:]]|^[0-9]+([,，、 -][0-9]+)+$",g)&&
        !g%in%c(groups[seq_len(j-1L)],"NA","NaN","Day","Phase","Start","End"))break else invalid("请核对组名。")
   }
   groups[j] <- g
  }
  d <- lapply(files,ct_read)
  cat("第 2 步  选择共同完整日，核对灯控\n")
  setting <- function(k,def)if(!is.null(old)&&k%in%names(old))old[[k]][1] else def
  begin <- max(vapply(d,function(m)m$t[1],numeric(1)))
  end <- min(vapply(d,function(m)tail(m$t,1),numeric(1)))
  cat("共同记录范围 ",ct_fmt(begin)," 至 ",ct_fmt(end),"\n",sep="")
  on <- clock("on","参考开灯时间",setting("on","08:00"))
  off <- clock("off","参考关灯时间",setting("off",sprintf("%02d:%02d",((ct_clock(on)+720)%%1440)%/%60,ct_clock(on)%%60)))
  light <- (ct_clock(off)-ct_clock(on))%%1440
  if(!light)ct_stop("开灯与关灯时刻不能相同。")
  start <- begin+(ct_clock(on)-begin)%%1440
  n <- (end-start+1)%/%1440
  if(n<1)ct_stop("此起点没有共同的 24 小时完整日。")
  times <- start-1+seq_len(n*1440L)
  z <- lapply(d,frame,t=times)
  span <- ct_days(z,on)
  guess <- if(is.na(span$ld))"" else span$ld
  cat("共 ",n," 天。请按灯控记录核对 LD 天数，全 DD 填 0。\n",sep="")
  ld <- number("ld","从第 1 天起连续 LD 天数",setting("ld",guess),0:n)
  from <- number("from","从第几天起",setting("from",1),seq_len(n))
  count <- number("count","连续分析几天",min(as.numeric(setting("count",n)),n-from+1L),seq_len(n-from+1L))
  days <- from-1L+seq_len(count)
  sel_t <- times[(from-1L)*1440L+seq_len(1440L*count)]
  z <- lapply(z,frame,t=sel_t)
  cat("分析 ",ct_fmt(sel_t[1])," 至 ",ct_fmt(tail(sel_t,1)),"。请核对时间。\n",sep="")
  b <- number("bin","主图每柱分钟数  1、5、10、15、20、30、60",5,c(1,5,10,15,20,30,60))
  threshold <- number("threshold","连续零计数提示阈值（小时），只供复核",setting("threshold",12),1:240)
  cat("通道图纵轴固定为 0–50。Total 为所选时段的有效活动总计数，超过 50 的部分仍计入总数。\n")
  pt <- number("pt","基本字号（8 至 18）",12,8:18)
  shade <- number("shade","背景  1 明暗分区  2 纯白",1,1:2)==1L
  layout <- number("layout","输出  1 每页 16 通道  2 单通道  3 两种都要",1,1:3)
  sel <- 1:32
  if(layout!=1L)repeat{
    v <- ask("channels","单图通道，如 1,3-5，填 1-32 可保存全部","1-32")
    sel <- ct_delete(v)
    if(length(sel)&&!anyNA(sel))break
    invalid("请选择有效通道。")
  }
  base <- file.path(dirname(files[1]),paste0("ChannelQC_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  out <- base
  i <- 1L
  while(file.exists(out)){i<-i+1L;out<-paste0(base,"_",i)}
  if(!dir.create(out))ct_stop("不能创建结果文件夹。")
  graph <- file.path(out,"Figures")
  legacy <- file.path(out,"Legacy")
  if(!dir.create(graph)||!dir.create(legacy))ct_stop("图形目录创建失败。")
  issues <- ct_issues(z)
  if(!is.null(issues)) {
    write_excel_csv(issues,file.path(out,"Status.csv"))
    cat("存在异常分钟。主图对应分箱留空并标橙线，详见 Status.csv。\n")
  }
  tabs <- lapply(seq_along(z),function(j)review(z[[j]],groups[j],threshold))
  scores <- do.call(rbind,tabs)
  write_excel_csv(scores,file.path(out,"Channel_review.csv"))
  txt <- c("通道活动检查 1.2",paste("时段",ct_fmt(sel_t[1]),"至",ct_fmt(tail(sel_t,1))),
    paste("参考开关灯",on,off,"完整记录起始 LD 天数",ld,"当前分析日",paste(days,collapse=",")),
    paste("主图每柱分钟数",b,"字号",pt,"纵轴 0–50，超过 50 的柱子仅截断显示。"),
    "通道旁 Total 为所选时段的活动总计数，与 Channel_review.csv 的 total_counts 一致。超过 50 的计数全额计入。",
    "Total 按有效分钟求和，分箱内遇到异常时仍累计其中的有效分钟。全部缺测显示 NA，实测全零显示 0。",
    "主图每柱为该段内活动计数之和，区间含起点不含终点。无计数的时间段不显示柱子。",
    "DD 全程恒暗，灰色区间沿用之前的开关灯时刻作 24 小时参考，未估算内源相位。",
    "如有采集异常，橙线为受影响的分箱，整箱缺测。Status.csv 记录每条异常。异常会中断连续零计数。",
    paste("末尾连续零计数达到",threshold,"小时标 terminal_zero，中途达到此阈值标 long_zero。"),
    "all_zero 为全程零计数。zero_with_gaps 为可读分钟全零但有缺口。no_data 为无有效记录。",
    "high_rate 为本 Monitor 非零通道每有效小时平均活动高于 Q3 + 3 × IQR（至少 8 个非零通道且 IQR > 0）。",
    "这些是人工复核提示。最后一次活动与末尾零计数起点均不能确定死亡时刻。不会自动删除任何通道。",
    "Channel_selection.csv 仅在人工确认后保存。重画时选择这份名单并保留原始 TXT。",
    "Legacy 为五分钟原始计数概览，每页 16 通道。纵轴 0–50，橙色表示超过 50，合计不截断。Day 1 从所选时段起算。保留状态异常行的原始计数，缺值时合计显示 NA。",
    "若原始时间戳缺行，跳过受影响的五分钟概览并写出原因，主图保持时间位置。",
    paste("绘图包 ggplot2",utils::packageVersion("ggplot2"),"ggetho",utils::packageVersion("ggetho")),
    "Geissmann et al. 2019. https://doi.org/10.1371/journal.pone.0209331",
    "https://rethomics.github.io/ggetho.html")
  writeLines(enc2utf8(txt),file.path(out,"Readme.txt"),useBytes=TRUE)
  cat("第 3 步  生成科研图和五分钟概览\n")
  for(j in seq_along(z)) {
    cat(basename(files[j]),"\n")
    write_overview(z[[j]],legacy)
    make_plots(z[[j]],days,ld,light,b,pt,shade,layout,sel,graph,tabs[[j]]$total_counts)
  }
  cat("请先查看 Figures 和 Channel_review.csv。结果目录  ",out,"\n",sep="")
  if(!batch && interactive() && .Platform$OS.type=="windows")try(shell.exec(normalizePath(out)),silent=TRUE)
  cat("\n第 4 步  人工复核。长时间零计数可能有多种原因。不会自动删除。\n")
  drop <- if(is.null(old))rep("0",length(files)) else old$exclude
  if(!is.null(config$exclude)){
    if(length(config$exclude)!=length(files))ct_stop("请为每个文件提供一份删除名单。")
    drop <- config$exclude
  }
  repeat {
    for(j in seq_along(files)) {
      s <- tabs[[j]]
      cat("\n",groups[j],"  ",basename(files[j]),"\n",sep="")
      if(any(nzchar(s$flag)))print(s[nzchar(s$flag),c("channel","last_activity","terminal_zero_min","longest_zero_min","flag")],row.names=FALSE)
      else cat("没有达到提示阈值的通道。\n")
      repeat {
        v <- ask(paste0("delete",j),"排除哪些通道？0 全保留，例如 3,5,8-10",drop[j])
        ids <- if(v=="0")integer() else ct_delete(v)
        if(!anyNA(ids)&&length(ids)<32)break
        invalid("每个 Monitor 至少保留一个通道。如为空 Monitor，可退出并将文件移出本批后再分析。")
      }
      drop[j] <- fmt_ids(sort(ids))
    }
    n_keep <- 32L-vapply(drop,function(v)if(v=="0")0L else length(ct_delete(v)),integer(1))
    tab <- data.frame(file=basename(files),group=groups,exclude=drop,n=n_keep,md5=fingerprint,
      start=ct_fmt(sel_t[1]),end_inclusive=ct_fmt(tail(sel_t,1)),on=on,off=off,from=from,count=count,
      ld=ld,threshold=threshold,confirmed="yes",row.names=NULL)
    print(tab[,1:4],row.names=FALSE)
    ans <- if(batch)if(isTRUE(config$confirm))"Y" else "S" else toupper(ask("confirm","Y 确认保存名单，N 修改，S 仅保存图和复核表","S"))
    if(ans=="Y"){
      if(!identical(fingerprint,unname(tools::md5sum(files))))ct_stop("原始文件在复核期间发生变化，请重跑。")
      write_excel_csv(tab,file.path(out,"Channel_selection.csv"))
      cat("已保存 Channel_selection.csv。原始文件和所有通道的图均保留。\n")
      break
    }
    if(ans=="S"){tab<-NULL;cat("未确认删除名单，仅保留本次图和复核数据。\n");break}
  }
  invisible(list(folder=out,review=scores,selection=tab))
}

})
