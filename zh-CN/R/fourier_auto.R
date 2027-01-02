# 果蝇 DAM | DD 节律分析 1.1 | 中文版 | UTF-8 | R 4.1+
# 在 RStudio 打开后点 Source，输入 fourier_auto()。不需加载其他脚本。
# 可选原始 Monitor TXT、已确认的 Channel_selection.csv，或选择 Fourier.xlsx 重画。
# 先截取 DD，再逐通道按旧版 Fourier 扫描。默认跳过 DD 1，搜索 16–32 h。
# 批处理示例 fourier_auto(path, config=list(ld=5, dd_from=2, dd_to=7, threshold=0.08,
#   min_h=16, max_h=32, groups=c("A","B"), exclude=c("1,4","0"), style=2, sig=3))
# 图中比较可选 scope=1 全部，scope=2 搭配 ref=组号，scope=3 搭配 pairs="1-2,2-3"。
# 只改变标注，不缩小多组检验的校正范围。每项独立使用 n >= 2 的组；其余组照常展示。
# 文件夹中每台 Monitor 是一组。指定名单时省略 groups 和 exclude。跨名单时段前要重新确认。
# Legacy/sepdata 保存旧版截取 TXT、Fourier/ 中的完整频谱和 FourierResult.csv。
# 用 wplot_auto() 1.3 读取 Fourier_selection.csv 可画相同个体在任意 LD/DD 时段的节律图。
# 核心计算（时间窗与 DD 规划、data_sep 截取核对、周期扫描、峰位/筛选、批次汇总与 Legacy 行号）
# 已按 1.1 行为规格重新实现；绘图、重画、交互、文件读取和输出结构沿用原项目实现。
# 本说明记录已阅读原实现后的重写范围，不表述为净室开发。
fourier_auto <- local({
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
    raw <- as.matrix(d[, 11:42])
    x <- matrix(suppressWarnings(as.numeric(raw)), ncol = 32L)
    invalid_count <- !is.finite(x) | x < 0 | x != floor(x)
    bad <- which(valid & invalid_count, arr.ind = TRUE)
    if (nrow(bad)) fail(sprintf("第 %d 条记录、通道 %d 计数缺失或异常。请核对，不会自动补零。",
                                bad[1, 1], bad[1, 2]))
    # 旧版直接读取原始计数，状态不参与筛选。非数值和非法计数不补零。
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
    ct_stop("请输入 24 小时制时间，例如 08:00。")
  sum(as.numeric(strsplit(s,":")[[1]])*c(60,1))
}
ct_time <- function(m) as.POSIXct(m*60,origin="1970-01-01",tz="UTC")
ct_fmt <- function(m) format(ct_time(m),"%Y-%m-%d %H:%M",tz="UTC")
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
bind <- function(x) {
  x <- Filter(function(a)!is.null(a) && NROW(a)>0,x)
  if(!length(x)) return(NULL)
  ans <- do.call(rbind,unname(x))
  rownames(ans) <- NULL
  ans
}
labels_day <- function(days,ld) ifelse(days<=ld,paste("LD",days),paste("DD",days-ld))
clock <- function(v) sprintf("%02d:%02d",as.integer(v%/%60)%%24L,as.integer(v%%60))
# ---- 核心数值内核：分块相位权重与逐通道投影 ----------------------------
# 候选周期按有限大小分块构造相位和权重矩阵并预分配输出，避免一次生成
# N × 全部候选数 × 32 的巨大数组；每个候选仍严格按原版的 p=N/j、
# arg=2*pi*p*i/N、((m*cos)*2/N) 的求值顺序以及逐列行序归约，保证兼容。
ft_scan_core <- function(m, periods, block = 32L) {
  n <- nrow(m)
  i <- seq_len(n)
  np <- length(periods)
  if (np == 0L) return(matrix(numeric(0), nrow = 0L, ncol = 32L))
  out <- matrix(NA_real_, nrow = np, ncol = 32L)
  block <- max(1L, as.integer(block))
  starts <- seq.int(1L, np, by = block)
  for (s in starts) {
    e <- min(np, s + block - 1L)
    idx <- s:e
    pj <- n / periods[idx]
    # 与原版 2*pi*p*i/n 相同的左结合：先算 (2*pi)*p，再乘 i，再除 n。
    lead <- (2 * pi) * pj
    arg <- outer(i, lead, "*") / n
    cw <- cos(arg)
    sw <- sin(arg)
    for (k in seq_along(idx)) {
      wc <- cw[, k]
      ws <- sw[, k]
      u <- colSums((m * wc) * 2 / n)
      v <- colSums((m * ws) * 2 / n)
      out[idx[k], ] <- u * u + v * v
    }
  }
  out
}
scan_periods <- function(m, periods) {
  n <- nrow(m)
  stopifnot(n >= 2L, ncol(m) == 32L, !anyNA(m))
  powers <- ft_scan_core(m, periods)
  ans <- cbind(periods, powers)
  colnames(ans) <- c("", paste0("V", 11:42))
  ans
}
empty_grid <- function(periods) {
  y <- cbind(periods, matrix(NA_real_, nrow = length(periods), ncol = 32L))
  colnames(y) <- c("", paste0("V", 11:42))
  y
}
# 返回 32 行 × 2 列：每行依次为峰位分钟和峰强度。which.max 对并列取首个；
# 全缺失列返回两个 NA。
maxima <- function(grid) {
  out <- matrix(NA_real_, nrow = 32L, ncol = 2L)
  if (!length(grid) || is.null(dim(grid)) || nrow(grid) == 0L) return(out)
  for (j in seq_len(32L)) {
    col <- grid[, j + 1L]
    idx <- which.max(col)
    if (length(idx)) out[j, ] <- c(unname(grid[idx, 1L]), unname(col[idx]))
  }
  out
}
# data_sep(bin=1) 的窗口定位、旧表导出和逐通道筛选分步实现。
# 记录定位：返回候选分钟在原始 Monitor 中的行号、缺失/异常标记及状态表原始行。
ft_locate_records <- function(d, times) {
  pos <- match(times, d$t)
  missing <- is.na(pos)
  st <- d$status[pos]
  flag <- missing | st != "1"
  issues <- if (any(flag)) data.frame(
    file = d$file,
    time = ct_fmt(times[flag]),
    status = ifelse(missing[flag], "gap", st[flag]),
    stringsAsFactors = FALSE
  ) else NULL
  list(pos = pos, missing = missing, flag = flag, status = st, issues = issues)
}
ft_window_state <- function(m, missing, flag) {
  if (any(missing)) "gap" else if (anyNA(m)) "invalid_count" else
    if (any(flag)) "status_error" else "ok"
}
# 与原 data_sep 相同的 42 列制表符读写转换：按原始物理行读取、写旧 TXT，
# 再从旧 TXT 读回并以 double 矩阵核对活动列。缺失分钟不生成截取文件。
ft_export_sep <- function(d, path, times, b, periods, sep, pos, missing, m) {
  out_name <- paste0(tools::file_path_sans_ext(d$file), "_1m", b$first_day, "to", b$last_day)
  grid <- empty_grid(periods)
  if (!any(missing)) {
    dst <- file.path(sep, paste0(out_name, ".txt"))
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")[d$line[pos]]
    x <- read.delim(text = lines, header = FALSE, quote = "", comment.char = "")
    if (ncol(x) != 42L || nrow(x) != length(times)) ct_stop(d$file, " 截取行列数错误。")
    write.table(x, dst, sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)
    input <- read.delim(dst, header = FALSE, quote = "", comment.char = "")
    if (!anyNA(m)) {
      values <- as.matrix(input[, 11:42])
      storage.mode(values) <- "double"
      if (!identical(unname(values), unname(m))) ct_stop(d$file, " 分钟读数核对失败。")
      grid <- scan_periods(values, periods)
      write.csv(grid, file.path(sep, "Fourier", paste0("Fourier_", out_name, ".csv")),
                row.names = FALSE, quote = FALSE)
    }
  }
  list(out_name = out_name, grid = grid)
}
# 逐通道判定：强度阈值、人工保留、峰值/边界/平坦、FT1 名单均在未舍入双精度上完成。
ft_channel_decisions <- function(m, peak, periods, ok, threshold, keep, state) {
  id <- seq_len(32L)
  strength <- if (ok) peak[, 2L] else rep(NA_real_, 32L)
  flat <- if (ok) unname(colSums(m != matrix(m[1L, ], nrow(m), 32L, byrow = TRUE)) == 0) else rep(NA, 32L)
  boundary <- ifelse(!ok | is.na(peak[, 1L]), "",
                     ifelse(peak[, 1L] == min(periods), "lower",
                            ifelse(peak[, 1L] == max(periods), "upper", "")))
  qualifies <- ok & is.finite(strength) & strength >= threshold
  selected <- keep & qualifies
  # 平坦序列无解释峰位；Legacy 保留 which.max 结果，主表周期置空。
  peak_min <- ifelse(ok & !flat, peak[, 1L], NA_real_)
  review <- if (ok) ifelse(flat, "flat", ifelse(nzchar(boundary), "boundary", "ok")) else rep(state, 32L)
  boundary_col <- ifelse(review == "boundary", boundary, "")
  list(id = id, strength = strength, flat = flat, boundary = boundary,
       qualifies = qualifies, selected = selected, peak_min = peak_min,
       review = review, boundary_col = boundary_col)
}
extract_one <- function(d, path, times, b, periods, sep, src_index) {
  loc <- ft_locate_records(d, times)
  m <- d$original[loc$pos, , drop = FALSE]
  state <- ft_window_state(m, loc$missing, loc$flag)
  exported <- ft_export_sep(d, path, times, b, periods, sep, loc$pos, loc$missing, m)
  out_name <- exported$out_name
  grid <- exported$grid
  peak <- maxima(grid)
  ok <- state == "ok"
  id <- seq_len(32L)
  keep <- !id %in% if (b$exclude == "0") integer() else ct_delete(b$exclude)
  dec <- ft_channel_decisions(m, peak, periods, ok, b$threshold, keep, state)
  dd <- data.frame(
    file = d$file, group = b$group, channel = id, manual_keep = keep, valid = ok,
    peak_min = dec$peak_min, peak_h = dec$peak_min / 60, strength = dec$strength,
    threshold = b$threshold, passes = if (ok) dec$qualifies else rep(NA, 32L),
    selected = dec$selected, period_h = ifelse(dec$selected, dec$peak_min / 60, NA_real_),
    boundary = dec$boundary_col, review = dec$review, section = "DD",
    stringsAsFactors = FALSE, row.names = NULL
  )
  cnt <- sum(keep & ok)
  flag_count <- sum(keep & dec$review == "boundary")
  sel <- data.frame(
    file = d$file, group = b$group, exclude = b$exclude, n = sum(keep),
    md5 = b$md5, start = ct_fmt(times[1]),
    end_inclusive = ct_fmt(times[1] + 1440 * b$days - 1),
    on = b$on, off = b$off, ld = b$ld, dd_from = b$dd_from, dd_to = b$dd_to,
    threshold = b$threshold, fourier_keep = fmt_ids(which(dec$selected)),
    fourier_n = sum(dec$selected), valid_n = cnt, state = state, confirmed = "yes",
    format = "FT1", origin = b$origin, batch_start = b$batch_start,
    endpoint = b$endpoint, source_index = src_index
  )
  rate <- data.frame(
    group = b$group, file = d$file, retained = sum(keep), valid = cnt,
    rhythmic = sum(dec$selected),
    percent = if (cnt) 100 * sum(dec$selected) / cnt else NA_real_,
    boundary = flag_count, flat = sum(keep & dec$flat, na.rm = TRUE),
    status = state
  )
  spectrum <- as.data.frame(grid)
  names(spectrum) <- c("period_min", sprintf("Ch%02d", 1:32))
  list(ind = dd, sel = sel, rate = rate, spec = spectrum, legacy = peak,
       issues = loc$issues, file = out_name, legacy_ok = !anyNA(peak))
}
# 批次汇总：预分配逐台结果，按原始文件主名排序生成 Legacy 行号映射。
ft_legacy_rows <- function(ind, sel, old_order) {
  file_slot <- match(ind$file, sel$file[old_order])
  (file_slot - 1L) * 32L + ind$channel
}
run_all <- function(z,files,md,groups,exclude,settings,out,times,periods) {
  sep <- file.path(out,"Legacy","sepdata")
  dir.create(file.path(sep,"Fourier"),recursive=TRUE)
  results <- vector("list", length(z))
  for (i in seq_along(z)) {
    cat(sprintf("  [%d/%d] %s  扫描 %d 个候选周期\n",i,length(z),groups[i],length(periods)))
    b <- c(settings,list(md5=md[i],group=groups[i],exclude=exclude[i]))
    results[[i]] <- extract_one(z[[i]],files[i],times,b,periods,sep,i)
  }
  if(!identical(md,unname(tools::md5sum(files))))ct_stop("运行期间原始文件发生变化，请勿使用这次结果。")
  # 旧版 Fourier 按 list.files 的排序写行，可能是 Monitor1、Monitor10、Monitor2。
  old_order <- order(vapply(results,function(r)paste0(r$file,".txt"),character(1)))
  legacy_parts <- vector("list", length(results))
  for (k in seq_along(old_order)) legacy_parts[[k]] <- results[[old_order[k]]]$legacy
  legacy <- do.call(rbind, legacy_parts)
  dimnames(legacy) <- list(NULL,c("period","strength"))
  if(all(vapply(results,function(r)r$legacy_ok,logical(1)))) {
    write.csv(legacy,file.path(sep,"FourierResult.csv"),row.names=TRUE,quote=FALSE)
  } else cat("缺行或计数异常的 Monitor 无法完整复现旧算法，本次不生成不完整的旧版汇总。\n")
  writeLines(c("data_sep, bin = 1 minute. Legacy period is in minutes.",
     paste("Selected days",settings$first_day,"through",settings$last_day,"inclusive."),
     paste("Rows per monitor:",length(times)," Endpoint:",settings$endpoint),
     "When an endpoint is absent, only actual whole-day samples are used for all monitors.",
     "Legacy spectra include readable counts on non-1 status rows. These monitors are excluded from the primary analysis.",
     "With gaps or invalid counts, no false zero counts or incomplete Legacy summary are created.",
     "File order in FourierResult.csv (32 consecutive rows each, channels 1-32):",
     vapply(results[old_order],function(r)r$file,character(1))),
     file.path(out,"Legacy","Legacy_readme.txt"),useBytes=TRUE)
  collect <- function(key) {
    parts <- vector("list", length(results))
    for (i in seq_along(results)) parts[[i]] <- results[[i]][[key]]
    bind(parts)
  }
  sel <- collect("sel")
  ind <- collect("ind")
  ind$legacy_row <- ft_legacy_rows(ind, sel, old_order)
  specs <- setNames(lapply(results,function(r)r$spec),sprintf("S%02d",seq_along(results)))
  list(ind=ind,sel=sel,rate=collect("rate"),issues=collect("issues"),specs=specs)
}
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
    # 与 Excel F.TEST 一样，任意一组方差为零时无法作两样本方差检验。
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
  # 保留原来的差值与 t 值方向 B - A。F 则为 A 的方差 / B 的方差。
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

# 每通道是一个统计单位。每一时段、每一指标独立检验。
sig_star <- function(p) ifelse(is.na(p),"",ifelse(p<.001,"***",ifelse(p<.01,"**",
                         ifelse(p<.05,"*",ifelse(p<.1,".","ns")))))
# 分别按周期和强度的有效个体数选择检验。保留所有组及所有组合，未检验的 p 值留空。
stats_one <- function(d,key,groups,ttest="auto"){
  xs <- lapply(groups,function(g)d[[key]][d$group==g & is.finite(d[[key]])])
  n <- lengths(xs)
  k <- length(groups)
  m <- vapply(xs,function(x)if(length(x))mean(x) else NA_real_,numeric(1))
  sd <- vapply(xs,stats::sd,numeric(1))
  desc <- data.frame(section=d$section[1],metric=key,group=groups,n=n,mean=m,SD=sd,SEM=sd/sqrt(n),
                     excluded_NA=vapply(groups,function(g)sum(d$group==g),integer(1))-n,row.names=NULL)
  use <- which(n>=2L)
  left <- which(n<2L)
  group_text <- function(ix)if(length(ix))paste(sprintf("%s (n=%d)",groups[ix],n[ix]),collapse=" | ") else ""
  # 两项指标可能使用不同检验，统一字段以保存每项的 F 检验、自由度及比较范围。
  test <- data.frame(section=d$section[1],metric=key,method="Not tested",statistic=NA_real_,
       df1=NA_real_,df2=NA_real_,p=NA_real_,significance="",note="",
       eligible_groups=group_text(use),insufficient_n=group_text(left),
       A="",B="",n_A=NA_integer_,n_B=NA_integer_,mode="",variance_A=NA_real_,variance_B=NA_real_,
       F=NA_real_,F_df1=NA_real_,F_df2=NA_real_,F_p=NA_real_,stringsAsFactors=FALSE)
  pair <- NULL
  ii <- integer()
  if(k>=2L){
    xy <- t(utils::combn(seq_len(k),2L))
    a <- xy[,1]
    b <- xy[,2]
    ii <- which(n[a]>=2L & n[b]>=2L)
    pair <- data.frame(section=d$section[1],metric=key,method="Not tested",
          A=groups[a],B=groups[b],n_A=n[a],n_B=n[b],diff_B_minus_A=m[b]-m[a],
          lower95=NA_real_,upper95=NA_real_,p=NA_real_,p_adj=NA_real_,significance="",
          note="Fewer than 2 finite values in a group",mode="",variance_A=NA_real_,
          variance_B=NA_real_,F=NA_real_,F_df1=NA_real_,F_df2=NA_real_,F_p=NA_real_,
          t=NA_real_,df=NA_real_,stringsAsFactors=FALSE)
  }
  skipped <- function(msg){
    test$note <- msg
    if(length(ii))pair$note[ii] <- msg
    list(summary=desc,test=test,pairs=pair)
  }
  if(length(use)<2L)return(skipped("Fewer than two groups with n >= 2"))
  if(length(use)==2L){
    z <- dam_two_group(xs[[use[1]]],xs[[use[2]]],ttest)
    z$significance <- sig_star(z$p)
    fields <- c("mode","variance_A","variance_B","F","F_df1","F_df2","F_p","method","p","significance","note")
    test[fields] <- z[fields]
    who <- c("A","B","n_A","n_B")
    test[who] <- pair[ii,who,drop=FALSE]
    test$statistic <- z$t
    test$df1 <- z$df
    pair[ii,names(z)] <- z
    return(list(summary=desc,test=test,pairs=pair))
  }
  if(all(sd[use]==0))return(skipped("All within-group variances are zero"))
  # 只用样本充足的组拟合一次模型。图上选几条括号都不改变 Tukey 校正范围。
  run <- tryCatch({
    id <- sprintf("G%04d",seq_len(k))
    td <- data.frame(value=unlist(xs[use],use.names=FALSE),
                     group=factor(rep(id[use],n[use]),levels=id[use]))
    model <- stats::aov(value~group,data=td)
    tab <- summary(model)[[1L]]
    p0 <- tab[["Pr(>F)"]][1]
    post <- stats::TukeyHSD(model,"group",conf.level=.95)$group
    tk <- post[paste(id[b[ii]],id[a[ii]],sep="-"),,drop=FALSE]
    stopifnot(isTRUE(all.equal(unname(tk[,"diff"]),pair$diff_B_minus_A[ii],tolerance=1e-8)))
    if(!all(is.finite(c(tk,p0))))ct_stop("Undefined test result")
    test$method <- "One-way ANOVA"
    test$statistic <- tab[["F value"]][1]
    test$df1 <- tab[["Df"]][1]
    test$df2 <- tab[["Df"]][2]
    test$p <- p0
    test$significance <- sig_star(p0)
    pair$method[ii] <- "Tukey HSD"
    pair$note[ii] <- ""
    pair$lower95[ii] <- tk[,"lwr"]
    pair$upper95[ii] <- tk[,"upr"]
    pair$p_adj[ii] <- tk[,"p adj"]
    pair$significance[ii] <- sig_star(tk[,"p adj"])
    list(summary=desc,test=test,pairs=pair)
  },error=function(err)skipped(conditionMessage(err)))
  run
}
# 允许中文逗号和倒序组号，统一为原图顺序。防止把任意未指定的组合画进去。
pair_codes <- function(x,k){
  s <- gsub("[[:space:]　]+","",paste(x,collapse=","))
  s <- gsub("[，、]",",",gsub("[－—–]","-",s))
  if(!grepl("^[0-9]+-[0-9]+(,[0-9]+-[0-9]+)*$",s))return(NULL)
  ij <- matrix(as.numeric(strsplit(s,"[,-]")[[1]]),ncol=2,byrow=TRUE)
  a <- ij[,1]
  b <- ij[,2]
  if(any(a==b | a<1 | b<1 | a>k | b>k))return(NULL)
  unique(paste(pmin(a,b),pmax(a,b),sep="-"))
}
# 图与比较表共用同一列标注。未检验的组合永远不标 ns。
plot_labels <- function(a,groups,opt){
  labels <- rep("",nrow(a))
  if(opt$sig==4L)return(labels)
  pv <- ifelse(is.finite(a$p_adj),a$p_adj,a$p)
  show <- is.finite(pv) & a$note==""
  ia <- match(a$A,groups)
  ib <- match(a$B,groups)
  if(opt$scope==2L)show <- show & (ia==opt$ref | ib==opt$ref)
  if(opt$scope==3L)show <- show & paste(ia,ib,sep="-") %in% opt$pairs
  if(opt$sig==2L)show <- show & pv<.1
  if(opt$sig==3L)show <- show & pv<.05
  labels[show] <- if(opt$numbers)ifelse(pv[show]<.0001,"p < 0.0001",
                    paste0("p = ",formatC(pv[show],format="f",digits=4))) else a$significance[show]
  labels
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
  a <- a[a$section==s & a$metric==key,,drop=FALSE]
  if(!nrow(a))return(NULL)
  a$label <- plot_labels(a,fit$channels$group,opt)
  a <- a[nzchar(a$label),,drop=FALSE]
  if(!nrow(a))return(NULL)
  a$group1 <- match(a$A,fit$channels$group)
  a$group2 <- match(a$B,fit$channels$group)
  a <- a[order(a$group2-a$group1,a$group1),]
  # 不重叠的比较共享一层，跨组比较放在更高位置。
  a$level <- integer(nrow(a))
  heights <- integer(nrow(fit$channels))
  for(i in seq_len(nrow(a))){
    span <- a$group1[i]:a$group2[i]
    a$level[i] <- max(heights[span])+1L
    heights[span] <- a$level[i]
  }
  a
}
# 字号采用 pt。ggprism::add_pvalue() 的 label.size 以毫米为单位。
figure_options <- function(opt){
  standard <- list(x_pt=9,y_pt=9,title_pt=10.5,star_pt=12,p_pt=8.5,width_pct=100)
  for(key in names(standard))if(is.null(opt[[key]]))opt[[key]] <- standard[[key]]
  opt
}
# 参考图的柱宽为面板宽度的 0.61 / 4.12。少于四组时保持该比例，
# 并将两组中心点稍微向内移。五组及以上仍按组间距排布。
horizontal_layout <- function(k,pct=100){
  span <- if(k<4L)c(2.25,2.65,3.36)[k] else k+.12
  list(limits=(k+1)/2+c(-.5,.5)*span,ratio=min(1,span/4.12)*pct/100)
}
metric_ticks <- function(j,s,vals,style){
  lo <- min(vals)
  hi <- max(vals)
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
  # 设定随机种子只用于横向抖动；纵坐标保持原数值。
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
  # 一只的组在散点和分布图中只显示一个居中的点，不画箱体或均值横线。
  single <- d$x %in% m$x[m$n==1L]
  multi <- d[!single,,drop=FALSE]
  if(style %in% c(4,5) && nrow(multi))p <- p+ggplot2::geom_boxplot(data=multi,
    ggplot2::aes(x=x,y=y,group=g,fill=g,colour=g),outlier.shape=NA,
    width=r*(if(style==5).21 else .55),alpha=.24,linewidth=.55,show.legend=FALSE)
  if(style!=3L && nrow(multi))p <- p+ggplot2::geom_point(data=multi,ggplot2::aes(x=x,y=y,fill=g),
    shape=21,size=1.85,stroke=.19,colour="#182430",alpha=.79,position=jitter,show.legend=FALSE)
  if(style!=3L && any(single))p <- p+ggplot2::geom_point(data=d[single,,drop=FALSE],
    ggplot2::aes(x=x,y=y,fill=g),shape=21,size=1.85,stroke=.19,colour="#182430",alpha=.79,show.legend=FALSE)
  if(style<=3L && nrow(m)){
    p <- p+ggplot2::geom_errorbar(data=m[is.finite(m$SEM),,drop=FALSE],
      ggplot2::aes(x=x,ymin=mean-SEM,ymax=mean+SEM),colour="#17232B",width=.24*r,linewidth=.51)
    if(style==2L)p <- p+ggplot2::geom_segment(data=m[m$n>1L,,drop=FALSE],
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
    # 括号可在最高刻度上方，不改变纵轴范围。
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
  # 纵轴标题按可见轴线对齐。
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
  # ggplot2 3.4 尚无 guide_axis(cap)，只在需要时补画同长度纵轴。
  if(legacy_axis)p <- p+ggplot2::theme(axis.line.y=ggplot2::element_blank())+
    ggplot2::annotate("segment",x=horizontal$limits[1],xend=horizontal$limits[1],
                      y=y0,yend=cap,linewidth=.5,colour="black")
  attr(p,"levels_used") <- level
  p
}
write_book <- function(tabs,path){
  w <- openxlsx::createWorkbook(creator="DAM Fourier")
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
      if(!grepl("^S[0-9]+$",sheet) && is.numeric(d[[k]]) && !k %in% c("id","days","day","channel","line","n","n_A","n_B","excluded_NA","F_df1","F_df2"))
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
metrics <- data.frame(key=c("period_h","strength"))
metric_axis <- function(j,s)c("Free-running period (h)","Fourier strength (counts/min)²")[j]
# 统计样本集：先取人工保留的通道，再按指标各自筛选有限值（在 stats_one 内）。
ft_fit_input <- function(r) {
  keep <- r$ind$manual_keep
  list(individual = r$ind[keep, , drop = FALSE], channels = r$rate,
       groups = r$rate$group)
}
make_fit <- function(r,ttest="auto"){
  inp <- ft_fit_input(r)
  res <- lapply(metrics$key,function(key)stats_one(inp$individual,key,inp$groups,ttest))
  collect <- function(n)bind(lapply(res,function(x)x[[n]]))
  list(individual=inp$individual,channels=inp$channels,summary=collect("summary"),
       test=collect("test"),pairs=collect("pairs"))
}
write_pair <- function(p,dest,w,h) {
  ggplot2::ggsave(paste0(dest,".png"),plot=p,width=w,height=h,dpi=300,bg="white")
  dev <- if(capabilities("cairo"))grDevices::cairo_pdf else grDevices::pdf
  ggplot2::ggsave(paste0(dest,".pdf"),plot=p,width=w,height=h,device=dev,bg="white")
}
rate_plot <- function(rate,opt){
  k <- nrow(rate)
  h <- horizontal_layout(k,opt$width_pct)
  cols <- palette_for(k)
  d <- transform(rate,x=seq_len(k),g=factor(group,levels=group),
    label=ifelse(is.finite(percent),sprintf("%.1f%%",percent),"NA"))
  angle <- if(tilted_names(rate$group))32 else 0
  ggplot2::ggplot(d,ggplot2::aes(x=x,y=percent,fill=g,colour=g))+
    ggplot2::geom_col(width=.61*h$ratio,linewidth=.6,alpha=.35,na.rm=TRUE)+
    ggplot2::geom_text(ggplot2::aes(label=label,y=ifelse(is.finite(percent),percent,0)+4),
                       colour="#193546",size=opt$y_pt/(72.27/25.4))+
    ggplot2::scale_fill_manual(values=cols,guide="none")+
    ggplot2::scale_colour_manual(values=cols,guide="none")+
    ggplot2::scale_x_continuous(limits=h$limits,breaks=d$x,
           labels=paste0(d$group,"\n(",d$rhythmic,"/",d$valid,")"),expand=c(0,0))+
    ggplot2::scale_y_continuous(limits=c(0,100),breaks=seq(0,100,20),expand=c(0,0),oob=function(x,...)x)+
    ggplot2::coord_cartesian(clip="off")+
    ggplot2::labs(x=NULL,y="Rhythmic flies (%)")+
    ggprism::theme_prism(base_size=11,base_fontface="plain",base_family="sans",base_line_size=.5)+
    ggplot2::theme(axis.text.x=ggplot2::element_text(size=opt$x_pt,angle=angle,hjust=if(angle)1 else .5),
                  axis.text.y=ggplot2::element_text(size=opt$y_pt),
                  axis.title.y=ggplot2::element_text(size=opt$title_pt),
                  plot.margin=ggplot2::margin(25,16,9,12),legend.position="none")
}
spectra_plot <- function(r,i,opt) {
  s <- r$specs[[i]]
  d <- r$ind[r$ind$file==r$rate$file[i],]
  stopifnot(nrow(d)==32,ncol(s)==33)
  lev <- sprintf("Ch %02d",1:32)
  mark <- ifelse(!d$valid,"Check",ifelse(!d$manual_keep,"Excluded",
              ifelse(d$selected,"Selected","Below cutoff")))
  lab <- paste(lev," · ",mark,ifelse(d$review=="boundary"," *",""),sep="")
  curve <- data.frame(period=rep(s[[1]]/60,32),strength=as.vector(as.matrix(s[,-1])),
        panel=factor(rep(lab,each=nrow(s)),levels=lab),mark=rep(mark,each=nrow(s)))
  peak <- data.frame(period=d$peak_h,strength=d$strength,panel=factor(lab,levels=lab))
  pal <- c(Selected="#087B72","Below cutoff"="#345681",Excluded="#939DA6",Check="#C15423")
  # 所有个体使用相同的横轴，纵轴逐通道缩放。虚线为实验室设定的强度阈值。
  ggplot2::ggplot(curve,ggplot2::aes(period,strength))+
    ggplot2::geom_blank(ggplot2::aes(y=0))+
    ggplot2::geom_hline(yintercept=d$threshold[1],linetype="dashed",colour="#B55225",linewidth=.36)+
    ggplot2::geom_line(ggplot2::aes(colour=mark),linewidth=.47,na.rm=TRUE)+
    ggplot2::geom_point(data=peak,colour="#172E40",size=1.2,na.rm=TRUE)+
    ggplot2::scale_colour_manual(values=pal,guide="none")+
    ggplot2::facet_wrap(ggplot2::vars(panel),ncol=4,scales="free_y")+
    ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=.025))+
    ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=c(.02,.13)))+
    ggplot2::labs(x="Period (h)",y=metric_axis(2,"DD"),caption=paste0(d$group[1],"   |   ",d$file[1],
       "   |   DD ",r$sel$dd_from[i],"–",r$sel$dd_to[i],"   |   Dashed line = ",d$threshold[1],
       "     * Search boundary"))+
    ggplot2::theme_classic(base_size=opt$x_pt+1)+
    ggplot2::theme(strip.background=ggplot2::element_blank(),strip.text=ggplot2::element_text(
      face="bold",colour="#183648",size=opt$x_pt),axis.text=ggplot2::element_text(colour="#243744"),
      panel.spacing=grid::unit(1,"lines"),plot.caption=ggplot2::element_text(hjust=.5),
      plot.margin=ggplot2::margin(12,18,14,14))
}
draw_all <- function(r,fit,opt,out) {
  fig <- file.path(out,"Figures")
  dir.create(fig)
  k <- nrow(r$rate)
  scale <- max(1,opt$x_pt/10,opt$y_pt/10,opt$title_pt/11)
  mark <- if(opt$sig==4L)1 else max(1,if(opt$numbers)opt$p_pt/9 else opt$star_pt/12)
  chars <- max(nchar(r$rate$group,type="width"))
  w <- max(4.4,1.5+k*.99,.085*min(18,chars)*k+.65)*scale
  extra <- if(tilted_names(r$rate$group)) .055*chars*opt$x_pt/9 else 0
  plots <- lapply(1:2,function(j)draw_metric(fit,"DD",j,opt))
  h <- vapply(plots,function(p)max(4,3.65+.32*mark*attr(p,"levels_used"))*scale+extra,numeric(1))
  if(opt$layout!=1L)for(j in 1:2){
    write_pair(plots[[j]],file.path(fig,c("Period","Strength")[j]),w,h[j])
  }
  if(opt$layout!=2L){
    combined <- patchwork::wrap_plots(plots,ncol=2)
    write_pair(combined,file.path(fig,"Period_Strength"),w*2,max(h))
  }
  write_pair(rate_plot(r$rate,opt),file.path(fig,"Rhythmicity"),w,4.3*scale+extra)
  if(opt$spectra==1L){
    for(i in seq_along(r$specs)){
      cat("绘制频谱合图  ",r$rate$group[i],"\n",sep="")
      scale <- max(1,opt$x_pt/11)
      write_pair(spectra_plot(r,i,opt),file.path(fig,sprintf("Spectra_M%02d",i)),11.9*scale,14.5*scale)
    }
  }
}
# 重画时从逐只结果重新检验。仅输出新统计表和图，不重写原始数据、原工作簿或 Legacy。
save_data <- function(r,fit,s,out,opt,replot=FALSE){
  guide <- data.frame(Notes=c(
    "Periods are in hours. The period comparison includes retained flies passing the cutoff with a defined peak.",
    "Strength includes all valid manually retained flies. Rhythmic % = selected / valid manually retained flies.",
    "Eligibility is determined separately for each metric. Groups with n < 2 remain visible and are omitted from that test.",
    "Two eligible groups: independent two-sided t-test. In auto mode use Welch if the two-sided F-test p < 0.05, else Student.",
    "Three or more eligible groups: one-way ANOVA followed by Tukey HSD across all eligible pairs.",
    "Comparisons: p for t-tests, p_adj for Tukey, F_p for the preliminary variance test. Differences are B minus A.",
    "No p-value or symbol is assigned to untested pairs. See note. The plot_label column shows the exact annotation drawn.",
    "The display settings never change the comparison family. A blank plot_label can also mean the annotation is hidden.",
    "A dot indicates 0.05 <= p < 0.1. The cutoff for selecting a rhythmic fly is distinct from the significance level.",
    if(replot)"See the original Fourier.xlsx for individual values and spectra. Source data and Legacy were left untouched." else c(
      "Individual peak_min and peak_h describe the best match within the search range. Flat traces have no assigned period.",
      "Boundary peaks are flagged for review and retained if they pass the cutoff.",
      "S01, S02 etc. are raw spectra for all channels. Data with instrument errors are for inspection only.",
      "The legacy_row column maps each fly to the original file order in FourierResult.csv.")))
  settings <- data.frame(script="fourier_auto 1.1",ttest=opt$ttest,style=opt$style,sig=opt$sig,
      label=if(opt$numbers)"p" else "stars",scope=opt$scope,
      reference=if(opt$scope==2L)r$rate$group[opt$ref] else "",
      pairs=paste(opt$pairs,collapse=","),layout=opt$layout,preset=opt$preset,x_pt=opt$x_pt,
      y_pt=opt$y_pt,title_pt=opt$title_pt,star_pt=opt$star_pt,p_pt=opt$p_pt,width_pct=opt$width_pct,
      spectra=opt$spectra,stringsAsFactors=FALSE)
  stats <- list(Summary=fit$summary,Overall=fit$test,Comparisons=fit$pairs)
  if(replot){
    settings <- cbind(r$sel[1,c("ld","dd_from","dd_to","threshold")],settings)
    tabs <- c(stats,list(Settings=settings,Guide=guide))
  } else {
    settings <- cbind(as.data.frame(s,stringsAsFactors=FALSE),settings)
    tabs <- c(list(Rhythmicity=r$rate,Individuals=r$ind),stats,
              list(Selection=r$sel,Settings=settings,Status=r$issues,Guide=guide))
  }
  tabs <- Filter(Negate(is.null),tabs)
  for(n in setdiff(names(tabs),c("Settings","Guide"))){
    fn <- if(n=="Selection")"Fourier_selection" else n
    write_excel_csv(tabs[[n]],file.path(out,paste0(fn,".csv")))
  }
  if(replot)write_book(tabs,file.path(out,"Fourier_statistics.xlsx")) else
    write_book(c(tabs,r$specs),file.path(out,"Fourier.xlsx"))
}
report_tests <- function(fit,opt){
  for(i in seq_len(nrow(fit$test))){
    a <- fit$test[i,]
    cat(if(a$metric=="period_h")"周期" else "强度","  ",sep="")
    if(is.finite(a$p)){
      cat(a$method,"  ",a$eligible_groups,"  p = ",format.pval(a$p,digits=4),"\n",sep="")
    } else cat("未进行组间检验，原因见 Overall 表的 note 列。\n")
    if(nzchar(a$insufficient_n))cat("  仅保留描述统计  ",a$insufficient_n,"\n",sep="")
    if(opt$sig==4L || is.null(fit$pairs))next
    b <- fit$pairs[fit$pairs$metric==a$metric,,drop=FALSE]
    if(opt$scope==2L){
      ref <- fit$channels$group[opt$ref]
      b <- b[b$A==ref | b$B==ref,,drop=FALSE]
    }
    if(opt$scope==3L){
      g <- fit$channels$group
      b <- b[paste(match(b$A,g),match(b$B,g),sep="-") %in% opt$pairs,,drop=FALSE]
    }
    if(any(nzchar(b$note)))cat("  未检验的组合不画括号，原因见 Comparisons 表。\n")
    if(nrow(b) && !any(nzchar(b$plot_label)) && any(!nzchar(b$note)))
      cat("  本次显示设置下没有需要标注的比较。\n")
  }
}
read_saved <- function(path) {
  get <- function(n)openxlsx::read.xlsx(path,sheet=n,check.names=FALSE,skipEmptyRows=FALSE,
                                   skipEmptyCols=FALSE,na.strings=character())
  if(!all(c("Selection","Rhythmicity","Individuals")%in%openxlsx::getSheetNames(path)))
    ct_stop("请选原分析目录中的 Fourier.xlsx。单独的统计表不能重画。")
  sel <- get("Selection")
  rate <- get("Rhythmicity")
  d <- get("Individuals")
  k <- nrow(rate)
  if(!k||nrow(sel)!=k||!all(sel$format=="FT1")||!identical(rate$file,sel$file)||!identical(rate$group,sel$group)||anyDuplicated(sel$group)||
      !identical(d$file,rep(sel$file,each=32))||!all(d$channel==rep(1:32,k))||
      !identical(d$group,rep(sel$group,each=32))||
      !all(d$selected==(d$manual_keep & d$valid & d$passes)))ct_stop("请使用完整的 Fourier.xlsx 重画。")
  if(!all(is.finite(d$period_h)==(d$selected & is.finite(d$peak_h))) ||
     !all(is.finite(d$strength)==d$valid))ct_stop("工作簿缺少有效数据或与筛选结果不符。请使用原始 Fourier.xlsx。")
  specs <- lapply(sprintf("S%02d",seq_len(k)),get)
  for(i in seq_len(k)){
    row <- d[d$file==sel$file[i],]
    if(!identical(names(specs[[i]]),c("period_min",sprintf("Ch%02d",1:32)))||
        sum(row$selected)!=sum(rate$rhythmic[i])||sum(row$valid&row$manual_keep)!=rate$valid[i]||
        fmt_ids(which(row$selected))!=as.character(sel$fourier_keep[i]))ct_stop("重画数据与通道名单不符。")
  }
  list(ind=d,sel=sel,rate=rate,specs=specs)
}
# ---- 共同时间轴、DD 日期窗口与 LD 推断纯函数 ----
ft_window_bounds <- function(z) {
  lo <- max(vapply(z, function(d) d$t[1], numeric(1)))
  hi <- min(vapply(z, function(d) tail(d$t, 1), numeric(1)))
  list(lo = lo, hi = hi)
}
ft_day_begin <- function(lo, on_min) lo + (on_min - lo) %% 1440L
ft_day_total <- function(hi, begin) (hi + 1 - begin) %/% 1440L
ft_full_days_grid <- function(begin, total) begin - 1 + seq_len(total * 1440)
ft_guess_one <- function(d, full) {
  ii <- match(full, d$t)
  ok <- !is.na(ii) & d$status[ii] == "1"
  if (!all(d$light[ii][ok] %in% c("0", "1"))) return(NA_integer_)
  valid <- colSums(matrix(ok, 1440L))
  n <- colSums(matrix(ok & d$light[ii] == "1", 1440L))
  if (any(valid == n) || any(diff(as.integer(n > 0)) > 0)) return(NA_integer_)
  as.integer(sum(n > 0))
}
ft_guess_ld <- function(z, full) vapply(z, ft_guess_one, integer(1), full = full)
ft_dd_window <- function(begin, ld, dd_from, dd_to, z) {
  first <- begin + (ld + dd_from - 1) * 1440
  end <- begin + (ld + dd_to) * 1440
  all_end <- all(vapply(z, function(d) end %in% d$t, logical(1)))
  times <- first - 1 + seq_len(end - first + as.integer(all_end))
  list(first = first, end = end, all_end = all_end, times = times,
       first_day = ld + dd_from, last_day = ld + dd_to,
       days = dd_to - dd_from + 1,
       endpoint = if (all_end) "included" else "absent_whole_days_only")
}
ft_seen_light <- function(z, first, end) {
  vapply(z, function(d) any(d$light[d$t >= first & d$t < end & d$status == "1"] == "1",
                            na.rm = TRUE), logical(1))
}
function(path=NULL,config=NULL) {
  batch <- !is.null(config)
  if(batch&&!is.list(config))ct_stop("config 请用 list。")
  if(!interactive()&&!batch){con <- file("stdin","r");on.exit(close(con),add=TRUE)}
  ask <- function(key,label,def=""){
    if(batch)return(as.character(if(is.null(config[[key]]))def else config[[key]]))
    prompt <- paste0(label,if(nzchar(as.character(def)))paste0(" [",def,"]")," > ")
    if(interactive())s <- readline(prompt) else {
      cat(prompt);s <- readLines(con,n=1L,warn=FALSE)
      if(!length(s))ct_stop("输入已结束。")
    }
    s <- trimws(s)
    if(toupper(s)=="Q")ct_stop("已退出。")
    if(nzchar(s))s else as.character(def)
  }
  invalid <- function(msg)if(batch)ct_stop(msg)else cat(msg,"\n")
  num <- function(k,label,def,allow)repeat{
    x <- suppressWarnings(as.numeric(ask(k,label,def)))
    if(length(x)==1L&&is.finite(x)&&x%in%allow)return(as.integer(x))
    invalid(paste0("请核对“",label,"”的取值。"))
  }
  clock_input <- function(k,label,def)repeat{
    s <- gsub("：",":",ask(k,label,def),fixed=TRUE)
    if(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",s))return(clock(ct_clock(s)))
    invalid("请按 08:00 格式输入时刻。")
  }
  cat("\nFourier 节律分析 1.1  |  只分析 DD，每只果蝇单独计算。回车用默认值，Q 退出。\n",
      "选择同批 Monitor TXT 或 Channel_selection.csv。选 Fourier.xlsx 可直接重画。\n",sep="")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path))return(invisible(NULL))
  if(length(path)!=1L||!file.exists(path)||dir.exists(path))ct_stop("请选择一份文件。")
  path <- normalizePath(path,winslash="/",mustWork=TRUE)
  replot <- grepl("[.]xlsx$",path,ignore.case=TRUE)
  q <- NULL
  if(!replot){
    if(tolower(basename(path))=="channel_selection.csv"){
      chosen <- qc_selection(path)
      files <- chosen$path
      q <- chosen$q
      if(!is.null(config$groups)||!is.null(config$exclude))ct_stop("已选择确认名单，不能再指定分组或删除通道。")
    } else if(grepl("^Monitor[0-9]+.*[.]txt$",basename(path),ignore.case=TRUE)){
      files <- ct_batch(path)
    } else ct_stop("新分析请选择 Monitor TXT 或已确认的 Channel_selection.csv。")
    if(!length(files))ct_stop("目录中未找到同批 Monitor 数据。")
  }
  needs <- c(ggplot2="3.4.0",ggprism="1.0.5",openxlsx="4.2.5")
  available <- function(k)requireNamespace(k,quietly=TRUE)&&utils::packageVersion(k)>=needs[[k]]
  miss <- names(needs)[!vapply(names(needs),available,logical(1))]
  if(length(miss)){
    cat("需要安装或更新 ",paste(miss,collapse=", "),"\n")
    if(!batch&&toupper(ask("install","从 CRAN 安装？Y 安装，N 退出","Y"))=="Y")
      utils::install.packages(miss,repos="https://cloud.r-project.org")
    if(!all(vapply(miss,available,logical(1))))ct_stop("请安装依赖包并重启 R。")
  }
  if(replot){
    r <- read_saved(path)
    home <- dirname(path)
    cat("重画已有结果，保留原分组、日期和强度阈值。\n")
  } else {
    home <- dirname(files[1])
    md <- unname(tools::md5sum(files))
    if(anyNA(md)||(!is.null(q)&&!identical(tolower(md),tolower(q$md5))))ct_stop("原始文件无法核对。")
    z <- lapply(files,function(f){cat("读取 ",basename(f),"\n");ct_read(f)})
    bounds <- ft_window_bounds(z)
    lo <- bounds$lo
    hi <- bounds$hi
    cat("共同时间范围  ",ct_fmt(lo)," 至 ",ct_fmt(hi),"\n",sep="")
    setting <- function(k,def)if(!is.null(q)&&k%in%names(q))q[[k]][1] else def
    on <- clock_input("on","实验日起点／参考开灯时间",setting("on","08:00"))
    off <- clock_input("off","参考关灯时间",setting("off",clock(ct_clock(on)+720)))
    if(off==on)ct_stop("开灯和关灯时刻不能相同。")
    begin <- ft_day_begin(lo,ct_clock(on))
    total <- ft_day_total(hi,begin)
    if(total<1)ct_stop("按此起点没有完整实验日。")
    full <- ft_full_days_grid(begin,total)
    guess <- ft_guess_ld(z,full)
    defld <- if(length(unique(guess))==1&&!anyNA(guess))guess[1] else ""
    cat("共 ",total," 天。第 10 列仅供预填，LD 天数按灯控记录确认。\n",sep="")
    ld <- num("ld","从文件开头连续几天为 LD？全 DD 填 0",setting("ld",defld),0:total)
    tt <- seq_len(total)
    print(data.frame(day=tt,period=labels_day(tt,ld),start=ct_fmt(begin+(tt-1)*1440)),row.names=FALSE)
    if(ld>=total)ct_stop("所选文件没有完整的 DD 天，请核实灯控或更换文件。")
    nd <- total-ld
    cat("共 ",nd," 天 DD。以下从 DD 1 开始编号。若已经是截好的 DD 文件，请按文件内天数选择。\n",sep="")
    f <- num("dd_from","从 DD 第几天开始",min(2L,nd),seq_len(nd))
    last <- num("dd_to","到 DD 第几天结束（含当天）",nd,f:nd)
    dd <- ft_dd_window(begin,ld,f,last,z)
    first <- dd$first
    end <- dd$end
    all_end <- dd$all_end
    times <- dd$times
    cat("计算 DD ",f,"–",last,"，对应实验第 ",ld+f,"–",ld+last," 天。\n",
        ct_fmt(first)," 至 ",ct_fmt(tail(times,1)),"，每个通道 ",length(times)," 条。\n",sep="")
    if(all_end)cat("已按旧 data_sep(bin = 1) 保留真实末行。\n") else
      cat("有文件没有末尾额外一分钟。全批仅用选定整天，不补零，已在设置中记录。\n")
    if(last-f+1<3L)cat("提示：所选 DD 少于 3 天，周期估计请谨慎解释。\n")
    seen_light <- ft_seen_light(z,first,end)
    if(any(seen_light) && toupper(ask("verify_dd","选定 DD 内第 10 列出现亮灯记录，已核对实验记录确认全程 DD？Y 继续，N 退出","N"))!="Y")
      ct_stop("请先确认 LD 天数和实际灯控。")
    if(!is.null(q)){
      beyond <- any(q$start>ct_fmt(first)|q$end_inclusive<ct_fmt(end-1))
      if(beyond){
        cat("所选时段超出这份名单的复核范围。请检查新增日期的通道情况。\n")
        if(toupper(ask("extend","已核对并沿用名单？Y 沿用，N 退出","N"))!="Y")
          ct_stop("未跨时段套用名单。")
      }
      groups <- q$group
      exclude <- q$exclude
    } else {
      groups <- tools::file_path_sans_ext(basename(files))
      exclude <- rep("0",length(files))
      if(!is.null(config$groups))groups <- as.character(config$groups)
      if(!is.null(config$exclude))exclude <- as.character(config$exclude)
      if(length(groups)!=length(files)||length(exclude)!=length(files))ct_stop("组名或排除名单数量与文件数不符。")
      cat("手动分组。排除通道会保留在旧表与频谱图中，不纳入统计及达标名单。\n")
      for(i in seq_along(files)){
        repeat{
          lab <- ask(paste0("group",i),paste0(basename(files[i])," 组名"),groups[i])
          if(nzchar(lab)&&!lab%in%c(groups[seq_len(i-1)],"NA","NaN")&&
             !grepl("^[=+@-]|[[:cntrl:]]|^[0-9]+([,，、 -][0-9]+)+$",lab))break
          invalid("请填独立的组名，不要在这里粘贴删除名单。")
        }
        groups[i] <- lab
        repeat{
          ss <- ask(paste0("drop",i),paste0(lab," 删除通道，例 2,5,8-10；0 全保留"),exclude[i])
          del <- if(ss=="0")integer() else ct_delete(ss)
          if(!anyNA(del)&&length(del)<32L)break
          invalid("请输入 1–32 之间的通道号，至少保留一条。")
        }
        exclude[i] <- fmt_ids(sort(del))
      }
    }
    number <- function(key,label,def,minval)repeat{
      v <- suppressWarnings(as.numeric(ask(key,label,def)))
      if(length(v)==1L&&is.finite(v)&&v>=minval)return(v)
      invalid("请输入有效的正数。")
    }
    threshold <- number("threshold","强度阈值（大于或等于即达标）",0.08,.Machine$double.eps)
    lower <- 960L
    upper <- 1920L
    custom <- num("advanced","周期搜索  1 默认 16–32 小时  2 自定义",if(!is.null(config$min_h)||!is.null(config$max_h))2 else 1,1:2)
    if(custom==2L)repeat{
      lower <- round(number("min_h","最短周期（小时）",16,1/60)*60)
      upper <- round(number("max_h","最长周期（小时）",32,1/60)*60)
      if(is.finite(upper)&&upper>lower&&upper-lower<1048575&&upper<.Machine$integer.max)break
      invalid("周期范围须从小到大，以分钟为步长，且能写入 Excel。")
    }
    periods <- seq.int(lower,upper)
    s <- list(version="FT1",on=on,off=off,ld=ld,dd_from=f,dd_to=last,
      first_day=ld+f,last_day=ld+last,days=last-f+1,batch_start=ct_fmt(begin),
      start=ct_fmt(first),last_timestamp=ct_fmt(tail(times,1)),rows=length(times),
      endpoint=if(all_end)"included" else "absent_whole_days_only",bin_min=1,
      min_minutes=lower,max_minutes=upper,step_min=1,threshold=threshold,
      origin=if(is.null(q))"manual" else "Channel_selection.csv")
    cat("搜索范围 ",lower,"–",upper," 分钟，步长 1 分钟。达到边界时保留结果并标记复核。\n",sep="")
    print(data.frame(file=basename(files),group=groups,excluded=exclude),row.names=FALSE)
    for(i in seq_along(z)){
      st <- z[[i]]$status[match(times,z[[i]]$t)]
      bad <- sum(is.na(st)|st!="1")
      if(bad)cat("注意  ",groups[i]," 有 ",bad," 个异常或缺测分钟。为避免改变频谱，该组本次不参与主统计。请复核时间范围。\n",sep="")
    }
  }
  if(replot)groups <- r$rate$group
  k <- length(groups)
  cat("\n统计与绘图\n")
  for(i in seq_along(groups))cat(sprintf("  %d  %s\n",i,groups[i]))
  cat("周期只统计强度达标且峰位可判定的个体。强度保留人工筛选后的所有有效个体。\n",
      "每项独立检验。有效个体不足 2 只的组仍在图表中显示，不参与该项检验。\n",sep="")
  tmode <- "auto"
  if(k>=2L){
    if(k>=3L)cat("有三组及以上可比时，使用单因素 ANOVA 和 Tukey HSD，标注校正后的 p 值。\n")
    cat("仅两组可比时，默认先做双侧 F 检验。p < 0.05 用 Welch，否则用 Student。\n")
    modes <- c("auto","welch","student")
    repeat{
      id <- tolower(ask("ttest","两组双侧 t 检验  1 自动  2 固定 Welch  3 固定 Student",1))
      if(length(id)==1L && id %in% c("1","2","3",modes)){
        tmode <- if(id %in% modes)id else modes[as.integer(id)]
        break
      }
      invalid("请输入 1、2 或 3。")
    }
  }
  cat("1 柱状图加散点   2 散点图   3 柱状图（这三种显示均值 ± SEM）\n",
      "4 箱线图加散点   5 小提琴图加箱线图和散点\n",sep="")
  opt <- figure_options(list(style=num("style","图形编号",2,1:5),sig=4L,scope=1L,ref=1L,
                          pairs=character(),numbers=FALSE,ttest=tmode))
  if(k>=2L){
    cat("p < 0.001 标 ***，p < 0.01 标 **，p < 0.05 标 *，p 在 0.05 至 0.1 之间（不含 0.1）标点，其余标 ns。\n")
    opt$sig <- num("sig","显著性  1 全部含 ns  2 隐藏 ns、保留点  3 仅 p < 0.05  4 不标注",3,1:4)
    if(opt$sig!=4L){
      opt$numbers <- num("label","标注  1 星号  2 具体 p 值",1,1:2)==2L
      if(k>2L){
        cat("以下只决定图上显示哪些比较。检验范围和校正方法保持不变。\n")
        opt$scope <- num("scope","图中比较  1 全部组合  2 只和指定组比  3 自选组合",if(k>5L)2 else 1,1:3)
        if(opt$scope==2L){
          opt$ref <- num("ref",paste0("参照组编号（1–",k,"）"),1,seq_len(k))
          cat("只标注与 ",groups[opt$ref]," 的比较。若该组样本不足，不替换为其他组。\n",sep="")
        }
        if(opt$scope==3L)repeat{
          opt$pairs <- pair_codes(ask("pairs","输入组号组合，例如 1-2,1-3","1-2"),k)
          if(length(opt$pairs))break
          invalid(paste0("每对请填两个不同的组号（1–",k,"），如 1-2,2-3。"))
        }
      }
    }
  }
  opt$layout <- num("layout","周期和强度图  1 合图  2 每项单独一张  3 两种都保存",2,1:3)
  if(opt$layout!=2L && !requireNamespace("patchwork",quietly=TRUE)){
    if(!batch && toupper(ask("install_layout","合图需要 patchwork，从 CRAN 安装？Y 安装，N 仅保存单图","Y"))=="Y")
      utils::install.packages("patchwork",repos="https://cloud.r-project.org")
    if(!requireNamespace("patchwork",quietly=TRUE)){
      if(batch)ct_stop("合图请安装 patchwork，或设置 layout=2 单独出图。")
      cat("未加载 patchwork，本次仅保存单图。\n")
      opt$layout <- 2L
    }
  }
  opt$preset <- num("preset","版式  1 标准  2 放大  3 自定义字号和柱宽",1,1:3)
  if(opt$preset==2L){
    opt$x_pt <- 12
    opt$y_pt <- 12
    opt$title_pt <- 14
    opt$star_pt <- 18
    opt$p_pt <- 11
  }
  size_value <- function(key,label,def,lo,hi)repeat{
    v <- suppressWarnings(as.numeric(ask(key,label,def)))
    if(length(v)==1L && is.finite(v) && v>=lo && v<=hi)return(v)
    invalid(sprintf("请输入 %g 至 %g 之间的数字，可以用小数。",lo,hi))
  }
  if(!is.null(config[["pt"]])){
    opt$x_pt <- opt$y_pt <- size_value("pt","原版字号",10,8,18)
    opt$title_pt <- opt$x_pt+1
  }
  adjust <- function(key,label,lo=6,hi=22){
    if(opt$preset==3L || !is.null(config[[key]]))opt[[key]] <<- size_value(key,label,opt[[key]],lo,hi)
  }
  adjust("x_pt","横轴组名和样本量字号（6–22 pt）")
  adjust("y_pt","纵轴刻度字号（6–22 pt）")
  adjust("title_pt","纵轴指标名和单位字号（6–22 pt）")
  if(opt$sig!=4L){
    if(opt$numbers)adjust("p_pt","p 值字号（6–22 pt）")
    else adjust("star_pt","星号、点及 ns 字号（6–30 pt）",6,30)
  }
  adjust("width_pct","柱宽占自动宽度的百分比（60–130，100 为自动）",60,130)
  cat(sprintf("组名 %g pt，刻度 %g pt，纵轴名称 %g pt，柱宽 %g%%。",opt$x_pt,opt$y_pt,opt$title_pt,opt$width_pct))
  if(opt$sig!=4L)cat(sprintf("显著性标注 %g pt。",if(opt$numbers)opt$p_pt else opt$star_pt))
  cat("\n")
  opt$spectra <- num("spectra","个体频谱合图  1 每台一张，含所有通道  2 跳过",1,1:2)
  if(toupper(ask("confirm","确认生成？Y 继续，N 退出","Y"))!="Y")return(invisible(NULL))
  dest <- file.path(home,paste0(if(replot)"Fourier_redraw_" else "Fourier_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  out <- dest
  id <- 1L
  while(file.exists(out)){id <- id+1L;out <- paste0(dest,"_",id)}
  if(!dir.create(out))ct_stop("无法创建结果目录。")
  cat("结果目录  ",out,"\n",sep="")
  if(!replot)r <- run_all(z,files,md,groups,exclude,s,out,times,periods)
  fit <- make_fit(r,opt$ttest)
  if(!is.null(fit$pairs))fit$pairs$plot_label <- plot_labels(fit$pairs,groups,opt)
  save_data(r,fit,if(replot)NULL else s,out,opt,replot)
  print(r$rate[,c("group","retained","valid","rhythmic","percent","boundary","status")],row.names=FALSE)
  cat("周期统计使用达标且峰位可判定的保留个体，强度统计使用全部有效保留个体。\n")
  if(any(r$rate$boundary>0))cat("有保留个体的峰位落在搜索边界，请查看 Individuals 的 boundary 列。\n")
  if(any(r$rate$status!="ok"))cat("部分记录不完整。请核对 Status 表，异常组的比例留空。\n")
  report_tests(fit,opt)
  draw_all(r,fit,opt,out)
  if(!replot)cat("完成。运行 wplot_auto() 时可选择本次的 Fourier_selection.csv。\n") else cat("重画完成。新统计表见 Fourier_statistics.xlsx，原工作簿和 Legacy 未改动。\n")
  if(!batch&&interactive()&&.Platform$OS.type=="windows")try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(list(folder=out,selection=r$sel,individuals=r$ind,rate=r$rate,summary=fit$summary,
                 overall=fit$test,comparisons=fit$pairs))
}
})
message("已加载 fourier_auto() 1.1  |  DD 节律分析")
