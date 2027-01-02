# 1.8  可直接选择 actgraph_auto() 已确认的 Channel_selection.csv，复用分组和删通道名单。
# 连续曲线重画需保留同一目录的 Continuous_activity、sleep、info 和 settings 四份 CSV。
# 连续曲线 1.8 | 重画或补存 Excel 时选 Continuous_activity.csv。
# DAM 1.8 | 连续多日 LD / DD 活动与睡眠曲线 | UTF-8 | R 4.1+
# 免加载其他脚本。在 RStudio 点 Source 后，在 Console 输入 continuous_auto() 开始。
# 弹窗选择本批任一 Monitor TXT。导出 1 合图、2 每项单图、3 两种都保存。
# 原始文件只读。仅公开 continuous_auto()，其他函数保存在内部环境。
# 核心算法（读取校验、ct_days、ct_rest、ct_sum、ct_sem、ct_old、ct_compute）在
# 阅读并核对原版 1.8 行为的基础上重新实现，保持计算口径与旧版兼容；绘图、导出、
# 旧表重画和交互流程沿用原项目实现。

local({
  target <- parent.env(environment())

  # 连续多日活动与睡眠
  ct <- local({
ct_colours <- c("#0072B2","#D55E00","#009E73","#B95C95","#222222","#E69F00","#56B4E9")

ct_read <- function(path) {
  # DAM Monitor 文本为 42 列制表符分隔：前 10 列记录信息，第 11–42 列为 32 个通道。
  # 日期解析不依赖系统区域设置，兼容 23 Nov 26 与 ISO 日期。
  parse_dates <- function(s) {
    u <- unique(s)
    parse_one <- function(x) {
      x <- trimws(x)
      if (grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}$", x))
        return(gsub("/", "-", x, fixed = TRUE))
      p <- strsplit(x, "[-/[:space:]]+")[[1]]
      if (length(p) != 3L || !grepl("^[0-9]{1,2}$", p[1]) ||
          !grepl("^([0-9]{2}|[0-9]{4})$", p[3])) return(NA_character_)
      m <- match(tolower(substr(p[2], 1, 3)), tolower(month.abb))
      yr <- as.integer(p[3]) + if (nchar(p[3]) == 2) 2000L else 0L
      sprintf("%04d-%02d-%02d", yr, m, as.integer(p[1]))
    }
    iso <- vapply(u, parse_one, character(1))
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
  # DAMSystem3 手册第 6–7 页：第 4 列为整机状态，只有 "1" 表示成功读取。
  status <- d[[4]]
  status[is.na(status)] <- "(missing)"
  valid <- status == "1"
  if (anyNA(d[, 2:3]) || any(!tolower(d[[8]][valid]) %in% "ct"))
    fail("日期、时间缺失或有效记录不属于 Ct 活动计数格式。")
  if (any(!grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:00$", d[[3]])))
    fail("需要分钟级时间，例如 08:00:00。")
  dates <- parse_dates(d[[2]])
  if (anyNA(dates)) fail("日期格式无法识别。示例为 23 Nov 26。")
  # 以绝对整数分钟检查时间轴，不受计算机时区与夏令时影响。
  clock <- d[[3]]
  mins <- as.numeric(dates) * 1440 + 60 * as.numeric(sub(":.*", "", clock)) +
    as.numeric(sub("^[0-9]+:([0-9]+):00$", "\\1", clock))
  step <- diff(mins)
  if (any(step <= 0)) fail("时间戳重复或倒序，请核对原始记录。")
  if (!length(step) || any(step != 1)) fail("需要连续的一分钟数据，有时间缺口时请先核对记录。")
  raw <- as.matrix(d[, 11:42])
  x <- matrix(suppressWarnings(as.numeric(raw)), ncol = 32L)
  invalid_count <- !is.finite(x) | x < 0 | x != floor(x)
  bad <- which(valid & invalid_count, arr.ind = TRUE)
  if (nrow(bad)) fail(sprintf("第 %d 条记录、通道 %d 计数缺失或异常。请核对，不会自动补零。",
                              bad[1, 1], bad[1, 2]))
  # 非数值和非法计数不补零，记为缺失；异常状态行的可读原计数另存于 original。
  if (any(invalid_count)) x[invalid_count] <- NA_real_
  original <- x
  if (any(!valid)) x[!valid, ] <- NA_real_
  list(file = basename(path), t = mins, x = x, light = d[[10]], date = d[[2]], clock = d[[3]],
       original = original, metadata = d[, 1:10, drop = FALSE],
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
ct_days <- function(z, on) {
  ct_check(z)
  t <- z[[1]]$t
  # 从第一个等于参考开灯时刻的分钟起，按 1440 分钟切分完整实验日。
  first <- which(t %% 1440 == ct_clock(on))[1]
  if (is.na(first) || length(t) - first + 1 < 1440)
    ct_stop("按此起点无法截取完整的 24 小时。")
  days <- (length(t) - first + 1L) %/% 1440L
  rows <- first - 1L + seq_len(1440L * days)
  # 第 10 列只用于预填“全文开头连续 LD 天数”，用户的灯控计划优先。
  infer_ld <- function(d) {
    good <- d$status[rows] == "1"
    if (!all(d$light[rows][good] %in% c("0", "1"))) return(NA_integer_)
    light_on <- good & d$light[rows] == "1"
    day_light <- colSums(matrix(light_on, 1440L))
    day_observed <- colSums(matrix(good, 1440L))
    # 某天全无有效记录或反转为先 DD 后 LD 时，无法可靠推断，交给用户填写。
    if (any(day_light == day_observed) || any(diff(as.integer(day_light > 0)) > 0))
      return(NA_integer_)
    sum(day_light > 0L)
  }
  known <- vapply(z, infer_ld, integer(1))
  list(days = days, start = first,
       ld = if (length(unique(known)) == 1L) known[1] else NA_integer_)
}
# 与 LD 统一版 DAMrestcalc 一致：连续静止 5 分钟判为睡眠。
# 本实现依据原版已核对的输入输出行为重新推导，不直接沿用原循环代码。
# 每分钟状态由上一分钟递推：p_i = (p_{i-1} 且本分钟为 0) 或
# (非 p_{i-1} 且本分钟起连续 5 分钟含本分钟的活动和为 0)。
# 记录起始的初始状态 p_0 视为静止；末尾补 5 个零只参与窗口判断，不写入数据。
# 按通道独立处理，整段连续，跨分箱、跨天和 LD 转 DD 时都不重置状态。
ct_rest <- function(x) {
  n <- nrow(x)
  m <- ncol(x)
  if (n == 0L || m == 0L) return(matrix(FALSE, n, m))
  rest_without_na <- function(v) {
    padded <- rbind(v, matrix(0, 5L, m))
    i <- seq_len(n)
    # 当前分钟到其后第 4 分钟（末尾补零）的活动计数窗口和。
    ahead <- padded[i, , drop = FALSE] + padded[i + 1L, , drop = FALSE] +
      padded[i + 2L, , drop = FALSE] + padded[i + 3L, , drop = FALSE] +
      padded[i + 4L, , drop = FALSE]
    zero_now <- v == 0
    zero_window <- ahead == 0
    state <- matrix(FALSE, n, m)
    for (j in seq_len(m)) {
      zj <- zero_now[, j]
      sj <- zero_window[, j]
      # 四种状态转移：(z,s)=(1,1) 置为睡眠，(1,0) 保持，(0,0) 置为清醒，(0,1) 取反。
      # 将置位/复位位置视为锚点，锚点之间只需统计取反次数（奇偶性）即可还原整列。
      set_one <- zj & sj
      set_zero <- !zj & !sj
      toggle <- !zj & sj
      anchor <- set_one | set_zero
      last_anchor <- cummax(ifelse(anchor, i, 0L))
      toggles <- c(0L, cumsum(toggle))
      base <- c(TRUE, set_one)[last_anchor + 1L]
      parity <- ((toggles[i + 1L] - toggles[last_anchor + 1L]) %% 2L) == 1L
      state[, j] <- base != parity
    }
    state
  }
  if (anyNA(x)) {
    # NA 分钟分别按“有活动(1)”和“无活动(0)”两种边界各判定一次；
    # 缺失分钟本身保留 NA，其余实测分钟仅在两种假设结论一致时保留判定。
    gap <- is.na(x)
    with_one <- x
    with_one[gap] <- 1
    with_zero <- x
    with_zero[gap] <- 0
    rest_one <- rest_without_na(with_one)
    rest_zero <- rest_without_na(with_zero)
    rest_one[gap | rest_one != rest_zero] <- NA
    return(rest_one)
  }
  rest_without_na(x)
}
# 按固定宽度 b 对连续分钟分箱求和，第一维为时间段、第二维为通道。
# 任一窗口内含 NA 时该窗口该通道保留 NA（不启用 na.rm），与旧版 colSums 口径一致。
ct_sum <- function(x, b) {
  stopifnot(nrow(x) %% b == 0)
  bins <- nrow(x) %/% b
  if (bins == 0L) return(matrix(numeric(0), nrow = 0L))
  if (b == 1L) {
    out <- x + 0
    dimnames(out) <- NULL
    return(out)
  }
  out <- matrix(0, nrow = bins, ncol = ncol(x))
  for (k in seq_len(bins)) {
    rows <- (k - 1L) * b + seq_len(b)
    out[k, ] <- colSums(x[rows, , drop = FALSE])
  }
  out
}
# 逐行计算组内个体（各通道）的样本标准误：sqrt(Σ(x-mean)^2 / (m*(m-1)))。
# 组内个体是统计单位；单通道无法估计组内变异，返回 NA；含 NA 的行传播为 NA。
ct_sem <- function(x) {
  m <- ncol(x)
  if (m < 2L) return(rep(NA_real_, nrow(x)))
  centered <- x - rowMeans(x)
  sqrt(rowSums(centered^2) / ((m - 1) * m))
}
# Legacy 旧格式：第 1 分钟单独成行，从第 2 分钟起每 b 分钟分箱；时间标签取窗口末分钟。
# 活动量先对每个通道把“最后一条非零/缺失之后”的末尾连续零置为 NA（无法确认是否仍存活），
# 再用筛选后保留的通道求均值；睡眠量用未做末尾零处理的原始计数计算，保留 32 通道明细。
ct_old <- function(x, b, keep = seq_len(ncol(x))) {
  n <- nrow(x)
  nc <- ncol(x)
  tail_na <- x
  if (n > 0L && nc > 0L) {
    last_observed <- vapply(seq_len(nc), function(j) {
      pos <- which(is.na(x[, j]) | x[, j] != 0)
      if (length(pos)) max(pos) else 0L
    }, integer(1))
    for (j in seq_len(nc)) {
      if (last_observed[j] < n)
        tail_na[(last_observed[j] + 1L):n, j] <- NA_real_
    }
  }
  # 保持旧版结构：首行原样输出，后续只用完整窗口；无额外末行时最后不完整窗口舍弃。
  legacy_bins <- function(y) {
    complete <- (nrow(y) - 1L) %/% b
    rbind(y[1, , drop = FALSE],
          ct_sum(y[1L + seq_len(complete * b), , drop = FALSE], b))
  }
  all_activity <- legacy_bins(tail_na)
  all_sleep <- legacy_bins(ct_rest(x))
  activity_kept <- all_activity[, keep, drop = FALSE]
  sleep_kept <- all_sleep[, keep, drop = FALSE]
  activity_mean <- rowMeans(activity_kept, na.rm = TRUE)
  activity_mean[is.nan(activity_mean)] <- NA_real_
  list(activity = activity_mean,
       sleep = rowMeans(sleep_kept),
       n = rowSums(!is.na(activity_kept)),
       all_activity = all_activity,
       all_sleep = all_sleep)
}
# 核心计算流程：识别完整实验日与 LD/DD 时段 -> 截取分析天数 -> 主分析分箱统计
# （活动量、睡眠分钟数、组均值、组内 SEM）-> 生成宽表与 Legacy 旧格式明细。
# 主分析按左闭右开的时间段起点分箱，跨分箱/跨天/跨 LD-DD 的 5 分钟静止状态由 ct_rest 统一处理。
ct_compute <- function(z, groups, exclude, bin_min = 30, ld_days = NULL, on = "08:00",
                       off = "20:00", start_day = 1, end_day = NULL) {
  # ---- 1. 完整日、天数与参数校验 ----
  span <- ct_days(z, on)
  if (is.null(end_day)) end_day <- span$days
  if (is.null(ld_days)) ld_days <- span$ld
  if (length(ld_days) != 1L || is.na(ld_days) || !ld_days %in% 0:span$days)
    ct_stop("请根据灯控记录指定全文件开头连续的 LD 天数。")
  if (!start_day %in% seq_len(span$days) || !end_day %in% start_day:span$days)
    ct_stop("所选天数超出完整记录。")
  if (!bin_min %in% c(1, 5, 10, 15, 20, 30, 60, 120))
    ct_stop("分箱可选 1、5、10、15、20、30、60、120 分钟。")
  if (length(groups) != length(z) || anyNA(groups) || anyDuplicated(groups) ||
      any(!nzchar(trimws(groups))) || length(exclude) != length(z))
    ct_stop("每个 TXT 需对应唯一组名和一份通道名单。")
  light <- (ct_clock(off) - ct_clock(on)) %% 1440L
  if (ld_days > 0 && !light) ct_stop("开灯和关灯时间不能相同。")
  days <- start_day:end_day
  tags <- ifelse(days <= ld_days, paste0("LD ", days), paste0("DD ", days - ld_days))
  # ---- 2. 分析窗口时间轴与异常记录定位 ----
  rows <- span$start - 1L + (start_day - 1L) * 1440L + seq_len(length(days) * 1440L)
  tm <- z[[1]]$t[rows]
  stamp <- tm[seq.int(1L, length(tm), bin_min)]
  m <- stamp - tm[1]
  issues <- ct_issues(z, rows, bin_min)
  extra <- max(rows) + 1L
  has_extra <- extra <= length(z[[1]]$t)
  legacy_rows <- if (has_extra) c(rows, extra) else rows
  legacy_idx <- legacy_rows[seq.int(1L, length(legacy_rows), bin_min)]
  date <- data.frame(date = z[[1]]$date[legacy_idx], time = z[[1]]$clock[legacy_idx])
  old <- list(activity = date, sleep = date, n = date)
  detail <- vector("list", length(z))
  legacy_issues <- ct_issues(z, legacy_rows)
  legacy_note <- "Separate files with original first row and shifted bins."
  if (!is.null(legacy_issues)) {
    pos <- match(legacy_issues$time, ct_fmt(z[[1]]$t[legacy_rows]))
    row_id <- 1L + ceiling((pos - 1L) / bin_min)
    legacy_issues$legacy_row <- ifelse(row_id <= length(legacy_idx), row_id, NA_integer_)
    legacy_issues$legacy_time <- ct_fmt(z[[1]]$t[legacy_idx])[row_id]
    legacy_note <- "Raw counts retained regardless of status. See Legacy/Legacy_status.csv."
  }
  if (!has_extra && bin_min > 1L)
    legacy_note <- paste(legacy_note, "No extra end row. Incomplete last bin omitted.")
  info <- data.frame(group = groups,
                     file = vapply(z, function(a) a$file, character(1)),
                     n = integer(length(groups)), excluded = exclude,
                     kept = "", zero_channels = "",
                     stringsAsFactors = FALSE, row.names = NULL)
  dat <- vector("list", length(z))
  # ---- 3. 逐文件筛选通道并计算主分析/旧格式对照 ----
  for (j in seq_along(z)) {
    drop <- if (exclude[j] == "0") integer() else ct_delete(exclude[j])
    keep <- setdiff(1:32, drop)
    if (anyNA(drop) || !length(keep)) ct_stop(groups[j], " 的删除名单不合法。")
    x <- z[[j]]$x[rows, keep, drop = FALSE]
    info$n[j] <- length(keep)
    info$kept[j] <- paste(keep, collapse = ",")
    info$zero_channels[j] <- paste(keep[ct_quiet(x)], collapse = ",")
    if (nzchar(info$zero_channels[j]))
      warning(sprintf("%s 的通道 %s 在有效记录中全为零，请复核。",
                      groups[j], info$zero_channels[j]))
    a <- ct_sum(x, bin_min)
    s <- ct_sum(ct_rest(x), bin_min)
    if (!any(complete.cases(a)) || !any(complete.cases(s)))
      ct_stop(z[[j]]$file, " 所选范围没有足够的完整时段，请核对记录或重选天数。")
    dat[[j]] <- data.frame(group = groups[j], n = length(keep),
                           hour = (m + bin_min / 2) / 60,
                           activity = rowMeans(a), activity_sem = ct_sem(a),
                           sleep = rowMeans(s), sleep_sem = ct_sem(s))
    one <- ct_old(z[[j]]$original[legacy_rows, , drop = FALSE], bin_min, keep)
    for (nm in names(old)) old[[nm]][[j + 2L]] <- one[[nm]]
    meta <- z[[j]]$metadata[legacy_idx, , drop = FALSE]
    detail[[j]] <- list(Active = cbind(meta, one$all_activity),
                        sleep = cbind(meta, one$all_sleep))
  }
  for (nm in names(old)) names(old[[nm]])[seq_along(groups) + 2L] <- groups
  # 宽表每行一个时间段；时间为仪器当地钟表数值，按 UTC 原样保存，无时区换算。
  wide <- function(name) {
    d <- data.frame(Start = ct_time(stamp))
    for (j in seq_along(dat)) d[[j + 1L]] <- dat[[j]][[name]]
    for (j in seq_along(dat)) d[[length(dat) + j + 1L]] <- dat[[j]][[paste0(name, "_sem")]]
    names(d) <- c("Start", groups, paste0(groups, " SEM"))
    if (anyDuplicated(c(names(d), "Day", "Phase", "End")))
      ct_stop("组名重复或与表头冲突。")
    d$Day <- tags[m %/% 1440L + 1L]
    d$Phase <- ifelse(days[m %/% 1440L + 1L] > ld_days, "DD",
                      ifelse(m %% 1440 >= light, "D",
                             ifelse(m %% 1440 + bin_min <= light, "L", "L/D")))
    d$End <- ct_time(stamp + bin_min)
    d
  }
  activity_wide <- wide("activity")
  sleep_wide <- wide("sleep")
  # 参数表说明算法口径、时间约定与 Legacy 处理；含异常记录时追加缺测说明。
  settings <- data.frame(
    Item = c("Start", "End (exclusive)", "Day range", "LD days in full file",
             "Reference onset", "Lights off (LD)", "Bin (min)", "Sleep rule",
             "Group statistics", "Time convention", "Legacy CSV"),
    Value = c(ct_fmt(tm[1]), ct_fmt(tail(tm, 1) + 1),
              paste(start_day, end_day, sep = " - "), ld_days, on, off, bin_min,
              "DAMrestcalc, 5 min. Rest at start, zero lookahead at end.",
              "Across channels, mean and SEM. Zeros retained. No averaging across days.",
              "Start inclusive, end exclusive. Each point plotted at bin midpoint.",
              legacy_note))
  if (!is.null(issues)) {
    settings <- rbind(settings,
      data.frame(Item = "Invalid monitor status",
                 Value = "Blank incomplete bins per group. No interpolation or zero filling."),
      data.frame(Item = "Sleep near missing data",
                 Value = "Blank if any selected channel has an uncertain sleep minute."))
  }
  fit <- list(data = do.call(rbind, dat), activity = activity_wide, sleep = sleep_wide,
              info = info, b = bin_min, tags = tags, light = light / 60,
              ld = sum(days <= ld_days), old = old, settings = settings)
  if (!is.null(issues)) fit$issues <- issues
  fit$legacy_detail <- detail
  fit$legacy_issues <- legacy_issues
  fit$legacy_short <- !has_extra && bin_min > 1L
  fit
}


# 参考 Revel et al. (2025) Fig. 3, doi:10.1098/rsos.250764 及 ggetho::stat_ld_annotations。
# DD 始终恒暗。以下区段只是按原 LD 时间表每 24 h 投影的参考线，不用于计算 CT、睡眠或节律周期。
# 可在这里更换背景色，顺序依次为投影白天和投影黑夜。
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

# 新分析和旧表重画共用此处的版式。只调整图层，不修改数值和时间。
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
    msg <- sprintf("%s  请输入 %g 到 %g 之间的%s。",label,lo,hi,if(whole)"整数" else "数值")
    if(!is.null(config))stop(msg,call.=FALSE)
    cat(msg,"\n")
  }
}
curve_options <- function(ask,config=NULL,ct=FALSE,dd=FALSE,replot=FALSE){
  getnum <- function(...)curve_number(ask,config,...)
  layout <- getnum("layout","输出  1 合图  2 每项单独一张  3 两种都保存",1,1,3,TRUE)
  preset <- getnum("preset","版式  1 标准  2 放大  3 自定义字号、线宽和 SEM 色带",1,1,3,TRUE)
  look <- curve_default(ct,preset==2L)
  adjust <- function(k,label,lo=6,hi=20){
    if(preset==3L || !is.null(config[[k]]))look[[k]] <<- getnum(k,label,look[[k]],lo,hi)
  }
  adjust("x_pt","横轴刻度（6–20 pt）")
  adjust("y_pt","纵轴刻度（6–20 pt）")
  adjust("title_pt","横纵轴名称及单位（6–20 pt）")
  adjust("legend_pt","组名和样本量（6–20 pt）")
  if(ct)adjust("day_pt","上方 LD / DD 天数（6–20 pt）")
  adjust("line_pct","曲线粗细（50–250%，100 为原版）",50,250)
  adjust("band_pct","SEM 色带深浅（0–300%，0 隐藏，100 为原版）",0,300)
  if(replot){
    label <- paste0("背景  1 全部  2 浅黄灰  3 黑白条",if(dd)"  4 DD 分色  5 DD 灰黑条" else "")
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
  stop("无法在原结果目录内创建新文件夹，请检查写入权限。",call.=FALSE)
}
curve_done <- function(dest){
  cat("\n重画完成。原图和原表已保留。\n新结果文件夹  ",dest,"\n",sep="")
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
  if(length(colours)<n) ct_stop("请为每个组指定一种颜色。")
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
  # 两个面板共享时间轴和分组颜色。
  draw <- function(name,top) {
    a <- d
    a$value <- a[[name]]
    se <- a[[paste0(name,"_sem")]]
    a$lo <- a$value-se
    a$hi <- a$value+se
    # 极值处也按实际的 mean ± SEM 绘制。只有一个个体时不画该组的区间。
    ybreak <- if(top) pretty(c(0,max(1,a$value,a$hi,na.rm=TRUE)),n=5) else
      seq(0,fit$b,length.out=if(fit$b%%6==0) 7 else 6)
    # 明暗条和日期标签不参与纵轴定标，轴线到最高刻度结束。
    peak <- max(0,a$value,a$hi,na.rm=TRUE)
    if(peak>max(ybreak)+1e-7) ybreak <- pretty(c(0,peak),n=5)
    has_cap <- "cap" %in% names(formals(ggplot2::guide_axis))
    axis_guide <- if(has_cap)ggplot2::guide_axis(cap="upper") else "axis"
    ymax <- max(ybreak,a$hi,na.rm=TRUE)
    if(ymax<=0) ymax <- 1
    ymax <- ymax*1.04
    ylab <- if(top) sprintf("Activity (counts / %d min)",fit$b) else sprintf("Sleep time (min / %d min)",fit$b)
    # 将缺口前后拆为不同线段，均值曲线和 SEM 色带都不跨过缺测时段。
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
  if (length(layout)!=1L || !layout %in% 1:3) stop("输出方式请选择 1、2 或 3。", call.=FALSE)
  types <- c(if(layout!=2L)"combined", if(layout!=1L)c("activity","sleep"))
  styles <- c("paper","reference",if(ct_has_dd(fit)) c("DD_bar","DD"))
  if(look$background!=1L){
    choice <- c("all","reference","paper","DD","DD_bar")[look$background]
    if(!choice %in% styles)ct_stop("当前时段不支持所选 DD 背景。")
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
    if(preview && v==tail(styles,1L))tryCatch(print(fig),error=function(e) message("请打开文件夹中的 PNG 查看大图。"))
  }
  invisible(fig)
}

# 优先使用本次实际导出的浅色图。仅导出单图时，活动和睡眠上下排列。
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
  # Excel 的默认行高为 15 磅。为上下两图留出两行空隙。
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
      label <- if(split)c("活动","睡眠")[i] else "合图"
      msg <- paste0(label,"预览图不可用，数值见活动和睡眠工作表。")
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
# 重画与补存工作簿共用 CSV 读取和核对逻辑。
ct_read_saved <- function(path) {
  out <- dirname(normalizePath(path,winslash="/",mustWork=TRUE))
  csv_path <- function(key)file.path(out,paste0("Continuous_",key,".csv"))
  read_tab <- function(key) {
    f <- csv_path(key)
    if(!file.exists(f))ct_stop("重画或补存所需的文件不全。请把同一次分析的 activity、sleep、info、settings 四份 CSV 放在一起。缺少 ",basename(f),"。")
    z <- utils::read.csv(f,check.names=FALSE,colClasses="character",na.strings=character(),
                         fileEncoding="UTF-8-BOM",comment.char="",fill=FALSE)
    if(!nrow(z) || anyDuplicated(names(z)))ct_stop(basename(f)," 表格为空或表头有重复。")
    z
  }
  info <- read_tab("info")
  settings <- read_tab("settings")
  if(!all(c("group","file","n","kept") %in% names(info)) ||
     !all(c("Item","Value") %in% names(settings)) || anyDuplicated(info$group))
    ct_stop("通道表或参数表格式不符。请选择同一份连续曲线结果中的原始 CSV。")
  info$n <- suppressWarnings(as.integer(info$n))
  b <- as.numeric(settings$Value[settings$Item=="Bin (min)"])
  if(!all(info$n %in% 1:32) || length(b)!=1L || !b %in% c(1,5,10,15,20,30,60,120))
    ct_stop("通道数或分箱参数无效，请核对原始结果。")
  expected <- c("Start",info$group,paste0(info$group," SEM"),"Day","Phase","End")
  read_curve <- function(key) {
    z <- read_tab(key)
    if(!identical(names(z),expected))ct_stop(basename(csv_path(key))," 的组名或顺序与通道表不一致。")
    for(k in c("Start","End")){
      z[[k]] <- as.POSIXct(z[[k]],format="%Y-%m-%d %H:%M",tz="UTC")
      if(anyNA(z[[k]]))ct_stop("日期格式有误，请使用程序原先生成的 CSV。")
    }
    for(j in seq.int(2L,ncol(z)-3L)){
      x <- z[[j]]
      x[x %in% c("NA","NaN")] <- ""
      y <- suppressWarnings(as.numeric(x))
      if(any(!is.finite(y) & nzchar(x)))ct_stop("无效数值。请核对 ",basename(csv_path(key))," 的 ",names(z)[j]," 列。")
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
    ct_stop("两张曲线表或参数表的时间范围不一致，请核对同一结果目录的 CSV。")
  fit <- list(activity=a,sleep=s,info=info,settings=settings,b=b,tags=tags)
  if(file.exists(csv_path("status"))){
    fit$issues <- read_tab("status")
    if("line" %in% names(fit$issues))fit$issues$line <- as.integer(fit$issues$line)
  } else if("Invalid monitor status" %in% settings$Item){
    message("原运行存在异常记录，但未找到 Continuous_status.csv。主表缺测值继续留空。")
  }
  fit
}
# 从导出的组均值、SEM 和钟表时刻恢复作图数据。保留原始日编号和半个分箱的偏移。
ct_restore_plot <- function(fit){
  a <- fit$activity
  s <- fit$sleep
  b <- fit$b
  tags <- fit$tags
  settings <- fit$settings
  setting <- function(k){
    v <- settings$Value[settings$Item==k]
    if(length(v)!=1L || !nzchar(v))ct_stop("Continuous_settings.csv 缺少或重复参数 ",k,"。")
    v
  }
  on <- ct_clock(setting("Reference onset"))
  off <- ct_clock(setting("Lights off (LD)"))
  light <- (off-on)%%1440
  if(ct_clock(format(a$Start[1],"%H:%M",tz="UTC"))!=on)
    ct_stop("曲线起点与参数表的参考开灯时间不一致，请核对原始导出表。")
  whole_ld <- suppressWarnings(as.numeric(setting("LD days in full file")))
  dr <- suppressWarnings(as.numeric(strsplit(setting("Day range"),"-",fixed=TRUE)[[1]]))
  if(!is.finite(whole_ld) || whole_ld<0 || whole_ld!=floor(whole_ld) ||
     length(dr)!=2 || any(!is.finite(dr)) || any(dr<1 | dr!=floor(dr)) || diff(dr)+1!=length(tags))
    ct_stop("请核对 Continuous_settings.csv 中的天数范围和 LD 天数。")
  days <- dr[1]+seq_along(tags)-1
  expected <- ifelse(days<=whole_ld,paste0("LD ",days),paste0("DD ",days-whole_ld))
  if(!identical(tags,expected) || !identical(a$Day,rep(tags,each=1440/b)))
    ct_stop("曲线的 LD / DD 日期与参数表不一致。请使用同一次分析的文件。")
  fit$ld <- sum(days<=whole_ld)
  fit$light <- light/60
  mins <- (seq_len(nrow(a))-1L)*b
  local_min <- mins%%1440
  phase <- ifelse(mins>=1440*fit$ld,"DD",
                  ifelse(local_min>=light,"D",ifelse(local_min+b<=light,"L","L/D")))
  if(!identical(a$Phase,phase))ct_stop("光暗时段与参数不符，请检查曲线和参数表是否来自同一次分析。")
  ng <- nrow(fit$info)
  fit$data <- do.call(rbind,lapply(seq_len(ng),function(j){
    n <- fit$info$n[j]
    g <- fit$info$group[j]
    keep <- suppressWarnings(as.integer(strsplit(fit$info$kept[j],",",fixed=TRUE)[[1]]))
    if(!nzchar(g) || length(keep)!=n || anyDuplicated(keep) || any(!keep %in% 1:32))
      ct_stop("通道名单与样本量不符，请检查 Continuous_info.csv。")
    d <- data.frame(group=g,n=n,hour=(mins+b/2)/60,activity=a[[1+j]],activity_sem=a[[1+ng+j]],
                    sleep=s[[1+j]],sleep_sem=s[[1+ng+j]],stringsAsFactors=FALSE)
    if(any(d$activity<0 | d$sleep<0 | d$sleep>b+1e-7 | d$sleep_sem<0 | d$activity_sem<0,na.rm=TRUE))
      ct_stop(g," 的数值超出范围，请检查活动和睡眠表。")
    for(k in c("activity","sleep")){
      se <- d[[paste0(k,"_sem")]]
      if(any(is.na(se)!=(is.na(d[[k]]) | n==1L)))ct_stop(g," 组均值和 SEM 的缺测位置不一致。")
    }
    d
  }))
  fit
}
ct_saved <- function(path,ask,config=NULL){
  act <- curve_number(ask,config,"action","旧结果  1 只重画  2 重画并另存带新图的 Excel  3 仅补存 Excel",1,1,3,TRUE)
  ct_packages(act!=1L)
  if(act==3L)return(invisible(ct_repair_excel(path)))
  fit <- ct_restore_plot(ct_read_saved(path))
  cat("\n重画连续多日曲线。沿用原组均值、样本量和 SEM。\n",
      fit$tags[1]," 至 ",tail(fit$tags,1),"，每点 ",fit$b," 分钟。\n",sep="")
  print(fit$info[c("group","n")],row.names=FALSE)
  if(anyNA(fit$data$activity)||anyNA(fit$data$sleep))cat("缺测时段保留断线。\n")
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
  cat("\n已从现有 CSV 补存 Excel，未重新计算。\n",dest,"\n",sep="")
  if(.Platform$OS.type=="windows" && interactive())try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(dest)
}

ct_legacy <- function(fit,out) {
  sub <- file.path(out,"Legacy")
  if(!dir.create(sub)) ct_stop("无法创建 Legacy 目录。")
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
    cat("Legacy 按 TXT 保留异常状态行的原始计数，详见 Legacy_status.csv。异常行的零无法确认是真实静止。\n")
  }
  if(isTRUE(fit$legacy_short)) cat("未找到额外末行，Legacy 只保存首分钟和完整分箱。\n")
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
  if (length(layout)!=1L || !layout %in% 1:3) stop("输出方式请选择 1、2 或 3。", call.=FALSE)
  if(dir.exists(out) && length(list.files(out,all.files=TRUE,no..=TRUE)))
    ct_stop("结果目录已有文件，请指定一个新目录，以免覆盖。")
  if(!dir.exists(out) && !dir.create(out,recursive=TRUE)) ct_stop("无法创建结果文件夹。")
  for(k in c("activity","sleep","info","settings")) {
    d <- fit[[k]]
    for(j in c("Start","End")) if(j %in% names(d))
      d[[j]] <- format(d[[j]],"%Y-%m-%d %H:%M",tz="UTC")
    write.csv(d,file.path(out,paste0("Continuous_",k,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
  }
  if(!is.null(fit$issues)) {
    write.csv(fit$issues,file.path(out,"Continuous_status.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
    cat("所选范围的异常明细见 Continuous_status.csv。缺测时段保留时间，数值留空。\n")
    for(g in fit$info$group) {
      x <- fit$data[fit$data$group==g,]
      cat(g,"  活动留空 ",sum(is.na(x$activity))," 个点，睡眠留空 ",sum(is.na(x$sleep))," 个点。\n",sep="")
    }
  }
  ct_legacy(fit,out)
  ct_figures(fit,out,preview,colours,layout,look)
  if(excel) ct_excel(fit,out,layout=layout,look=look)
  cat("\n已完成，结果目录为 ",normalizePath(out,winslash="/"),"\n",
      nrow(fit$activity)," 个时间点，每点 ",fit$b," 分钟。每个分组的活动和睡眠使用相同通道。\n",
      "浅黄灰版 Continuous_reference，黑白条版 Continuous_paper，均有 PNG 和 PDF。\n",
      if(ct_has_dd(fit)) "DD 分色图 Continuous_DD，灰黑条图 Continuous_DD_bar。按原 LD 每 24 小时投影，实际全程恒暗。\n" else "",
      if(layout!=1L)"单图文件以 _activity（活动）或 _sleep（睡眠）结尾。\n" else "",
      if(excel) "Excel 工作簿为 Continuous.xlsx。另存了 CSV 数据表。\n" else "已另存 CSV 表。\n",
      "Legacy 已保存 AverageSleep.csv、AverageActive.csv 以及旧版通道明细。分箱起点与主图不同。\n",sep="")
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
    cat("需要安装或更新 ",paste(need,collapse=", "),"\n",sep="")
    if(toupper(trimws(readline("从 CRAN 安装？输入 Y 回车继续 > ")))=="Y")
      utils::install.packages(need,repos="https://cloud.r-project.org")
  }
  if(length(missing())) ct_stop("请安装或更新 ",paste(missing(),collapse=", "),"，重启 R 后重新运行。")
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
# 后续前端可以直接调用的非交互入口，每个文件是一组。
continuous_run <- function(files,groups=tools::file_path_sans_ext(basename(files)),
                  exclude=rep("",length(files)),bin_min=30,ld_days=NULL,
                  on="08:00",off="20:00",start_day=1,end_day=NULL,out=ct_folder(files[1]),
                  preview=interactive(),excel=TRUE,colours=NULL,layout=1L) {
  ct_packages(excel)
  z <- lapply(files,ct_read)
  fit <- ct_compute(z,groups,exclude,bin_min,ld_days,on,off,start_day,end_day)
  ct_save(fit,out,preview,excel,colours,layout)
}


# 只匹配同一后缀的 Monitor，避免误把同目录的纯 LD 记录也加进来。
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
        if(startsWith(label,"旧结果"))return("3")
        if(nzchar(as.character(def)))return(as.character(def))
        ct_stop("输入已结束。")
      }
    }
    a <- trimws(a)
    if(toupper(a)=="Q") ct_stop("已退出。")
    if(nzchar(a)) a else as.character(def)
  }
  number <- function(label,def,values) repeat {
    a <- ask(label,def)
    if(grepl("^[0-9]+$",a) && as.numeric(a) %in% values) return(as.integer(a))
    cat("请输入有效整数，范围为 ",min(values)," 到 ",max(values),"。\n",sep="")
  }
  clock <- function(label,def) repeat {
    a <- gsub("：",":",ask(label,def),fixed=TRUE)
    if(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",a)) return(a)
    cat("请用 24 小时制，例如 08:00。\n")
  }
  cat("\n连续多日活动与睡眠曲线（含 Legacy 旧表）  回车接受方括号内的值，Q 退出。\n")
  cat("\n第 1 步  新分析选 Monitor TXT。重画或补存 Excel 选上次的 Continuous_activity.csv。\n",
      "Continuous_sleep.csv、Continuous_info.csv、Continuous_settings.csv 需放在同一目录。\n",sep="")
  cat("复用通道名单可直接选 Channel_selection.csv。\n")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path) || is.na(path) || !nzchar(path))return(invisible(NULL))
  if(!file.exists(path)||dir.exists(path))ct_stop("请选择一份现有的 Monitor TXT 或连续曲线 CSV。")
  chosen_qc <- NULL
  if(length(path)==1L&&tolower(basename(path))=="channel_selection.csv"){
    chosen_qc <- qc_selection(path)
    path <- chosen_qc$path[1]
  }
  if(grepl("^Continuous_(activity|sleep|info|settings|status)[.]csv$",basename(path),ignore.case=TRUE))
    return(invisible(ct_saved(path,ask,config)))
  if(!grepl("[.]txt$",path,ignore.case=TRUE))
    ct_stop("重画请选 Continuous_activity.csv，新分析请选 Monitor TXT。")
  ct_packages(TRUE)
  files <- if(is.null(chosen_qc))ct_batch(path) else chosen_qc$path
  print(basename(files))
  z <- lapply(files,ct_read)
  ct_check(z)
  t <- z[[1]]$t
  cat("记录从 ",ct_fmt(t[1])," 到 ",ct_fmt(tail(t,1)),"，每分钟一行。\n",sep="")
  all_issues <- ct_issues(z)
  ct_show_issues(all_issues)
  cat("\n第 2 步  确认灯控方案。适用连续 LD 后进入 DD，也可全 LD 或全 DD。\n")
  first_on <- which(z[[1]]$light=="1" & z[[1]]$status=="1")[1]
  if(!is.na(first_on) && first_on>1L) cat("首个文件第 10 列首次记录到亮光的时间为 ",
       ct_fmt(t[first_on]),"。请按灯控计划填写开灯时间。\n",sep="")
  default_on <- if(t[1]%%1440==0 && !is.na(first_on) && first_on>1L) "" else substr(ct_fmt(t[1]),12,16)
  on <- clock("参考开灯时间，即每个 24 小时的起点，例如 08:00",default_on)
  span <- ct_days(z,on)
  cat("从 ",ct_fmt(t[span$start])," 起有 ",span$days," 个完整日。第 10 列只用于预填，请核对灯控记录。\n",sep="")
  ld <- number("从文件的第 1 个完整日算起，前几天为 LD？全 DD 输入 0",
               if(is.na(span$ld)) "" else span$ld,0:span$days)
  mins <- (ct_clock(on)+720)%%1440
  off <- sprintf("%02d:%02d",mins%/%60,mins%%60)
  if(ld>0) repeat {
    off <- clock("LD 关灯时间",off)
    if(ct_clock(off)!=ct_clock(on)) break
    cat("关灯时间应与开灯不同。\n")
  }
  if(ld==0) {
    cat("全 DD 样本可用先前的 LD 灯控作为主观昼夜参考。请确认日界为原开灯时间。\n")
    if(toupper(ask("已知先前灯控并绘制参考分色？Y 或 N","N"))=="Y") {
      repeat {
        off <- clock("先前 LD 的关灯时间",off)
        if(ct_clock(off)!=ct_clock(on)) break
        cat("参考关灯时间应与开灯时间不同。\n")
      }
    } else off <- on  # 未提供参考灯控，只生成全灰和全黑条版
  }
  cat("\n第 3 步  按连续天数截取。直接回车保留全部完整日。\n")
  cat("若要对照旧表，请选择与旧表相同的天数和通道。先截短会影响末尾的活动与睡眠判定。\n")
  repeat {
    from <- number("从第几天开始",1,seq_len(span$days))
    count <- number("连续分析几天",span$days-from+1,seq_len(span$days-from+1))
    to <- from+count-1L
    b <- number("每个点的分钟数，可选 1、5、10、15、20、30、60、120",30,c(1,5,10,15,20,30,60,120))
    rows <- span$start-1L+(from-1L)*1440L+seq_len(count*1440L)
    problems <- ct_issues(z,rows,b)
    if(is.null(problems)) {
      if(!is.null(all_issues)) cat("异常记录均在所选时间之外，可以正常分析。\n")
      break
    }
    cat("在所选时间内，")
    ct_show_issues(problems)
    cat("主图与 Continuous 表保留时间轴，缺测或无法判定的值留空。\n",
        "Legacy 另按原始计数复现旧表，包含异常状态行，供核对。\n",sep="")
    repeat {
      decision <- toupper(ask("回车保留缺口继续，R 重选天数，Q 退出","Y"))
      if(decision %in% c("Y","R")) break
    }
    if(decision=="Y") break
  }
  cat("\n第 4 步  按组删除通道。例如 2,5,10-12，也可用中文逗号。输入 0 全部保留。\n")
  groups <- exclude <- character(length(files))
  j <- 1L
  if(!is.null(chosen_qc)){
    groups <- chosen_qc$q$group
    exclude <- chosen_qc$q$exclude
    j <- length(files)+1L
  }
  repeat {
    while(j<=length(files)) {
      cat("\n[",j,"/",length(files),"]  ",basename(files[j]),"\n",sep="")
      x <- z[[j]]$x[rows,,drop=FALSE]
      quiet <- ct_quiet(x)
      tail0 <- ct_quiet(tail(x,720))
      if(length(quiet)) cat("在有效记录中全为零的通道  ",paste(quiet,collapse=", "),"\n")
      tail0 <- setdiff(tail0,quiet)
      if(length(tail0)) cat("最后 12 小时有效记录为零的通道，仅供复核  ",paste(tail0,collapse=", "),"\n")
      g <- if(nzchar(groups[j])) groups[j] else tools::file_path_sans_ext(basename(files[j]))
      repeat {
        g <- ask("图例组名",g)
        if(!g %in% c(groups[seq_len(j-1L)],"Day","Phase","Start","End")) break
        cat("组名与其他组或表头重复，请更换。\n")
      }
      groups[j] <- g
      default <- if(nzchar(exclude[j])) exclude[j] else "0"
      repeat {
        value <- ask(paste0(g," 要删除的通道"),default)
        drop <- if(value=="0") integer() else ct_delete(value)
        if(!anyNA(drop) && length(drop)<32) break
        cat("请输入 1 到 32 的通道编号，至少保留一条。输入 0 全保留。\n")
      }
      exclude[j] <- value
      cat("保留 ",32-length(drop)," 个通道。\n",sep="")
      j <- j+1L
    }
    cat("\n第 5 步  确认后绘图并保存 Excel\n",
        ct_fmt(t[rows[1]])," 至 ",ct_fmt(t[tail(rows,1)]+1),"（不含终点）\n",
        sum(from:to<=ld)," 天 LD，",sum(from:to>ld)," 天 DD。共 ",length(rows)/b," 个点。\n",sep="")
    if(to>ld && ct_clock(off)!=ct_clock(on)) cat(
      "DD 参考白天 ",on," 至 ",off,"，每 24 小时重复。实际全程恒暗。\n",sep="")
    print(data.frame(file=basename(files),group=groups,exclude=exclude),row.names=FALSE)
    if(toupper(ask("回车生成，输入 N 重新确认各组通道","Y"))=="Y") break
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

  # 仅识别已知发布版的函数。对比语法标记，忽略源文件位置、缩进和换行。
  # 这让同一个 R 会话中加载的旧版也能升级，个人另写的同名函数仍保留。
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
  # 对比当前工作区。只考虑本文件内列出的名字。
  # 逐项比较实参、函数体或常量，允许代码来自不同源文件或已被 R 编译。
  known <- c(known, c(continuous_auto = "43ee54ccaa09f6dd74e2dbc55e6a0084", ct_save = "c29f027ec473a7e14383d9193992e73b", 
ct_excel = "1ca70b42fc74452b26dc10bbcb5b5da3"))
  known <- c(known, c(continuous_auto = "29fbf8b2c5ad48be2fa829bb559594d8", ct_save = "700c6bdfd314c038dfcd4af10ad68673", 
ct_figures = "e6d74e9895b2683712ac5b85ed5a1c28", ct_previews = "f44b8f46c9ed850a903a29990ea92ecd", 
continuous_plot = "7da28bbf8bf29f892a9d94c40bd99ccc", ct_repair_excel = "4ac78cb05c17cd8c53b252035d98c722"
))
  known <- c(known, c(continuous_auto = "cc45ba83dfc1d66d329c0551814e7474"))
  # 核心算法重新实现前的 1.8 发布版函数标识，升级时用于识别并收起旧辅助对象。
  known <- c(known, c(
    ct_read = "b389b507ff02d710d5402228f1a6ad69",
    ct_days = "ef6b0b6f1b3a6e98dfe544ce65ec7e3f",
    ct_rest = "f5e52da52bc44ea4af57397bd0984655",
    ct_sum = "c4078e47d940479d02d0d9a76184b264",
    ct_sem = "3eda865c5937674550b92bcc5fc07889",
    ct_old = "500d7508dac09e30be55abbe2a51359b",
    ct_compute = "23968a5fb17a65944704bc58c7af08f4"))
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
      message("已保留工作区中不同版本的 ", entry,
              "，该模块未替换。可在新的 R 会话中加载本文件。")
      return(invisible(FALSE))
    }
    helpers <- setdiff(ls(envir=private, all.names=TRUE), entry)
    candidates <- intersect(helpers, ls(envir=target, all.names=TRUE))
    # 只在识别到同版向导时收起已有的、内容相同的辅助函数和默认设置。
    matched <- if (existing) candidates[vapply(candidates, same, logical(1))] else character()
    kept <- setdiff(candidates, matched)
    assign(entry, item(private, entry), envir=target)
    if (length(matched)) rm(list=matched, envir=target, inherits=FALSE)
    if (length(kept)) {
      message("已保留工作区的同名对象  ", paste(kept, collapse=", "),
              "。本向导使用自带版本。")
    }
    message("已加载  ", entry, "()", if(entry=="continuous_auto") " 1.8（选 Continuous_activity.csv 重画或补存 Excel）" else " 1.6（选 LD_bins.csv 重画）",
            if (length(matched)) paste0("    已收起 ", length(matched), " 个旧辅助对象") else "")
    invisible(TRUE)
  }
  install(ct, "continuous_auto")
  invisible(NULL)
})
