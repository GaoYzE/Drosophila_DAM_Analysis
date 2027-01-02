# 果蝇 DAM 双绘节律图 1.3  |  R 4.1+  |  UTF-8
# RStudio 点击 Source 后输入 wplot_auto()。仅增加这一个函数。
# 可选择 Channel_selection.csv、原始 Monitor TXT 或本工具 1.0–1.3 的 Actogram.xlsx。
# 每行左侧为当天，右侧重复次日。显示重复不参与数据统计。DD 分区按原灯控投影。
# 科研图采用 ggplot2 和 ggetho::stat_bar_tile_etho，参见 doi:10.1371/journal.pone.0209331。
# Legacy 按原 wplot / averageWplot 的每 5 分钟求和与 48 小时布局另存。
# 批处理示例  wplot_auto(path, config=list(on="08:00", off="20:00", ld=5,
#   from=1, count=12, bin=5, layout=1, groups=c("A","B"), exclude=c("2","0")))
# layout=1 组平均，2 通道合图，3 两者。选名单时不需要 groups、exclude。
# channel_source=1 显示原始 32 通道，2 仅显示保留通道（默认）。组平均始终只用保留通道。
# channels="1-32" 可进一步指定原编号。每台 Monitor 每 24 天一页，所有通道页合并为一个 PDF。
# 每 5 分钟的合图默认固定上限 50，超过时只截短柱高。individual_max=0 才逐通道自动定标。
# 选 Fourier_selection.csv 可复用 DD 筛选结果。图上天数独立设置，默认显示全部 LD 和 DD。
# 通过名单时 group_source=1 人工保留，2 Fourier 达标，3 两种分别画。channel_source=3 仅画达标通道。
# 例 wplot_auto(path, config=list(layout=3,group_source=3,channel_source=1,from=1,count=12))
# 核心计算（分钟定位、分箱范围、通道身份、均值/SEM、48小时显示映射、Legacy窗口、
# 重画校验数据组织）已按 1.3 行为规格重新实现；ggetho/ggplot2/openxlsx 绘图与导出接口沿用。
# 本说明记录已阅读原实现后的重写范围，不表述为净室开发。
wplot_auto <- local({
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
# ---- 新计算内核：分钟定位、分箱范围、通道身份、统计与显示映射 ----
# 明确列出每个真实分箱覆盖的源分钟行区间；所有分箱求和均按原行序归约。
ft_bin_ranges <- function(nrows, b) {
  stopifnot(length(nrows) == 1L, length(b) == 1L, b >= 1L, nrows %% b == 0)
  nb <- nrows %/% b
  if (!nb) return(data.frame(bin = integer(0), from = integer(0), to = integer(0)))
  k <- seq_len(nb)
  data.frame(bin = k, from = (k - 1L) * b + 1L, to = k * b)
}
ft_bin_sum <- function(x, b) {
  r <- ft_bin_ranges(nrow(x), b)
  out <- matrix(0, nrow = nrow(r), ncol = ncol(x))
  for (k in seq_len(nrow(r))) {
    out[k, ] <- colSums(x[r$from[k]:r$to[k], , drop = FALSE])
  }
  out
}
sum_bin <- function(x, b) {
  stopifnot(nrow(x) %% b == 0)
  ft_bin_sum(x, b)
}
ft_bin_flags <- function(status, b) {
  r <- ft_bin_ranges(length(status), b)
  out <- logical(nrow(r))
  for (k in seq_len(nrow(r))) {
    out[k] <- sum(status[r$from[k]:r$to[k]] != "1") > 0
  }
  out
}
ft_channel_identity <- function(info) {
  lapply(seq_len(nrow(info)), function(i) {
    ex <- as.character(info$excluded[i])
    drop <- if (identical(ex, "0")) integer() else ct_delete(ex)
    keep <- setdiff(1:32, drop)
    list(sheet = info$sheet[i], file = info$file[i], group = info$group[i],
         drop = drop, keep = keep, cols = sprintf("Ch%02d", keep))
  })
}
ft_keep_ids <- function(tag) {
  tag <- as.character(tag)
  if (identical(tag, "0")) integer() else sort(ct_delete(tag))
}
# 先把一个月内的时间轴匹配成显式源行号，再按字段装配为 frame。
ft_minute_pos <- function(source_t, target_t) match(target_t, source_t)
frame <- function(a, t) {
  pos <- ft_minute_pos(a$t, t)
  list(file = a$file, t = t, light = a$light[pos],
       status = ifelse(is.na(pos), "gap", a$status[pos]),
       record = a$record[pos], line = a$line[pos],
       x = a$x[pos, , drop = FALSE], original = a$original[pos, , drop = FALSE],
       date = a$date[pos], clock = a$clock[pos])
}
# 原始读数与主分析值分开：Raw 保留可读原始计数，全缺箱记 NA，并按整机状态标记。
raw_bins <- function(d, b) {
  m <- d$original
  if (anyNA(m)) {
    readable <- ft_bin_sum(!is.na(m), b)
    y <- ft_bin_sum(replace(m, is.na(m), 0), b)
    y[readable == 0] <- NA_real_
  } else y <- ft_bin_sum(m, b)
  colnames(y) <- sprintf("Ch%02d", 1:32)
  list(counts = y, flagged = ft_bin_flags(d$status, b))
}
labels_day <- function(days, ld) ifelse(days <= ld, paste("LD", days), paste("DD", days - ld))
clock <- function(v) sprintf("%02d:%02d", as.integer(v %/% 60) %% 24L, as.integer(v %% 60))
# 分箱统计：有效计数先求均值，再按原运算次序计算中心化平方和/(n-1)/n 后开方。
ft_bin_stats <- function(x) {
  n <- rowSums(is.finite(x))
  m <- rowMeans(x, na.rm = TRUE)
  m[n == 0L] <- NA_real_
  centered <- rowSums((x - m)^2, na.rm = TRUE)
  se <- sqrt(centered / pmax(1, n - 1) / pmax(1, n))
  se[n < 2L] <- NA_real_
  data.frame(mean = m, SEM = se, n_valid = n)
}
bins <- function(x) ft_bin_stats(x)
# 48 小时双绘的显示格：左侧为所选第 k 天，右侧为同批第 k+1 天，行序与旧版一致。
ft_display_plan <- function(per, n_days, index) {
  stopifnot(per >= 1L, length(index) >= 1L, all(index >= 1L & index <= n_days))
  row <- rep(seq_along(index), each = per)
  k <- rep(index, each = per)
  m <- rep(seq_len(per), times = length(index))
  keep <- k < n_days
  list(row = row, k = k, m = m,
       left_pos = (k - 1L) * per + m,
       keep = keep,
       right_pos = (k * per + m)[keep])
}
geometry <- function(v, a, index) {
  s <- a$settings
  per <- 1440L %/% s$bin
  stopifnot(length(v) == per * length(a$days))
  plan <- ft_display_plan(per, length(a$days), index)
  left <- data.frame(x = (plan$m - .5) * s$bin * 60,
                     y = length(index) + 1L - plan$row,
                     value = v[plan$left_pos])
  right <- left[plan$keep, , drop = FALSE]
  right$x <- right$x + 86400
  right$value <- v[plan$right_pos]
  rbind(left, right)
}
# 每台 Monitor 请求时间的统一时间表（真实分箱起点、日标签、经过分钟）。
ft_requested_time <- function(a) {
  s <- a$settings
  t <- a$first + seq(0, s$count * 1440 - 1, by = s$bin)
  list(t = t, data = data.frame(
    start = ct_fmt(t),
    day = labels_day(a$days, s$ld)[1 + (t - a$first) %/% 1440],
    elapsed_min = t - a$first
  ))
}
# Legacy 固定 5 分钟、每行 576 格（两天）的独立窗口映射；首尾用零补齐。
ft_legacy_windows <- function(days, per_day = 288L, width = 576L) {
  nr <- days + 1L
  out <- matrix(NA_integer_, nrow = nr, ncol = width)
  for (r in 0:days) {
    src <- r * per_day + seq_len(width) - per_day
    ok <- src >= 1L & src <= days * per_day
    out[r + 1L, ok] <- src[ok]
  }
  out
}
# 通过原文件名、校验值和原通道编号关联，不按结果表行号猜测个体。
check_selection <- function(q,info=NULL) {
  fields <- c("file","group","n","exclude","md5","ld","on","off","start","end_inclusive",
      "dd_from","dd_to","threshold","fourier_keep","fourier_n","valid_n","state","format","batch_start","confirmed")
  if(!all(fields%in%names(q))||!nrow(q)||anyNA(q[,fields])||
     any(q$format!="FT1"|q$confirmed!="yes")||anyDuplicated(q$file)||anyDuplicated(q$group))
    ct_stop("请选择 fourier_auto() 生成的完整 Fourier_selection.csv。")
  for(k in c("ld","on","off","dd_from","dd_to","threshold","start","end_inclusive","batch_start")){
    if(length(unique(q[[k]]))!=1L)ct_stop("名单混用了不同设置。")
  }
  for(k in c("n","ld","dd_from","dd_to","threshold","fourier_n","valid_n")){
    v <- suppressWarnings(as.numeric(q[[k]]))
    if(any(!is.finite(v)|v<0)||(k!="threshold"&&any(v!=floor(v))))ct_stop("名单参数无效。")
    q[[k]] <- v
  }
  if(any(q$dd_from<1|q$dd_from>q$dd_to|q$threshold<=0|q$n>32|q$n<1))ct_stop("名单时段或阈值无效。")
  if(!is.null(info)){
    if(nrow(q)!=nrow(info)||any(q$file!=info$file|q$group!=info$group|q$md5!=info$md5|
         q$n!=info$n|q$exclude!=info$excluded))ct_stop("工作簿与 Fourier 名单不一致。")
  }
  parse <- function(x)if(as.character(x)=="0")integer() else ct_delete(as.character(x))
  for(i in seq_len(nrow(q))){
    dr <- parse(q$exclude[i])
    ids <- parse(q$fourier_keep[i])
    if(anyNA(c(dr,ids))||length(dr)+q$n[i]!=32||any(ids%in%dr)||
       length(ids)!=q$fourier_n[i]||q$fourier_n[i]>q$valid_n[i]||
       q$valid_n[i]!=if(q$state[i]=="ok")q$n[i] else 0)ct_stop("达标通道与人工名单不符，请选取原始文件。")
  }
  q
}
fourier_set <- function(a) {
  lapply(seq_along(a$x), function(i) {
    ids <- ft_keep_ids(a$selection$fourier_keep[i])
    a$x[[i]][, sprintf("Ch%02d", ids), drop = FALSE]
  })
}
panel_set <- function(a,src) {
  if(src==1L)return(lapply(a$raw,function(r)r$counts))
  if(src==3L)return(fourier_set(a))
  a$x
}

book <- function(a,where,issues) {
  wb <- openxlsx::createWorkbook()
  header <- openxlsx::createStyle(fgFill="#164C56",fontColour="#FFFFFF",textDecoration="bold")
  add <- function(n,d,widths,freeze=1) {
    openxlsx::addWorksheet(wb,n,gridLines=FALSE)
    openxlsx::writeData(wb,n,d,headerStyle=header,withFilter=TRUE)
    openxlsx::setColWidths(wb,n,cols=seq_len(ncol(d)),widths=widths)
    openxlsx::freezePane(wb,n,firstActiveRow=2,firstActiveCol=freeze+1)
  }
  s <- a$settings
  add("Settings",s,c(15,14,14,14,14,14,14,23,23,24))
  add("Groups",a$info,c(12,34,25,10,29,45,40))
  time <- ft_requested_time(a)$data
  for(i in seq_along(a$x)){
    x <- a$x[[i]]
    d <- cbind(time,bins(x),as.data.frame(x))
    add(a$info$sheet[i],d,c(23,12,16,19,19,12,rep(10,ncol(x))),2)
  }
  for(i in seq_along(a$raw)){
    r <- a$raw[[i]]
    d <- cbind(time,flagged=as.integer(r$flagged),as.data.frame(r$counts))
    add(paste0("Raw_",a$info$sheet[i]),d,c(23,12,16,12,rep(10,32)),2)
  }
  if(!is.null(a$selection)){
    sel <- a$selection
    add("Fourier",sel,pmax(16,nchar(names(sel))+3,vapply(sel,function(v)max(nchar(as.character(v)))+3,numeric(1))))
    fx <- fourier_set(a)
    for(i in seq_along(fx)){
      m <- fx[[i]]
      z <- if(ncol(m))bins(m) else data.frame(mean=rep(NA_real_,nrow(m)),SEM=NA_real_,n_valid=0)
      add(paste0("FT_",a$info$sheet[i]),cbind(time,z),c(23,12,16,19,19,12),2)
    }
  }
  if(nrow(issues))add("Status",issues,c(34,23,16))
  add("Guide",data.frame(Notes=c(
    "One row per time bin, without the repeated day shown on the figure.",
    "M01, M02, etc. contain manually retained channels and their mean. Raw sheets include all channels.",
    "With a Fourier list, FT_M01 etc. use the same DD-selected individuals for every plotted day. Empty means and n=0 indicate no eligible flies.",
    "Raw_M01, Raw_M02, etc. contain all 32 channels summed per bin, including excluded flies. Plot limits never affect these counts.",
    "A flagged raw bin (1) contains a gap or an instrument status error. It shows the sum of available readings, blank if none. Review only.",
    "In raw plots orange marks flagged bins. In analysis sheets these bins are blank.",
    "Counts are summed within a time bin for each fly, then averaged across retained flies.",
    "SEM is across flies. A missing minute makes the affected bin unavailable.",
    "DD backgrounds project the former LD schedule. The animals were in constant darkness.",
    "The first day number is relative to the original batch. The last time is exclusive.",
    "Select this workbook to redraw using the per-channel counts. Keep the sheets unchanged."
  )),112,0)
  openxlsx::saveWorkbook(wb,file.path(where,"Actogram.xlsx"),overwrite=FALSE)
}
read_book <- function(path) {
  get <- function(n)openxlsx::read.xlsx(path,sheet=n,check.names=FALSE,skipEmptyRows=FALSE,
                         skipEmptyCols=FALSE,na.strings=character())
  s <- get("Settings")
  if(nrow(s)!=1L||!identical(as.character(s$version),"WP1")||
     !s$bin%in%c(1,5,10,15,20,30,60)||s$count<1||s$from<1||
     s$count!=floor(s$count)||s$from!=floor(s$from)||s$count*1440/s$bin>1048575)
    ct_stop("请选择本工具完整的 Actogram.xlsx。")
  info <- get("Groups")
  days <- seq.int(s$from,length.out=s$count)
  first <- as.numeric(as.POSIXct(s$start,tz="UTC",format="%Y-%m-%d %H:%M"))/60
  elapsed <- seq(0,s$count*1440-1,by=s$bin)
  if(!nrow(info)||anyDuplicated(info$sheet)||anyDuplicated(info$group)||
     anyNA(info$group)||anyNA(info$sheet)||!is.finite(first)||ct_clock(s$on)!=first%%1440||
     any(!grepl("^M[0-9]+$",info$sheet)))ct_stop("分组或时间信息不完整。")
  x <- lapply(seq_len(nrow(info)),function(i){
    tbl <- get(info$sheet[i])
    cn <- grep("^Ch[0-9]{2}$",names(tbl),value=TRUE)
    ids <- setdiff(1:32,if(as.character(info$excluded[i])=="0")integer() else ct_delete(info$excluded[i]))
    if(!identical(cn,sprintf("Ch%02d",ids)) || length(cn)!=info$n[i] ||
       nrow(tbl)!=length(elapsed)||!all(c("start","elapsed_min","mean")%in%names(tbl))||
       !identical(tbl$start,ct_fmt(first+elapsed))||!isTRUE(all.equal(tbl$elapsed_min,elapsed)))
      ct_stop("表内的通道或时间已改变，请使用原始工作簿。")
    mat <- as.matrix(tbl[,cn,drop=FALSE])
    if(!is.numeric(mat)&&!is.logical(mat))ct_stop("通道计数包含非数值。")
    storage.mode(mat)<-"double"
    if(any(!is.na(mat)&(!is.finite(mat)|mat<0|mat!=floor(mat)))||
       !isTRUE(all.equal(as.numeric(bins(mat)$mean),as.numeric(tbl$mean),tolerance=1e-10)))
      ct_stop("工作簿中的计数与均值不一致，请使用原始工作簿。")
    mat
  })
  sel <- if("Fourier"%in%openxlsx::getSheetNames(path))check_selection(get("Fourier"),info) else NULL
  if(identical(as.character(s$selection),"Fourier_selection.csv")&&is.null(sel))ct_stop("工作簿缺少 Fourier 表。")
  list(info=info,settings=s,x=x,first=first,days=days,selection=sel)
}

# 只在重画原始合图时读取。老工作簿优先匹配经校验的源文件，也支持旧输出目录的 Legacy/Minutes。
read_raw <- function(a,path) {
  sheets <- openxlsx::getSheetNames(path)
  raw_names <- paste0("Raw_",a$info$sheet)
  embedded <- raw_names %in% sheets
  if(any(embedded)&&!all(embedded))ct_stop("原始通道工作表不完整，请使用未修改的工作簿。")
  s <- a$settings
  times <- a$first-1+seq_len(s$count*1440)
  elapsed <- seq(0,length(times)-1,by=s$bin)
  ids <- sprintf("Ch%02d",1:32)
  home <- dirname(path)
  lapply(seq_along(a$x),function(i){
    f <- a$info$file[i]
    x <- a$x[[i]]
    fail <- function()ct_stop(f," 的原始数据与工作簿不一致。请使用同一次生成的文件。")
    if(embedded[i]){
      tab <- openxlsx::read.xlsx(path,sheet=raw_names[i],check.names=FALSE,
                skipEmptyRows=FALSE,skipEmptyCols=FALSE,na.strings=character())
      if(!identical(names(tab),c("start","day","elapsed_min","flagged",ids))||
         !identical(tab$start,ct_fmt(a$first+elapsed))||
         !isTRUE(all.equal(tab$elapsed_min,elapsed))||any(!tab$flagged%in%0:1))fail()
      m <- as.matrix(tab[,ids,drop=FALSE])
      if(!is.numeric(m)&&!is.logical(m))fail()
      storage.mode(m) <- "double"
      if(any(!is.na(m)&(!is.finite(m)|m<0|m!=floor(m))))fail()
      r <- list(counts=m,flagged=tab$flagged==1)
    } else if(identical(colnames(x),ids)&&!anyNA(x)){
      r <- list(counts=x,flagged=rep(FALSE,nrow(x)))
    } else {
      if(is.na(f)||!grepl("^Monitor[0-9]+.*[.]txt$",f,ignore.case=TRUE)||
         grepl("[/\\\\]",f))fail()
      paths <- file.path(unique(c(dirname(home),home)),f)
      paths <- paths[file.exists(paths)]
      src <- paths[which(tolower(unname(tools::md5sum(paths)))==tolower(a$info$md5[i]))]
      minute <- file.path(home,"Legacy","Minutes",f)
      if(length(src)){
        d <- frame(ct_read(src[1]),times)
        cat("已核对原始 TXT 并读取全部通道  ",f,"\n",sep="")
      } else if(file.exists(minute)){
        d <- ct_read(minute)
        if(!identical(d$t,times))fail()
        cat("已读取原结果的 Legacy/Minutes  ",f,"\n",sep="")
      } else ct_stop("旧表未包含 ",f," 的全部原始读数。请将配套的 Legacy 文件夹放回工作簿旁，",
                    "或用原始 TXT／Channel_selection.csv 重新生成。只画保留通道可选 2。")
      r <- raw_bins(d,s$bin)
    }
    # 对照保留通道的整段时间序列，避免误用其他实验的同名文件。
    ref <- r$counts[,colnames(x),drop=FALSE]
    ref[r$flagged,] <- NA_real_
    if(anyNA(r$counts[!r$flagged,,drop=FALSE])||
       !identical(unname(ref),unname(x)))fail()
    r
  })
}
# 复现旧版首尾补空白、第一天从右半行开始。显示用零补齐，不写回原始读数。
legacy_pdf <- function(x, days, path, label, individual) {
  pad_size <- 288L
  win <- ft_legacy_windows(days, pad_size, 576L)
  rows <- min(days + 1L, 96L)
  grDevices::pdf(path, width = 8, height = rows, onefile = TRUE, useDingbats = FALSE)
  on.exit(grDevices::dev.off())
  graphics::par(oma = c(2, 0, 3, 0), mfcol = c(rows, 1), pin = c(3.5, .5), ps = 9,
    las = 1, tcl = .2, plt = c(.1, .95, .05, .95))
  for (j in seq_len(ncol(x))) {
    title <- if (individual) paste(label, "_", j) else label[j]
    tag <- iconv(title, from = "", to = "latin1", sub = NA)
    if (is.na(tag)) tag <- if (individual) paste("Channel", j) else paste("Group", j)
    if (days + 1L > rows && j > 1L)
      graphics::par(mfcol = c(rows, 1), ps = 9, plt = c(.1, .95, .05, .95))
    for (k in 0:days) {
      idx <- win[k + 1L, ]
      v <- numeric(576L)
      ok <- !is.na(idx)
      if (any(ok)) v[ok] <- x[idx[ok], j]
      graphics::plot(1:576, v, type = "h", xlab = "", ylab = "", xaxt = "n", yaxt = "n",
                     las = 1, bty = "n", ylim = if (individual) c(0, 50) else c(0, 30))
      graphics::axis(1, labels = FALSE, xaxp = c(0, 576, 8), tcl = -.2)
      if (k %% rows == 0L)
        graphics::mtext(side = 3, line = 1, outer = TRUE, text = tag, cex = 1.5)
    }
  }
}
save_legacy <- function(z, a, out, files) {
  folder <- file.path(out, "Legacy")
  dir.create(folder)
  dir.create(file.path(folder, "Minutes"))
  msg <- c("Minutes contains the selected full days at 1 minute per row. All 32 channels are retained.",
    "Legacy PDFs use raw counts at 5 min per bin, with the first day on the right as in wplot.",
    "Original activity limits are 50 per individual and 30 per group. See Groups in Actogram.xlsx for channel selection.",
    "If present, status errors keep original numeric counts. Missing timestamps are never filled with zeros.")
  avg <- list()
  fx <- if (is.null(a$selection)) NULL else fourier_set(a)
  favg <- if (is.null(a$selection)) NULL else vector("list", length(z))
  if (!is.null(a$selection))
    msg <- c(msg, "averageWplot.pdf uses the DD Fourier selection. averageWplot_manual.pdf uses the manual list.")
  for (i in seq_along(z)) {
    d <- z[[i]]
    if (any(d$status == "gap")) {
      msg <- c(msg, paste(d$file, "Missing timestamps. Legacy TXT and PDF unavailable."))
      next
    }
    rows <- readLines(files[i], warn = FALSE, encoding = "UTF-8")[d$line]
    dst <- file.path(folder, "Minutes", d$file)
    writeLines(rows, dst, useBytes = TRUE)
    if (!identical(rows, readLines(dst, warn = FALSE, encoding = "UTF-8")))
      ct_stop("截取文件写入核对失败。")
    if (anyNA(d$original)) {
      msg <- c(msg, paste(d$file, "Non-numeric counts. Legacy PDF unavailable."))
      next
    }
    y <- ft_bin_sum(d$original, 5L)
    id <- as.integer(sub("^Ch", "", colnames(a$x[[i]])))
    avg[[i]] <- rowMeans(y[, id, drop = FALSE])
    if (!is.null(a$selection) && ncol(fx[[i]])) {
      fid <- as.integer(sub("^Ch", "", colnames(fx[[i]])))
      favg[[i]] <- rowMeans(y[, fid, drop = FALSE])
    }
    stem <- tools::file_path_sans_ext(d$file)
    legacy_pdf(y, a$settings$count, file.path(folder, paste0(stem, " wplot.pdf")), stem, TRUE)
  }
  if (!is.null(a$selection)) {
    has <- lengths(favg) > 0
    if (any(has))
      legacy_pdf(do.call(cbind, favg[has]), a$settings$count,
                 file.path(folder, "averageWplot.pdf"), a$info$group[has], FALSE)
    if (any(!has))
      msg <- c(msg, paste("No eligible flies or missing source data:", a$info$group[!has]))
  }
  if (length(avg) == length(z) && all(lengths(avg) > 0)) {
    name <- if (is.null(a$selection)) "averageWplot.pdf" else "averageWplot_manual.pdf"
    legacy_pdf(do.call(cbind, avg), a$settings$count, file.path(folder, name),
               a$info$group, FALSE)
  } else msg <- c(msg, "Legacy manual group plot unavailable for this batch. See notes above.")
  writeLines(enc2utf8(msg), file.path(folder, "Legacy_readme.txt"), useBytes = TRUE)
  invisible(avg)
}

# 48 小时双绘几何见上方 ft_display_plan()/geometry()。
draw <- function(v,a,idx,tag,limit,pt,panels=NULL) {
  s <- a$settings
  b <- s$bin
  n <- length(idx)
  light <- ((ct_clock(s$off)-ct_clock(s$on))%%1440)*60
  r <- if(is.null(panels))geometry(v,a,idx) else panels
  blocks <- rbind(data.frame(left=0,y=rev(seq_along(idx)),id=idx),
                  data.frame(left=86400,y=rev(seq_along(idx)),id=idx+1))
  blocks <- blocks[blocks$id<=length(a$days),]
  isLD <- a$days[blocks$id]<=s$ld
  back <- rbind(data.frame(x=blocks$left,end=blocks$left+light,y=blocks$y,
                            col=ifelse(isLD,"#FFF8DE","#F2F3F4")),
                data.frame(x=blocks$left+light,end=blocks$left+86400,y=blocks$y,
                            col=ifelse(isLD,"#E2E6EA","#D4DAE1")))
  mark <- is.na(r$value)
  if("flagged"%in%names(r))mark <- mark | r$flagged
  gap <- r[mark,,drop=FALSE]
  vpos <- r[!is.na(r$value)&r$value>0,,drop=FALSE]
  track <- .88
  p <- ggplot2::ggplot()+
       ggplot2::geom_rect(data=back,ggplot2::aes(xmin=x,xmax=end,ymin=y-1,ymax=y,fill=col),colour=NA)+
       ggplot2::scale_fill_identity()+
       ggplot2::geom_hline(yintercept=0:n,linewidth=.22,colour="#9DAAB3")+
       ggplot2::geom_vline(xintercept=86400,linewidth=.34,colour="#8794A1")
  if(nrow(gap)){
    span <- max(30*b,80)
    p <- p+ggplot2::geom_rect(data=gap,ggplot2::aes(xmin=x-span,xmax=x+span,ymin=y-1,ymax=y),
                               fill="#D55E34",colour=NA)
  }
  if(nrow(vpos)){
    # 在整理好的分箱上使用 ggetho 统计层，所有行采用同一个计数标尺。
    layer <- ggetho::stat_bar_tile_etho(geom="rect",data=vpos,method=sum,inherit.aes=FALSE,
      mapping=ggplot2::aes(x=x,y=y,z=value,xmin=ggplot2::after_stat(x-30*b),
        xmax=ggplot2::after_stat(x+30*b),ymin=ggplot2::after_stat(y-1),
        ymax=ggplot2::after_stat(y-1+pmin(value,limit)*track/limit)),fill="#162F40",colour=NA)
    parent_stat <- layer$stat
    layer$stat <- ggplot2::ggproto(NULL,parent_stat,dropped_aes="z")
    p <- p+layer
  }
  if(any(isLD)&&any(!isLD)){
    transition <- blocks[isLD & a$days[blocks$id]==s$ld & blocks$id<length(a$days),,drop=FALSE]
    transition <- transition[transition$left==0,,drop=FALSE]
    if(nrow(transition))p <- p+ggplot2::geom_segment(data=transition,ggplot2::aes(y=y-1,yend=y),
                   x=86400,xend=86400,linewidth=.6,colour="#344C5C")
  }
  marks <- seq(0,48,if(is.null(panels))6 else 12)
  ymarks <- seq(0,n-1,1)
  p+ggplot2::scale_x_continuous("Time (h)",breaks=marks*3600,labels=marks,expand=c(0,0),
       sec.axis=ggplot2::dup_axis(name=NULL,breaks=marks*3600,labels=clock(ct_clock(s$on)+marks*60)))+
    ggplot2::scale_y_continuous(sprintf("Activity (counts / %d min)",b),
       breaks=ymarks+.5,labels=rev(labels_day(a$days[idx],s$ld)),expand=c(0,0),
       sec.axis=if(!is.null(panels))ggplot2::waiver() else ggplot2::dup_axis(name=NULL,breaks=ymarks+track,
              labels=rep(format(limit,trim=TRUE),n)))+
    ggplot2::coord_cartesian(xlim=c(0,172800),ylim=c(0,n),expand=FALSE)+
    ggplot2::labs(caption=tag)+
    ggplot2::theme_classic(base_size=pt)+ggplot2::theme(
      axis.title=ggplot2::element_text(colour="#142B38",size=pt*1.07),
      axis.text=ggplot2::element_text(colour="#182D39",size=pt*.88),
      axis.text.x.top=ggplot2::element_text(colour="#425B6B",size=pt*.82,margin=ggplot2::margin(b=7)),
      axis.text.y.left=ggplot2::element_text(size=pt*.86,margin=ggplot2::margin(r=8)),
      axis.text.y.right=ggplot2::element_text(size=pt*.7,colour="#496170",margin=ggplot2::margin(l=5)),
      axis.title.x=ggplot2::element_text(margin=ggplot2::margin(t=6)),
      axis.title.y=ggplot2::element_text(margin=ggplot2::margin(r=10)),
      axis.ticks.y=ggplot2::element_blank(),axis.ticks.x.top=ggplot2::element_blank(),
      axis.line=ggplot2::element_blank(),axis.line.x.bottom=ggplot2::element_line(linewidth=.3),
      plot.caption=ggplot2::element_text(size=pt*.94,hjust=.5,colour="#183648",margin=ggplot2::margin(t=6)),
      plot.margin=ggplot2::margin(13,21,12,15))
}
max_for <- function(x) {
  peak <- max(0,unlist(lapply(x,function(z)max(0,z,na.rm=TRUE))))
  if(peak==0)return(1)
  max(pretty(c(0,peak),n=6))
}
# 同一台 Monitor 的通道共同排版。各通道各用一格，原始编号和分箱不变。
# 采用 ggplot2 分面，所有组的通道页合并成一份 PDF，并按页输出 PNG。
page_size <- function(n,ndays,pt) {
  nc <- if(n<=2L)n else if(n<=4L)2L else if(n<=9L)3L else 4L
  nr <- ceiling(n/nc)
  # 留出容纳 24 天和大字号的空间。每页至少有一行，少量通道时适当放宽。
  w <- max(8.6,1.6+nc*4.15)*max(1,pt/14)
  rh <- if(nr<=2L).235 else .17
  h <- max(4.5,1.62+nr*(.53+max(1.04,ndays*rh)))*max(.84,pt/12)
  list(width=w,height=h,cols=nc)
}
page_plot <- function(a,j,cn,limits,idx,pt,raw=FALSE) {
  n <- length(cn)
  size <- page_size(n,length(idx),pt)
  nc <- size$cols
  w <- size$width
  h <- size$height
  lab <- paste0("Ch ",substring(cn,3),"     [0-",vapply(limits,function(v)
    format(v,trim=TRUE,scientific=FALSE),character(1)),"]")
  values <- if(raw)a$raw[[j]]$counts else a$x[[j]]
  flag <- if(raw)geometry(a$raw[[j]]$flagged,a,idx)$value else NULL
  # 每格标出各自的计数上限。仅在绘图时把柱高换算为所在行的比例。
  r <- do.call(rbind,lapply(seq_along(cn),function(i) {
    d <- geometry(values[,cn[i]],a,idx)
    show <- is.na(d$value)|d$value>0
    if(raw){
      d$flagged <- flag
      show <- show | flag
    }
    d <- d[show,,drop=FALSE]
    d$value <- pmin(d$value,limits[i])/limits[i]
    d$panel <- factor(rep(lab[i],nrow(d)),levels=lab)
    d
  }))
  key <- data.frame(panel=factor(lab,levels=lab))
  tag <- paste0(a$info$group[j],"    |    ",a$info$file[j])
  if(raw)tag <- paste0(tag,"    |    Raw activity")
  p <- draw(NULL,a,idx,tag,1,pt,panels=r) +
    ggplot2::geom_blank(data=key,inherit.aes=FALSE) +
    ggplot2::facet_wrap(ggplot2::vars(panel),ncol=nc,dir="h",drop=FALSE) +
    ggplot2::theme(
      strip.background=ggplot2::element_blank(),
      strip.text=ggplot2::element_text(face="bold",colour="#183648",size=pt*.89,
        hjust=.5,margin=ggplot2::margin(t=2,b=4)),
      panel.spacing.x=grid::unit(pt*3.2,"pt"),panel.spacing.y=grid::unit(.8,"lines"),
      axis.text.y.left=ggplot2::element_text(size=pt*.71,margin=ggplot2::margin(r=5)),
      axis.text.x.top=ggplot2::element_text(size=pt*.75,margin=ggplot2::margin(b=5)),
      axis.text.x.bottom=ggplot2::element_text(size=pt*.76),
      axis.title.y=ggplot2::element_text(size=pt,margin=ggplot2::margin(r=9)),
      axis.title.x=ggplot2::element_text(size=pt,margin=ggplot2::margin(t=5)),
      plot.caption=ggplot2::element_text(size=pt*.96,colour="#183648",hjust=.5,
        margin=ggplot2::margin(t=7)),
      plot.margin=ggplot2::margin(11,17,13,12))
  list(plot=p,width=w,height=h)
}
figures <- function(a,opts,where) {
  group <- opts$layout!=2L
  indiv <- opts$layout!=1L
  gm <- if(is.null(opts$group_source))1L else opts$group_source
  variants <- if(!group)integer() else if(gm==3L)1:2 else gm
  raw <- indiv && isTRUE(opts$channel_source==1L)
  src <- if(is.null(opts$channel_source))2L else opts$channel_source
  display <- panel_set(a,src)
  requested <- sprintf("Ch%02d",sort(unique(opts$channels)))
  picks <- lapply(display,function(x)intersect(requested,colnames(x)))
  if(indiv&&!any(lengths(picks))){
    cat("没有满足条件的通道，跳过通道合图。\n")
    indiv <- FALSE
  }
  sets <- list(a$x)
  if(!is.null(a$selection))sets[[2]] <- fourier_set(a)
  means <- lapply(sets,function(xx)lapply(xx,function(x)if(ncol(x))bins(x)$mean else NULL))
  gl <- if(opts$group_max==0)max_for(unlist(means[variants],recursive=FALSE)) else opts$group_max
  il <- opts$individual_max
  folders <- c("Groups","Groups_Fourier")
  for(mode in variants)dir.create(file.path(where,folders[mode]))
  mode <- 1L
  if(indiv)dir.create(file.path(where,"Individuals"))
  pages <- ft_page_index(seq_along(a$days))
  rec <- list()
  stem <- function(j) paste0(a$info$sheet[j],"_",substr(gsub("[^[:alnum:]_.-]","_",a$info$group[j]),1,54))
  suffix <- function(k)if(length(pages)>1L)sprintf("_%02d",k) else ""
  # 索引按真实分箱计数，不重复统计每行右半的次日。跨页时各页只算自己的日期。
  record <- function(fn,tag,vals,limit,idx,pdf,page,channel="",panel=NA_integer_,j=NULL) {
    per <- 1440L%/%a$settings$bin
    rows <- seq.int((idx[1]-1L)*per+1L,tail(idx,1)*per)
    y <- vals[rows]
    rec[[length(rec)+1L]] <<- data.frame(figure=fn,label=tag,scale_max=limit,
      clipped_bins=sum(y>limit,na.rm=TRUE),missing_bins=sum(is.na(y)),bin_min=a$settings$bin,
      from=a$days[idx[1]],to=a$days[tail(idx,1)],font_pt=opts$pt,
      pdf=pdf,pdf_page=page,channel=channel,panel=panel,png=paste0(fn,".png"),
      source=if(is.null(j))c("group_mean","fourier_mean")[mode] else c("raw","retained","fourier")[src],
      in_group=if(is.null(j))NA else channel%in%colnames(a$x[[j]]),
      in_fourier=if(is.null(j)||is.null(a$selection))NA else channel%in%colnames(sets[[2]][[j]]),
      activity_counts=if(is.null(j)||all(is.na(y)))NA_real_ else sum(y,na.rm=TRUE),
      flagged_bins=if(raw&&!is.null(j))sum(a$raw[[j]]$flagged[rows]) else NA_integer_)
  }
  pdf_open <- function(path,w,h) {
    if(capabilities("cairo"))grDevices::cairo_pdf(path,width=w,height=h,onefile=TRUE)
    else grDevices::pdf(path,width=w,height=h,useDingbats=FALSE,onefile=TRUE)
  }
  build <- function(p,w,h) {
    grDevices::pdf(NULL,width=w,height=h)
    tryCatch(ggplot2::ggplotGrob(p),finally=grDevices::dev.off())
  }
  for(j in seq_along(a$x)){
    g <- a$info$group[j]
    if(group)for(mode in variants){
      n <- ncol(sets[[mode]][[j]])
      if(!n){
        cat("  ",g,"   Fourier 达标 n = 0，跳过该组达标平均图。\n",sep="")
        next
      }
      for(k in seq_along(pages)){
      idx <- pages[[k]]
      fn <- file.path(folders[mode],paste0(stem(j),"_mean",suffix(k)))
      tag <- paste0(g,"   (n = ",n,")",if(mode==2L)"    |    DD Fourier" else "")
      vals <- means[[mode]][[j]]
      p <- draw(vals,a,idx,tag,gl,opts$pt)
      w <- max(10,opts$pt*.73)
      h <- max(4.6,1.65+length(idx)*.51)*opts$pt/12
      grob <- build(p,w,h)
      dest <- file.path(where,fn)
      ggplot2::ggsave(paste0(dest,".png"),plot=grob,width=w,height=h,units="in",dpi=300,bg="white")
      pdf_open(paste0(dest,".pdf"),w,h)
      tryCatch({grid::grid.newpage();grid::grid.draw(grob)},finally=grDevices::dev.off())
      record(fn,tag,vals,gl,idx,paste0(fn,".pdf"),1L)
      }
    }
  }
  if(indiv){
    # 共用一个 PDF 画布，尺寸取最大页。较小的页按原比例居中，避免拉伸。
    which_groups <- which(lengths(picks)>0L)
    sizes <- lapply(which_groups,function(j)page_size(length(picks[[j]]),length(pages[[1]]),opts$pt))
    w <- max(vapply(sizes,function(x)x$width,numeric(1)))
    h <- max(vapply(sizes,function(x)x$height,numeric(1)))
    pdf_name <- "Individuals/All_channels.pdf"
    pdf_open(file.path(where,pdf_name),w,h)
    device <- grDevices::dev.cur()
    page <- 0L
    tryCatch({
      for(j in which_groups){
        cn <- picks[[j]]
        limits <- if(il>0)rep(il,length(cn)) else
          vapply(cn,function(id)max_for(list(display[[j]][,id])),numeric(1))
        for(k in seq_along(pages)){
          idx <- pages[[k]]
          page <- page+1L
          fn <- file.path("Individuals",paste0(stem(j),"_channels",suffix(k)))
          cat("  合图第 ",page," 页   ",a$info$group[j],"   ",length(cn)," 个通道\n",sep="")
          use <- a
          if(src==3L)use$x <- display
          pp <- page_plot(use,j,cn,limits,idx,opts$pt,raw)
          grob <- build(pp$plot,pp$width,pp$height)
          grid::grid.newpage()
          grid::pushViewport(grid::viewport(width=grid::unit(pp$width,"inches"),
                                            height=grid::unit(pp$height,"inches")))
          grid::grid.draw(grob)
          grid::popViewport()
          ggplot2::ggsave(file.path(where,paste0(fn,".png")),plot=grob,width=pp$width,height=pp$height,
                          units="in",dpi=300,bg="white",limitsize=FALSE)
          for(i in seq_along(cn))record(fn,paste0(a$info$group[j],"    ",cn[i]),
            display[[j]][,cn[i]],limits[i],idx,pdf_name,page,cn[i],i,j)
        }
      }
    },finally=grDevices::dev.off(which=device))
    cat("通道合图已保存到 Individuals/All_channels.pdf，共 ",page," 页。每页另存一张 PNG。\n",sep="")
  }
  if(!length(rec)){
    cat("所选条件下没有可绘制的图。保留分组、名单和原始记录。\n")
    return(data.frame())
  }
  index <- do.call(rbind,rec)
  if(any(index$clipped_bins>0))cat("有活动柱超过纵轴上限，图中截短显示，Excel 计数不变。详见 Figures.csv。\n")
  write_excel_csv(index,file.path(where,"Figures.csv"))
  index
}

# 与 1.8 一致，只使用手动选中的名单，从不搜索其它 QC 文件夹。
# ---- 共同时间范围、实验日与绘图窗口纯函数 ----
ft_time_bounds <- function(z) {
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
ft_plot_window <- function(begin, total, from, count) {
  days <- from - 1 + seq_len(count)
  first <- begin + (from - 1) * 1440
  end <- first + count * 1440
  times <- first - 1 + seq_len(count * 1440)
  list(days = days, first = first, end = end, times = times)
}
ft_page_index <- function(days) split(days, (days - 1L) %/% 24L)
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
  cap <- function(key,label,def=0)repeat{
    v <- suppressWarnings(as.numeric(ask(key,paste0(label,"纵轴上限（0 = ",if(key=="group_max")"所有组统一自动定标" else "逐通道自动定标","）"),def)))
    if(length(v)==1&&is.finite(v)&&v>=0)return(v)
    invalid("请输入 0 或正数。")
  }
  cat("\n双绘节律图 1.3  |  每行 48 小时  |  回车用默认值，Q 退出\n",
    "选 Fourier_selection.csv 复用达标名单，或选 Channel_selection.csv、Monitor TXT、Actogram.xlsx。\n",sep="")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path))return(invisible(NULL))
  if(length(path)!=1L||!file.exists(path)||dir.exists(path))ct_stop("请选择一份文件。")
  path <- normalizePath(path,winslash="/",mustWork=TRUE)
  replot <- grepl("[.]xlsx$",path,ignore.case=TRUE)
  q <- NULL
  ft <- NULL
  if(!replot){
    if(tolower(basename(path))%in%c("channel_selection.csv","fourier_selection.csv")){
      chosen <- qc_selection(path)
      files <- chosen$path
      q <- chosen$q
      if(tolower(basename(path))=="fourier_selection.csv"){
        ft <- q <- check_selection(q)
        cat("已核对 DD ",q$dd_from[1],"–",q$dd_to[1]," 的名单，强度阈值 ",q$threshold[1],"。绘图时段可独立选择。\n",sep="")
        print(q[,c("group","n","fourier_n","state")],row.names=FALSE)
      }
      if(!is.null(config$groups)||!is.null(config$exclude))ct_stop("已选择确认名单，不能再指定分组或删除通道。")
    } else if(grepl("^Monitor[0-9]+.*[.]txt$",basename(path),ignore.case=TRUE)){
      files <- ct_batch(path)
    } else ct_stop("新分析请选择 Monitor TXT、Channel_selection.csv 或 Fourier_selection.csv。")
    if(!length(files))ct_stop("目录中未找到同批 Monitor 数据。")
  }
  needs <- c(ggplot2="3.4.0",ggetho="0.3.7",openxlsx="4.2.5")
  available <- function(k)requireNamespace(k,quietly=TRUE)&&utils::packageVersion(k)>=needs[[k]]
  miss <- names(needs)[!vapply(names(needs),available,logical(1))]
  if(length(miss)){
    cat("需要安装或更新 ",paste(miss,collapse=", "),"\n")
    if(!batch&&toupper(ask("install","从 CRAN 安装？Y 安装，N 退出","Y"))=="Y")
      utils::install.packages(miss,repos="https://cloud.r-project.org")
    if(!all(vapply(miss,available,logical(1))))ct_stop("请安装依赖包并重启 R。")
  }
  if(replot){
    a <- read_book(path)
    home <- dirname(path)
    cat("已读取原工作簿。日期、分箱、组名和保留通道不变。\n")
  }else{
    home <- dirname(files[1])
    md <- unname(tools::md5sum(files))
    if(anyNA(md)||(!is.null(q)&&!identical(tolower(md),tolower(q$md5))))ct_stop("原始文件无法核对。")
    z <- lapply(files,function(f){cat("读取 ",basename(f),"\n");ct_read(f)})
    bounds <- ft_time_bounds(z)
    lo <- bounds$lo
    hi <- bounds$hi
    cat("共同时间范围  ",ct_fmt(lo)," 至 ",ct_fmt(hi),"\n",sep="")
    setting <- function(k,def)if(!is.null(q)&&k%in%names(q))q[[k]][1] else def
    if(is.null(ft)){
      on <- clock_input("on","实验日起点／参考开灯时间",setting("on","08:00"))
      off <- clock_input("off","参考关灯时间",setting("off",clock(ct_clock(on)+720)))
    } else {
      on <- ft$on[1]
      off <- ft$off[1]
      cat("沿用原灯控设置  ",on," / ",off,"\n",sep="")
    }
    if(off==on)ct_stop("开灯和关灯时刻不能相同。")
    begin <- ft_day_begin(lo,ct_clock(on))
    total <- ft_day_total(hi,begin)
    if(total<1)ct_stop("按此起点没有完整实验日。")
    full <- ft_full_days_grid(begin,total)
    guess <- ft_guess_ld(z,full)
    defld <- if(length(unique(guess))==1&&!anyNA(guess))guess[1] else ""
    if(is.null(ft)){
      cat("共 ",total," 天。第 10 列仅供预填，LD 天数按灯控记录确认。\n",sep="")
      ld <- num("ld","从文件开头连续几天为 LD？全 DD 填 0",setting("ld",defld),0:total)
    } else {
      ld <- ft$ld[1]
      if(ct_fmt(begin)!=ft$batch_start[1]||ld+ft$dd_to[1]>total||
        ct_fmt(begin+(ld+ft$dd_from[1]-1)*1440)!=ft$start[1]||
        ct_fmt(begin+(ld+ft$dd_to[1])*1440-1)!=ft$end_inclusive[1])ct_stop("绘图文件与 Fourier 时间范围不符。")
      cat("绘图从实验第 1 天开始编号。连续两次回车可画全部 LD 和 DD。\n")
    }
    tt <- seq_len(total)
    print(data.frame(day=tt,period=labels_day(tt,ld),start=ct_fmt(begin+(tt-1)*1440)),row.names=FALSE)
    from <- num("from","从第几天开始",1,tt)
    count <- num("count","连续画几天",total+1-from,seq_len(total+1-from))
    win <- ft_plot_window(begin,total,from,count)
    days <- win$days
    first <- win$first
    end <- win$end
    times <- win$times
    cat("本次时段  ",ct_fmt(first)," 至 ",ct_fmt(end),"（不含终点）\n",sep="")
    if(!is.null(q)){
      beyond <- any(q$start>ct_fmt(first)|q$end_inclusive<ct_fmt(end-1))
      if(beyond&&!is.null(ft))cat("已将同一份 DD 达标名单用于整个绘图时段，请复核个体在该时段是否有效。\n")
      if(beyond&&is.null(ft)){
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
      cat("手动分组。排除的通道不参与组平均，仍可在原始通道合图中查看。\n")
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
    z <- lapply(z,frame,t=times)
    issue_rows <- lapply(z,function(d){
      j<-which(d$status!="1")
      if(length(j))data.frame(file=d$file,time=ct_fmt(d$t[j]),status=d$status[j])
    })
    issues <- do.call(rbind,issue_rows)
    if(is.null(issues))issues <- data.frame(file=character(),time=character(),status=character())
    if(nrow(issues))cat("有 ",nrow(issues)," 条缺测或异常。分析表对应时段留空，Raw 工作表保留可读计数并标记。详见 Status。\n",sep="")
    b <- num("bin","每柱分钟数  1、5、10、15、20、30、60",5,c(1,5,10,15,20,30,60))
    if(length(times)/b>1048575||nrow(issues)>1048575)ct_stop("超过 Excel 单表行数上限，请分段生成。")
    s <- data.frame(version="WP1",on=on,off=off,ld=ld,from=from,count=count,bin=b,
                    start=ct_fmt(first),end_exclusive=ct_fmt(end),selection=if(!is.null(ft))"Fourier_selection.csv" else if(is.null(q))"manual" else "Channel_selection.csv")
    x <- lapply(seq_along(z),function(i){
      keep <- setdiff(1:32,if(exclude[i]=="0")integer() else ct_delete(exclude[i]))
      d <- sum_bin(z[[i]]$x[,keep,drop=FALSE],b)
      colnames(d)<-sprintf("Ch%02d",keep)
      d
    })
    info <- data.frame(sheet=sprintf("M%02d",seq_along(z)),file=basename(files),group=groups,
        n=vapply(x,ncol,integer(1)),excluded=exclude,
        retained=vapply(x,function(u)paste(as.integer(sub("Ch","",colnames(u))),collapse=","),character(1)),
        md5=md,stringsAsFactors=FALSE)
    a <- list(info=info,settings=s,x=x,first=first,days=days,raw=lapply(z,raw_bins,b=b),selection=ft)
  }
  print(a$info[,c("file","group","n","excluded")],row.names=FALSE)
  linked <- !is.null(a$selection)
  if(linked){
    cat("DD 达标名单只包含人工保留且强度达标的通道。整段图使用同一份名单。\n")
    print(a$selection[,c("group","n","fourier_n","threshold","state")],row.names=FALSE)
  } else cat("组平均按人工保留名单计算。要查看达标个体，请选择 Fourier_selection.csv。\n")
  lay <- num("layout","出图  1 仅组平均图  2 仅通道合图  3 两者都画",1,1:3)
  gm <- if(linked&&lay!=2L)num("group_source","组平均  1 人工保留  2 仅 Fourier 达标  3 两种分别画",2,1:3) else 1L
  if(!linked&&isTRUE(config$group_source>1L))ct_stop("请先选择 Fourier_selection.csv。")
  ids <- 1:32
  src <- 2L
  if(lay!=1L){
    src <- num("channel_source",paste0("通道合图  1 原始 32 个通道  2 人工保留",if(linked)"  3 仅 Fourier 达标" else ""),2,if(linked)1:3 else 1:2)
    if(src==1L){
      if(replot)a$raw <- read_raw(a,path)
      if(any(vapply(a$raw,function(r)any(r$flagged),logical(1))))
        cat("原始合图中橙色标出异常或缺测时段，保留实际读到的计数，仅供复核。组平均剔除异常分箱。\n")
    }
    display <- panel_set(a,src)
    if(!any(vapply(display,ncol,integer(1))>0L))cat("本次没有达标个体，通道合图将跳过。\n") else repeat{
      scope <- c("原始 32 个通道","人工保留的全部通道","所有 Fourier 达标通道")[src]
      ids <- ct_delete(ask("channels",paste0("回车显示",scope,"，也可按原编号指定，如 1,3,5-8"),"1-32"))
      if(length(ids)&&!anyNA(ids)&&any(vapply(display,function(m)any(sprintf("Ch%02d",ids)%in%colnames(m)),logical(1))))break
      invalid("请输入至少一个在当前显示范围内的通道号。")
    }
    for(i in seq_along(display)){
      nshow <- sum(colnames(display[[i]])%in%sprintf("Ch%02d",ids))
      cat("  ",a$info$group[i],"   人工保留 ",a$info$n[i],
          if(linked)paste0("   Fourier 达标 ",a$selection$fourier_n[i])else "",
          "   合图显示 ",nshow," 个通道\n",sep="")
    }
  }
  cat("纵轴上限指每 ",a$settings$bin," 分钟的活动计数上限。正数固定上限，超出时只截短柱高，实际计数不变。\n",sep="")
  opt <- list(layout=lay,group_source=gm,channel_source=src,channels=ids,pt=num("pt","图中文字大小（8–18 磅）",12,8:18),
     group_max=if(lay!=2L)cap("group_max","组平均图") else 0,
     individual_max=if(lay!=1L)cap("individual_max","通道合图",50) else 0)
  if(toupper(ask("confirm","确认生成？Y 继续，N 退出","Y"))!="Y")return(invisible(NULL))
  out <- file.path(home,paste0(if(replot)"Wplot_redraw_"else "Wplot_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  dest <- out
  h <- 1L
  while(file.exists(dest)){h<-h+1L;dest<-paste0(out,"_",h)}
  out <- dest
  if(!dir.create(out,showWarnings=FALSE))ct_stop("无法创建输出目录，请检查写入权限。")
  cat("结果目录  ",out,"\n",sep="")
  if(!replot){
    if(!identical(unname(tools::md5sum(files)),md))ct_stop("原始文件已改变，请重试。")
    cat("正在写入 Actogram.xlsx 和 Legacy。\n")
    book(a,out,issues)
    save_legacy(z,a,out,files)
  }
  if(linked)write_excel_csv(a$selection,file.path(out,"Selection_used.csv"))
  index <- figures(a,opt,out)
  cat("完成。每行左侧是当天，右侧是次日。末行右侧无数据。\n",
    "DD 浅灰与深灰按原灯控投影，实际均为恒暗。图中没有添加相位拟合线。\n",sep="")
  if(!batch&&interactive()&&.Platform$OS.type=="windows")try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(list(folder=out,info=a$info,settings=a$settings,figures=index,selection=a$selection))
}

})
message("已加载 wplot_auto() 1.3  |  双绘节律图")
