# DAM Auto | LD 早晚峰与活动上升时间 1.2 | R 4.1+ | UTF-8
# RStudio 打开文件，点 Source，在 Console 输入 ld_peak_auto()。
# 新数据可选择 Channel_selection.csv 或 Monitor TXT。选择 1.1 或 1.2 工作簿可直接更换算法重算。
# 例如 ld_peak_auto(path, list(algorithm="LOESS",basis=3))。三种方法沿用 0.5 的基准设置。
# 新分析默认 LOESS，也可选 SG、Gaussian 或 1.0 的 SG_nearest、raw_max、SG_max。
# 旧批处理的 method=1/2/3 含义不变。新批处理推荐写 algorithm 名称，避免混淆菜单序号。
# 请使用研究方案预先确定的主算法。算法对照不按显著性切换。只分析 LD，不使用 DD 筛选。
ld_peak_auto <- local({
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
# R 的 signal 包提供 SG 系数。日均轮廓首尾相接，逐日记录只使用所选时段的真实相邻分钟。
smooth_vec <- function(x,kernel,wrap=FALSE){
  h <- length(kernel)%/%2
  if(wrap)x <- c(tail(x,h),x,head(x,h))
  y <- as.numeric(stats::filter(x,rev(kernel),sides=2))
  if(wrap)y <- y[seq_len(length(y)-2*h)+h]
  y
}
peak_candidates <- function(y,gap){
  # 先找局部正峰。平顶取中间偏早一分钟，距离太近保留较高峰。
  r <- rle(round(y,10))
  v <- r$values
  right <- cumsum(r$lengths)
  if(length(v)<3L)return(integer())
  i <- which(v>0 & v>c(Inf,head(v,-1)) & v>c(tail(v,-1),Inf))
  pos <- right[i]-r$lengths[i]%/%2L
  keep <- integer()
  for(j in pos[order(-y[pos],pos)])if(all(abs(keep-j)>=gap))keep <- c(keep,j)
  sort(keep)
}
seasons <- c("Morning","Evening")
anchor <- function(s,section)if(section=="Morning")0L else as.integer(s$light)
peak_window <- function(s,section){
  if(section=="Morning")seq.int(-s$m_before,s$m_after) else seq.int(-s$e_before,s$e_after)
}
rise_window <- function(s,section){
  duration <- if(section=="Morning")s$m_rise else s$e_rise
  seq.int(-duration,if(s$endpoint==1L)-1L else 0L)
}
show_clock <- function(minutes){
  out <- rep(NA_character_,length(minutes))
  ok <- is.finite(minutes)
  out[ok] <- clock(round(minutes[ok])%%1440)
  out
}
# 按相对开关灯的有符号分钟计算，跨 ZT 0 的两个峰不会被平均到中午。
measure <- function(x,y,at,section,s,wrap=FALSE){
  win <- peak_window(s,section)
  rise <- rise_window(s,section)
  z0 <- anchor(s,section)
  index <- function(w){
    q <- at+w
    if(wrap)return(q%%1440+1L)
    q[q<0|q>=length(x)] <- NA_integer_
    q+1L
  }
  raw <- x[index(win)]
  sm <- y[index(win)]
  to <- function(v)if(!length(v))NA_real_ else as.numeric(v[1])
  mx <- function(v){
    if(any(!is.finite(v))||max(v)<=1e-10||diff(range(v))<1e-10)return(NA_integer_)
    which.max(round(v,10))
  }
  raw_id <- mx(raw)
  sg_id <- if(is.na(raw_id))NA_integer_ else mx(sm)
  cand <- integer()
  if(is.finite(sg_id)){
    ext <- y[index(c(win[1]-1L,win,tail(win,1)+1L))]
    if(all(is.finite(ext)))cand <- peak_candidates(ext,s$distance)-1L
  }
  # 采用 PHASE 的邻近目标 ZT 思路，并在用户指定的窗内限制候选。
  loc <- if(length(cand))cand[order(abs(win[cand]),-sm[cand],win[cand])[1]] else NA_integer_
  id <- c(loc,raw_id,sg_id)[s$method]
  use_raw <- s$method==2L
  line <- if(use_raw)raw else sm
  off <- to(win[id])
  height <- to(line[id])
  amp <- NA_real_
  if(is.finite(id)&&id>1L)amp <- height-min(line[seq_len(id-1L)])
  # 10% 是本工具的复核提示，只用来定位弱候选，不是统计阈值。
  ratio <- if(is.finite(id)&&!use_raw)height/max(sm) else NA_real_
  support <- if(is.finite(id))sum(raw[abs(win-off)<=15L]) else NA_real_
  flags <- character()
  if(!is.finite(off)){
    flags <- if(anyNA(raw)||(!use_raw&&anyNA(sm)))"incomplete_window" else if(is.na(raw_id))
      "flat_or_inactive" else "no_local_peak"
  }else{
    if(is.finite(ratio) && ratio<.10)flags <- c(flags,"weak_candidate")
    if(support==0)flags <- c(flags,"no_nearby_counts")
    if(!use_raw && !is.na(sg_id) && id!=sg_id)flags <- c(flags,"not_SG_maximum")
    if(abs(off)<=s$guard)flags <- c(flags,"near_switch")
    if(!use_raw && abs(off)<=s$width%/%2L)flags <- c(flags,"SG_spans_switch")
    if(id %in% c(1L,length(win)))flags <- c(flags,"window_edge")
    if(!use_raw && length(cand)>1L)flags <- c(flags,"multiple_candidates")
    if(sum(abs(line-height)<1e-10)>1L)flags <- c(flags,"tied_height")
    if(is.finite(raw_id)&&abs(win[raw_id])<=s$guard)flags <- c(flags,"raw_max_near_switch")
    if(!is.finite(amp)||amp<=1e-10)amp <- NA_real_
  }
  # 日文方法图的独立指标：在转换前窗口中找全局最低点，再找它之后的最高点。
  # 默认只让峰和谷出现在开关灯之前。居中 SG 的输入仍可能跨过开关灯时刻。
  rv <- (if(use_raw)x else y)[index(rise)]
  rx <- x[index(rise)]
  valley <- summit <- duration <- bottom <- top <- NA_real_
  notes <- character()
  if(anyNA(rv)||anyNA(rx))notes <- "incomplete_window" else if(diff(range(rx))<1e-10 ||
       diff(range(rv))<1e-10)notes <- "flat_or_inactive" else {
    a <- which.min(round(rv,10))
    valley <- rise[a]
    bottom <- rv[a]
    if(a<length(rv)){
      b <- a+which.max(round(rv[-seq_len(a)],10))
      if(rv[b]>max(0,bottom)+1e-10){
        summit <- rise[b]
        duration <- summit-valley
        top <- rv[b]
        if(a==1L||b==length(rv))notes <- c(notes,"window_edge")
        if(bottom< -1e-10)notes <- c(notes,"negative_SG_min")
        if(!use_raw&&summit>= -(s$width%/%2L))notes <- c(notes,"SG_spans_switch")
        if(sum(abs(rv-bottom)<1e-10)>1L||sum(abs(rv[-seq_len(a)]-top)<1e-10)>1L)
          notes <- c(notes,"tie_first_used")
      }
    }
    if(!is.finite(duration))notes <- "no_subsequent_rise"
  }
  list(section=section,peak_min=off,peak_ZT_h=(z0+off)%%1440/60,
       peak_clock=show_clock(s$on_min+z0+off),height=height,amplitude=amp,rise_min=duration,
       trough_min=valley,rise_top_min=summit,trough_value=bottom,rise_top_value=top,
       raw_max_min=to(win[raw_id]),sg_max_min=to(win[sg_id]),sg_nearest_min=to(win[loc]),
       peak_fraction=ratio,raw_sum_15min_each_side=support,
       candidates_min=paste(win[cand],collapse=","),peak_flags=paste(flags,collapse=" | "),
       rise_flags=paste(notes,collapse=" | "))
}
row_table <- function(x){
  rows <- lapply(names(x[[1]]),function(key)unlist(lapply(x,'[[',key),use.names=FALSE))
  as.data.frame(setNames(rows,names(x[[1]])),stringsAsFactors=FALSE)
}
# 每只果蝇每天一个原始窗口。另存完整日合成的 24 小时轮廓，组曲线等权平均个体。
calculate <- function(z,sel,s,times,out){
  kernel <- signal::sgolay(3L,s$width)[(s$width+1L)%/%2L,]
  legacy <- file.path(out,"Legacy")
  dir.create(legacy)
  writeLines(c("LD peak analysis is new. There was no equivalent historical result file.",
    "Each TXT contains observed source rows in the selected LD interval, all 32 channels and the original status.",
    "No synthetic timestamps, zeros or DD samples were added. See Days for missing or invalid records.",
    "Profiles in the main workbook are means of complete valid 24 h LD days. Only retained channels enter comparisons."),
    file.path(legacy,"Legacy_readme.txt"))
  per <- daily <- gp <- days <- sheets <- curves <- list()
  for(i in seq_along(z)){
    d <- z[[i]]
    g <- sel$group[i]
    cat("  ",i," / ",length(z),"   ",g,"\n",sep="")
    idx <- match(times,d$t)
    valid <- !is.na(idx)&d$status[idx]=="1"
    ok <- colSums(matrix(valid,1440L))==1440L
    days[[i]] <- data.frame(file=d$file,group=g,day=s$first:s$last,
      start=ct_fmt(times[seq(1,length(times),by=1440L)]),missing=colSums(matrix(is.na(idx),1440L)),
      bad_status=colSums(matrix(!is.na(idx)&!valid,1440L)),used_for_profile=ok)
    lines <- readLines(sel$path[i],warn=FALSE,encoding="UTF-8")
    writeLines(lines[d$line[idx[!is.na(idx)]]],file.path(legacy,d$file),useBytes=TRUE)
    ids <- setdiff(1:32,if(sel$exclude[i]=="0")integer() else ct_delete(sel$exclude[i]))
    prof <- filt <- matrix(NA_real_,1440L,length(ids))
    sel$complete_days[i] <- sum(ok)
    for(k in seq_along(ids)){
      ch <- ids[k]
      x <- d$x[idx,ch]
      y <- smooth_vec(x,kernel)
      avg <- if(any(ok))rowMeans(matrix(x,1440L)[,ok,drop=FALSE]) else rep(NA_real_,1440)
      sg <- smooth_vec(avg,kernel,TRUE)
      prof[,k] <- avg
      filt[,k] <- sg
      key <- list(file=d$file,group=g,channel=ch)
      for(section in seasons){
        z0 <- anchor(s,section)
        per[[length(per)+1L]] <- c(key,list(complete_days=sum(ok)),measure(avg,sg,z0,section,s,TRUE))
        for(dd in seq_along(ok)){
          at <- (dd-1L)*1440L+z0
          daily[[length(daily)+1L]] <- c(key,list(day=s$first+dd-1L,switch_time=ct_fmt(times[at+1])),
                                             measure(x,y,at,section,s))
        }
      }
    }
    names <- sprintf("Ch%02d",ids)
    colnames(prof) <- names
    sheets[[sprintf("P%02d",i)]] <- data.frame(ZT_min=0:1439,prof,check.names=FALSE)
    a <- rowMeans(prof)
    b <- rowMeans(filt)
    for(section in seasons)gp[[length(gp)+1L]] <- c(list(file=d$file,group=g,n=if(any(ok))length(ids) else 0L),
                                      measure(a,b,anchor(s,section),section,s,TRUE))
    sem <- function(m)if(ncol(m)>1L)apply(m,1,stats::sd)/sqrt(ncol(m)) else rep(NA_real_,1440)
    curves[[i]] <- data.frame(group=g,ZT_min=0:1439,clock=show_clock(s$on_min+0:1439),
                             raw=a,raw_SEM=sem(prof),sg=b,sg_SEM=sem(filt))
  }
  if(!identical(sel$md5,unname(tools::md5sum(sel$path))))ct_stop("原文件在运行时发生变化，请勿使用这次结果。")
  sel$path <- NULL
  list(sel=sel,days=bind(days),per=row_table(per),daily=row_table(daily),
       gp=row_table(gp),curves=bind(curves),profiles=sheets,s=s)
}
local_support <- function(v,w,t){
  if(!is.finite(t))return(NA_real_)
  keep <- w<0 | w>=20L
  mid <- abs(w-t)<=30 & keep
  side <- abs(w-t)>=60 & abs(w-t)<=150 & keep
  if(sum(mid)<20||sum(side)<40)return(NA_real_)
  a <- sum(v[mid]>0)
  total <- a+sum(v[side]>0)
  stats::phyper(a-1L,total,sum(mid|side)-total,sum(mid),lower.tail=FALSE)
}
# 对每种窗口仅构造一次权重矩阵，避免在每只果蝇上重复拟合。无效区不填零。
filters <- local({
  cache <- new.env(parent=emptyenv())
  function(w,mask){
    key <- paste(w[1L],length(w),mask,sep=".")
    if(exists(key,envir=cache,inherits=FALSE))return(cache[[key]])
    n <- length(w)
    valid <- which(w<0|w>=mask)
    if(length(valid)<6L||n<61L)return(NULL)
    mat <- function(half,degree,kind){
      A <- matrix(0,n,n)
      for(i in seq_len(n)){
        ix <- valid[abs(valid-i)<=half]
        t <- (ix-i)/half
        weights <- switch(kind,local=(1-abs(t)^3)^3,uniform=rep(1,length(t)),normal=exp(-4.5*t^2))
        if(sum(weights>0)<=degree)next
        if(!degree){A[i,ix] <- weights/sum(weights);next}
        B <- outer(t,0:degree,"^")
        sol <- tryCatch(solve(crossprod(B,B*weights),c(1,rep(0,degree))),error=function(e)NULL)
        if(!is.null(sol))A[i,ix] <- drop(B %*% sol)*weights
      }
      A
    }
    f <- list(SG=mat(120L,3L,"uniform"),Gaussian=mat(90L,0L,"normal"),LOESS=mat(151L,2L,"local"))
    if(length(cache)>=6L)rm(list=ls(cache),envir=cache)
    cache[[key]] <- f
    f
  }
})
# 所有不同日对的几何均值取平均。利用平方展开式避免显式建立 n(n-1)/2 个日对。
recurrence <- function(M){
  n <- ncol(M)
  if(n<2L)return(as.numeric(M[,1L]))
  pmax(0,(rowSums(sqrt(M))^2-rowSums(M))/(n*(n-1)))
}
# 峰的形状检查全部共用，突出度从窗内两侧可达到的较高谷底计算。
pick <- function(y,w,v,mask=10L){
  empty <- list(t=NA_real_,double=FALSE,width=NA_real_,pk=NULL)
  if(any(!is.finite(y))||max(y)<1e-8||diff(range(y))<1e-8)return(empty)
  u <- round(y,10)
  ids <- peak_candidates(u,1L)
  if(!length(ids))return(empty)
  one <- function(i){
    a <- i:1L; b <- i:length(u)
    base <- function(ix){
      k <- match(TRUE,u[ix]>u[i],nomatch=length(ix))
      min(u[ix[seq_len(k)]])
    }
    pr <- u[i]-max(base(a),base(b))
    cut <- u[i]-pr/2
    dist <- function(ix){
      j <- match(TRUE,u[ix]<=cut)
      if(is.na(j)||j<2)return(0)
      j-2+(u[ix[j-1L]]-cut)/(u[ix[j-1L]]-u[ix[j]])
    }
    width <- dist(a)+dist(b)
    edge <- min(i-1,length(y)-i)
    obs <- w[abs(w-w[i])<=30&v>0&(w<0|w>=mask)]
    span <- if(length(obs))diff(range(obs))else 0
    good <- pr>=.20*max(u)&&width>=30&&edge>=30&&length(obs)>=3L&&span>=15
    c(minute=w[i],height=u[i],prominence=pr,width=width,edge=edge,active=length(obs),span=span,eligible=as.numeric(good))
  }
  pk <- t(vapply(ids,one,numeric(8L)))
  pk <- pk[order(-pk[,8],-pk[,3],-pk[,2],pk[,1]),,drop=FALSE]
  ok <- pk[,8]>0
  empty$pk <- pk
  if(!any(ok))return(empty)
  q <- pk[ok,,drop=FALSE]
  list(t=q[1,1][[1]],double=any(q[,3]>=.65*q[1,3]&abs(q[,1]-q[1,1])>60),
       width=unname(q[1,4]),pk=pk)
}
burst_fraction <- function(v,w,t){
  if(!is.finite(t))return(NA_real_)
  ix <- abs(w-t)<=60
  x <- v[ix]; u <- w[ix]
  x[u>=0 & u<10] <- 0
  if(sum(x)<=0||length(x)<10L)return(NA_real_)
  max(diff(c(0,cumsum(x)),lag=10L))/sum(x)
}
# 逐日留一：候选由其余日生成。被留出的原始活动只用于评价该候选。
day_checks <- function(Y,m,w,t){
  n <- ncol(m)
  v <- rowSums(m)
  ys <- rowSums(Y); zs <- rowSums(sqrt(Y))
  one <- function(j){
    d <- pick(Y[,j],w,m[,j])$t
    pred <- NA_real_
    if(n>=2){
      u <- if(n==2L) Y[,3-j] else pmax(0,((zs-sqrt(Y[,j]))^2-(ys-Y[,j]))/((n-1)*(n-2)))
      pred <- pick(u,w,v-m[,j])$t
    }
    score <- local_support(m[,j],w,pred)
    burst <- burst_fraction(m[,j],w,pred)
    stable <- is.finite(pred)&&is.finite(t)&&abs(pred-t)<=45
    pass <- stable&&is.finite(score)&&score<=.05&&is.finite(burst)&&burst<=.5
    c(day=d,pred=pred,score=score,burst=burst,stable=stable,support=pass)
  }
  t(vapply(seq_len(n),one,numeric(6L)))
}
# 控制台编号和旧 config$method 编号分开，旧版批处理脚本可继续使用 1、2、3。
alg_names <- c("SG_nearest","raw_max","SG_max","LOESS","SG","Gaussian")
alg_cn <- c("旧版 SG 最近局部峰","原始最高点","旧版 SG 最高点","LOESS 局部回归","SG 平滑","高斯平滑")
modern_names <- alg_names[4:6]
basis_names <- c("profile","mean_daily","cross_day")
choose_algorithm <- function(ask,invalid,config,previous=4L){
  if(!is.null(config[["method"]])){
    if(!is.null(config[["algorithm"]]))ct_stop("algorithm 和旧版 method 只需指定一项。")
    m <- as.character(config[["method"]])
    if(length(m)!=1L||!m%in%as.character(1:6))ct_stop("旧参数 method 必须是 1–6 的整数。")
    return(as.integer(m))
  }
  order <- c(4L,5L,6L,1L,2L,3L)
  cat("\n本次找峰方法（所有组统一使用）\n",
      "  1  LOESS 局部回归      2  SG 平滑           3  高斯平滑\n",
      "  4  旧版 SG 最近局部峰   5  原始最高点        6  旧版 SG 最高点\n",
      "  前三种采用相同的筛峰规则，拟合跳过开关灯后的前 10 分钟。后面三种沿用 1.0。\n",sep="")
  repeat{
    id <- ask("algorithm",paste0("选择算法，回车使用",alg_cn[previous]),match(previous,order))
    if(length(id)==1L){
      if(id%in%as.character(seq_along(order)))return(order[as.integer(id)])
      a <- match(tolower(id),tolower(alg_names))
      if(!is.na(a))return(a)
    }
    invalid("请输入编号 1–6，或 LOESS、SG、Gaussian、SG_nearest、raw_max、SG_max。")
  }
}
# 工作簿保存所选区间真实存在的全部输入行。用可逆转义避免 Excel 改写制表符和百分号。
# 单独拿出这份工作簿就能重算。每台 Monitor 的原始行在读回时都核对一次。
canonical_digest <- function(lines){
  path <- tempfile()
  on.exit(unlink(path),add=TRUE)
  writeBin(charToRaw(enc2utf8(paste0(paste(lines,collapse="\n"),"\n"))),path)
  unname(tools::md5sum(path))
}
add_records <- function(r,out){
  keys <- r$sel$file
  src <- lapply(seq_along(keys),function(i){
    lines <- readLines(file.path(out,"Legacy",keys[i]),encoding="UTF-8",warn=FALSE)
    data.frame(monitor=i,record=gsub("\t","%09",gsub("%","%25",lines,fixed=TRUE),fixed=TRUE))
  })
  r$records <- bind(src)
  r$sel$window_md5 <- vapply(keys,function(k)
    canonical_digest(readLines(file.path(out,"Legacy",k),encoding="UTF-8",warn=FALSE)),character(1),USE.NAMES=FALSE)
  if(nrow(r$records)>=1048576L||any(nchar(r$records$record)>32000L))
    ct_stop("本次记录超过单张 Excel 表的上限。请缩短 LD 选区或减少文件数量。原始选区已保存至 Legacy。")
  r
}
restore <- function(r,path,folder){
  sel <- r$sel
  if(any(!grepl("^Monitor[0-9]+[^/\\\\]*[.]txt$",sel$file,ignore.case=TRUE))||
     anyDuplicated(tolower(sel$file)))ct_stop("工作簿中 Monitor 文件名无效。")
  if(!is.null(r$records)){
    src <- r$records
    if(!identical(names(src),c("monitor","record"))||anyNA(src)||
       any(!src$monitor%in%seq_len(nrow(sel)))||!"window_md5"%in%names(sel))ct_stop("原始记录表不完整。")
    for(i in seq_len(nrow(sel))){
      lines <- src$record[src$monitor==i]
      lines <- gsub("%25","%",gsub("%09","\t",lines,fixed=TRUE),fixed=TRUE)
      if(!length(lines)||!identical(canonical_digest(lines),sel$window_md5[i]))ct_stop("工作簿内的分钟记录已改变，请使用未编辑的工作簿。")
      writeLines(lines,file.path(folder,sel$file[i]),useBytes=TRUE)
    }
    files <- file.path(folder,sel$file)
  }else{
    files <- file.path(dirname(path),"Legacy",sel$file)
    if(!all(file.exists(files)))return(NULL)
  }
  z <- lapply(files,ct_read)
  s <- r$s
  start <- as.numeric(as.POSIXct(s$start,tz="UTC",format="%Y-%m-%d %H:%M"))/60
  times <- start+seq_len(1440L*(1L+s$last-s$first))-1L
  if(!is.finite(start)||ct_fmt(tail(times,1))!=s$last_time||clock(start%%1440)!=s$on||
     (ct_clock(s$off)-ct_clock(s$on))%%1440!=s$light||s$on_min!=ct_clock(s$on))ct_stop("工作簿中的日期或开关灯设置不一致。")
  for(i in seq_along(z)){
    d <- z[[i]]
    idx <- match(times,d$t)
    missing <- colSums(matrix(is.na(idx),1440))
    bad <- colSums(matrix(!is.na(idx)&d$status[idx]!="1",1440))
    ok <- missing+bad==0L
    a <- r$days[r$days$file==sel$file[i],]
    if(any(!d$t%in%times)||!identical(as.integer(a$day),as.integer(s$first:s$last))||
       any(missing!=a$missing|bad!=a$bad_status|ok!=as.logical(a$used_for_profile)))ct_stop("分钟记录与已有结果的日期或有效性不一致。")
    p <- r$profiles[[i]]
    for(nm in names(p)[-1]){
      v <- matrix(d$x[idx,as.integer(sub("Ch","",nm))],1440)
      avg <- if(any(ok))rowMeans(v[,ok,drop=FALSE])else rep(NA_real_,1440)
      if(!isTRUE(all.equal(avg,as.numeric(p[[nm]]),check.attributes=FALSE,tolerance=1e-8)))ct_stop("原始分钟记录和已有的平均轮廓无法对应。")
    }
  }
  sel$path <- files
  sel$md5 <- unname(tools::md5sum(files))
  list(z=z,sel=sel,times=times)
}
# 三种平滑的输入、屏蔽范围、跨日组合、挑峰规则完全相同。保留另一个平滑算法的结果只供对照。
# 选峰使用 log1p 尺度，与前期检验一致。绘图和峰高通过 expm1 还原到拟合计数尺度。
marked <- function(score,raw,w,s){
  p <- pick(score,w,raw)
  t <- p$t
  id <- match(t,w)
  y <- expm1(score)
  flags <- character()
  if(!is.finite(t)){
    flags <- if(any(!is.finite(raw)))"incomplete_window" else if(max(raw)==0)"inactive" else "no_supported_peak"
  }else{
    if(p$double)flags <- c(flags,"competing_peaks")
    if(abs(t)<=s$guard)flags <- c(flags,"near_switch")
    if(t>=0&&t<10)flags <- c(flags,"inside_mask")
    if(p$width>180)flags <- c(flags,"broad_peak")
    if(!any(abs(w-t)<=15&raw>0&(w<0|w>=10)))flags <- c(flags,"no_nearby_counts")
  }
  cand <- if(!is.null(p$pk))p$pk[p$pk[,8]>0,1]else numeric()
  amp <- if(is.finite(t)&&id>1L)y[id]-min(y[seq_len(id-1L)])else NA_real_
  list(peak_min=t,height=y[id],amplitude=if(is.finite(amp)&&amp>0)amp else NA_real_,
       peak_fraction=if(is.finite(t))y[id]/max(y)else NA_real_,
       raw_sum_15min_each_side=if(is.finite(t))sum(raw[abs(w-t)<=15])else NA_real_,
       candidates_min=paste(cand,collapse=","),peak_flags=paste(flags,collapse=" | "))
}
replace_peaks <- function(d,res,s){
  vals <- row_table(res)
  for(k in names(vals))d[[k]] <- vals[[k]]
  mins <- ifelse(d$section=="Morning",0,s$light)+d$peak_min
  d$peak_ZT_h <- mins%%1440/60
  d$peak_clock <- show_clock(s$on_min+mins)
  d$algorithm <- alg_names[s$method]
  d
}
analyze_series <- function(x,avg,ok,section,s,basis,details=FALSE){
  w <- peak_window(s,section)
  z0 <- anchor(s,section)
  raw_profile <- avg[1L+(w+z0)%%1440L]
  alg <- alg_names[s$method]
  mat <- matrix(NA_real_,length(w),length(ok))
  keep <- rep(FALSE,length(ok))
  for(j in seq_along(ok)){
    idx <- (j-1L)*1440L+1L+z0+w
    if(min(idx)<1L||max(idx)>length(x))next
    mat[,j] <- x[idx]
    keep[j] <- all(ok[(idx-1L)%/%1440L+1L])
  }
  valid <- which(colSums(is.finite(mat))==nrow(mat))
  stopifnot(all(which(keep)%in%valid))
  n <- sum(keep)
  raw_repeat <- if(n)rowMeans(mat[,keep,drop=FALSE])else rep(NA_real_,length(w))
  F <- filters(w,10L)
  if(is.null(F))ct_stop("找峰窗过短。三种新方法的窗口跨度至少为 60 分钟。")
  # 只对可用列拟合，整列有缺测的逐日窗口留空。完整日轮廓和真实逐日窗口分开。
  series <- cbind(raw_profile,mat)
  usable <- c(if(all(is.finite(raw_profile)))1L,1L+valid)
  blank <- rep(NA_real_,length(w))
  lines <- lapply(modern_names,function(k){
    ys <- matrix(NA_real_,length(w),ncol(series))
    if(length(usable))ys[,usable] <- pmax(F[[k]]%*%log1p(series[,usable,drop=FALSE]),0)
    ys
  })
  names(lines) <- modern_names
  one <- function(y){
    daily <- y[,-1,drop=FALSE]
    pair <- if(n)recurrence(daily[,keep,drop=FALSE])else blank
    tt <- vapply(seq_along(ok),function(j)pick(daily[,j],w,mat[,j])$t,numeric(1))
    m <- c(profile=pick(y[,1],w,raw_profile)$t,mean_daily=if(any(is.finite(tt)))mean(tt,na.rm=TRUE)else NA_real_,
           cross_day=pick(pair,w,raw_repeat)$t)
    list(profile=y[,1],pair=pair,daily=daily,peak=m,tt=tt)
  }
  candidates <- lapply(lines,one)
  cur <- candidates[[alg]]
  p <- marked(cur$profile,raw_profile,w,s)
  days <- lapply(seq_along(ok),function(j)marked(cur$daily[,j],mat[,j],w,s))
  cross <- marked(cur$pair,raw_repeat,w,s)
  support <- 0L
  if(n>=2L&&is.finite(cross$peak_min)){
    checks <- day_checks(cur$daily[,keep,drop=FALSE],mat[,keep,drop=FALSE],w,cross$peak_min)
    support <- sum(checks[,"support"])
  }
  flags <- cross$peak_flags
  if(n<2L)flags <- c(flags,if(n)"single_window"else"no_complete_windows") else if(
    is.finite(cross$peak_min)&&support<ceiling(2*n/3))flags <- c(flags,"weak_daily_support")
  cross$peak_flags <- paste(flags[nzchar(flags)],collapse=" | ")
  cross$valid_windows <- n
  cross$supported_windows <- support
  cross$window_days <- paste(s$first-1L+which(keep),collapse=",")
  cross$status <- if(!is.finite(cross$peak_min))"unresolved" else if(nzchar(cross$peak_flags))"review"else"pass"
  comparison <- vapply(candidates,function(v)unname(v$peak[basis]),numeric(1))
  daily_n <- vapply(candidates,function(v)sum(is.finite(v$tt)),integer(1))
  raw <- if(basis==3L)raw_repeat else raw_profile
  display <- lapply(candidates,function(a)if(basis==3L)a$pair else a$profile)
  if(details)return(list(per=p,cross=cross,daily=days,matrix=mat,candidates=candidates,repeat_raw=raw_repeat,keep=keep))
  list(per=p,cross=cross,daily=days,compare=as.list(comparison),daily_n=daily_n,
       curves=display,raw=raw,w=w)
}
# 平均轮廓、逐日和跨日三个表的峰时独立计算。rise_min 始终按 1.0 中的独立上升窗计算。
new_modes <- function(r,z,times,basis){
  s <- r$s
  nr <- nrow(r$per)
  rr <- vector("list",nr)
  gg <- vector("list",nrow(r$gp))
  alg <- alg_names[s$method]
  r$curves$fitted <- r$curves$fitted_SEM <- NA_real_
  for(i in seq_along(z)){
    g <- r$sel$group[i]
    ids <- which(r$per$group==g)
    ok <- r$days$used_for_profile[r$days$group==g]
    idx <- match(times,z[[i]]$t)
    for(j in ids){
      ch <- r$per$channel[j]
      x <- z[[i]]$x[idx,ch]
      avg <- r$profiles[[i]][[sprintf("Ch%02d",ch)]]
      rr[[j]] <- analyze_series(x,avg,ok,r$per$section[j],s,basis)
    }
    for(section in seasons){
      js <- ids[r$per$section[ids]==section]
      w <- peak_window(s,section)
      a <- vapply(rr[js],function(v)v$raw,numeric(length(w)))
      vals <- vapply(rr[js],function(v)expm1(v$curves[[alg]]),numeric(length(w)))
      avg <- rowMeans(vals)
      y <- which(r$curves$group==g)[1L+(w+anchor(s,section))%%1440L]
      r$curves$fitted[y] <- avg
      if(ncol(vals)>1L)r$curves$fitted_SEM[y] <- apply(vals,1,stats::sd)/sqrt(ncol(vals))
      k <- which(r$gp$group==g&r$gp$section==section)
      gg[[k]] <- marked(log1p(avg),rowMeans(a),w,s)
      r$gp$n[k] <- sum(colSums(is.finite(vals))==length(w))
    }
  }
  r$gp <- replace_peaks(r$gp,gg,s)
  r$gp$curve_source <- if(basis==3L)"cross_day"else"profile"
  r$per <- replace_peaks(r$per,lapply(rr,"[[","per"),s)
  # 只保留跨日找峰对应字段，避免把平均轮廓的上升时长误作跨日定义。
  r$cross <- replace_peaks(r$per[,c("file","group","channel","section","complete_days")],lapply(rr,"[[","cross"),s)
  r$daily <- replace_peaks(r$daily,do.call(c,lapply(rr,"[[","daily")),s)
  r$comparison <- cbind(r$per[,c("file","group","channel","section")],basis=basis_names[basis],
                      row_table(lapply(rr,"[[","compare")))
  if(basis==2L)for(k in modern_names)r$comparison[[paste0(k,"_days")]] <-
     vapply(rr,function(a)a$daily_n[[k]],integer(1))
  r$comparison$range_min <- apply(r$comparison[,modern_names],1,function(v)
    if(all(is.finite(v)))diff(range(v))else NA_real_)
  r$comparison$disagree <- is.na(r$comparison$range_min)|r$comparison$range_min>30
  r$displays <- rr
  r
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
  if(j==1L){
    lim <- range(c(vals,0))
    if(diff(lim)==0)return(c(-1,0,1))
    return(pretty(lim+c(-.04,.05)*diff(lim),n=5L))
  }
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
  if(j==1L)p <- p+ggplot2::geom_hline(yintercept=0,colour="#8A99A6",linetype=2,linewidth=.38)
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
  top <- max(0,vals)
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
  w <- openxlsx::createWorkbook(creator="DAM LD peaks")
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
                     max(0,nchar(as.character(d[[k]]),type="width"),na.rm=TRUE)+4),numeric(1))
    widths[!is.finite(widths)] <- 16
    widths <- pmin(95,widths)
    openxlsx::setColWidths(w,sheet,seq_along(widths),widths)
    rows <- 1+seq_len(nrow(d))
    for(j in seq_along(d)){
      k <- names(d)[j]
      if(!grepl("^P[0-9]+$",sheet) && is.numeric(d[[k]]) && !k %in% c("id","days","day","channel","line","n","n_A","n_B","excluded_NA","F_df1","F_df2"))
        openxlsx::addStyle(w,sheet,if(k %in% c("p","p_adj","F_p"))pstyle else value,
                           rows=rows,cols=j,gridExpand=TRUE,stack=TRUE)
      if(k=="significance"){
        ix <- which(d[[k]] %in% c("*","**","***"))
        if(length(ix))openxlsx::addStyle(w,sheet,sigstyle,rows=rows[ix],cols=j,gridExpand=TRUE,stack=TRUE)
      }
    }
  }
  wb <- w; all <- tabs; folder <- dirname(path)
  # 纯表格输出。有的 openxlsx 版本仍会写入指向不存在的空图层的关系，以及只含 A1 的工作表范围。
  # 对本工具自己的文件修正这两项，便于 Excel 以外的读取程序逐行读取数据。
  tmp <- tempfile(fileext=".xlsx")
  openxlsx::saveWorkbook(wb,tmp,overwrite=FALSE)
  target <- file.path(normalizePath(folder,winslash="/"),basename(path))
  if(file.exists(target))stop("同名 Excel 文件已存在。")
  root <- tempfile()
  dir.create(root)
  zip::unzip(tmp,exdir=root)
  edit_xml <- function(path,fun){
    f <- file.path(root,path)
    if(!file.exists(f))return(invisible(NULL))
    x <- readChar(f,nchars=file.info(f)$size,useBytes=TRUE)
    Encoding(x) <- "UTF-8"
    writeBin(charToRaw(enc2utf8(fun(x))),f)
  }
  for(i in seq_along(all)){
    ref <- paste0("A1:",openxlsx::int2col(ncol(all[[i]])),nrow(all[[i]])+1L)
    edit_xml(paste0("xl/worksheets/sheet",i,".xml"),function(s)
        sub('<dimension ref="[^"]+" */>',paste0('<dimension ref="',ref,'"/>'),s))
    edit_xml(paste0("xl/worksheets/_rels/sheet",i,".xml.rels"),function(s)
        gsub('<Relationship [^>]*Target="[^"]*/drawings/[^"]+"[^>]*/>',"",s))
  }
  edit_xml("[Content_Types].xml",function(s)gsub('<Override PartName="/xl/drawings/[^"]+"[^>]*/>',"",s))
  zip::zip(target,files=list.files(root,recursive=TRUE,all.files=TRUE,include.dirs=FALSE),
           root=root,include_directories=FALSE,mode="mirror")

}
write_pair <- function(p,dest,w,h) {
  ggplot2::ggsave(paste0(dest,".png"),plot=p,width=w,height=h,dpi=300,bg="white")
  dev <- if(capabilities("cairo"))grDevices::cairo_pdf else grDevices::pdf
  ggplot2::ggsave(paste0(dest,".pdf"),plot=p,width=w,height=h,device=dev,bg="white")
}
metrics <- data.frame(key=c("peak_min","rise_min","height","amplitude"),
                      file=c("peak_time","rise_duration","peak_height","peak_amplitude"))
metric_axis <- function(j,s)c(if(s=="Morning")"Morning peak relative to lights-on (min)" else
  "Evening peak relative to lights-off (min)",paste(s,"activity-rise duration (min)"),
  paste(s,"peak height (counts/min)"),paste(s,"peak amplitude (counts/min)"))[j]
# 无论采用何种汇总方式，一个通道最多为每项检验贡献一个观测值。
individuals <- function(r,basis){
  cols <- c("file","group","channel","section","complete_days",metrics$key)
  d <- r$per[,cols]
  ids <- function(t)paste(t$file,t$channel,t$section,sep="\r")
  byfly <- split(seq_len(nrow(r$daily)),ids(r$daily))
  ix <- byfly[ids(d)]
  for(k in metrics$key){
    vals <- lapply(ix,function(j)r$daily[[k]][j][is.finite(r$daily[[k]][j])])
    d[[paste0("daily_n_",k)]] <- lengths(vals)
    if(basis==2L)d[[k]] <- vapply(vals,function(y)if(length(y))mean(y) else NA_real_,numeric(1))
  }
  z <- ifelse(d$section=="Morning",0,r$s$light)+d$peak_min
  d$peak_ZT_h <- z%%1440/60
  d$peak_clock <- show_clock(r$s$on_min+z)
  d$basis <- basis_names[basis]
  d$algorithm <- alg_names[r$s$method]
  if(r$s$method>=4L){
    if(basis==3L){
      for(key in c("peak_min","peak_clock","peak_ZT_h","height","amplitude"))d[[key]] <- r$cross[[key]]
      d$peak_windows <- r$cross$valid_windows
      reasons <- r$cross$peak_flags
    }else if(basis==2L){
      d$peak_windows <- d$daily_n_peak_min
      reasons <- vapply(ix,function(j){
        a <- r$daily[j,]
        flags <- unique(a$peak_flags[is.finite(a$peak_min)&nzchar(a$peak_flags)])
        if(!any(is.finite(a$peak_min)))"no_valid_daily_peak"else paste(flags,collapse=" | ")
      },character(1),USE.NAMES=FALSE)
    }else{
      d$peak_windows <- d$complete_days
      reasons <- r$per$peak_flags
    }
    d$review_reason <- vapply(seq_len(nrow(d)),function(j){
      x <- c(reasons[j],if(r$comparison$disagree[j])"check_methods",if(!is.finite(d$peak_min[j]))"no_peak")
      paste(x[!is.na(x)&nzchar(x)],collapse=" | ")
    },character(1))
  }
  d
}
make_fit <- function(r,opt){
  d <- individuals(r,opt$basis)
  g <- r$sel$group
  all <- list()
  for(s in seasons)for(key in metrics$key)
    all[[length(all)+1L]] <- stats_one(d[d$section==s,],key,g,opt$ttest)
  collect <- function(k)bind(lapply(all,function(x)x[[k]]))
  pairs <- collect("pairs")
  if(!is.null(pairs))pairs$plot_label <- plot_labels(pairs,g,opt)
  sm <- collect("summary")
  shifts <- list()
  ref <- g[opt$ref]
  for(s in seasons) {
    a <- sm[sm$section==s & sm$metric=="peak_min",]
    for(group in setdiff(g,ref)){
      p <- pairs[pairs$metric=="peak_min" & pairs$section==s &
         ((pairs$A==ref & pairs$B==group)|(pairs$B==ref & pairs$A==group)),]
      sign <- if(p$A==ref)1 else -1
      change <- sign*p$diff_B_minus_A
      ci <- if(sign==1)c(p$lower95,p$upper95) else -c(p$upper95,p$lower95)
      shifts[[length(shifts)+1L]] <- data.frame(section=s,reference=ref,group=group,
        n_ref=a$n[a$group==ref],n=a$n[a$group==group],difference_min=change,
        direction=if(!is.finite(change))"" else if(abs(change)<1e-10)"same" else if(change>0)"later" else "earlier",
        lower95=ci[1],upper95=ci[2],method=p$method,p=p$p,p_adj=p$p_adj,significance=p$significance,note=p$note)
    }
  }
  list(individual=d,channels=r$sel,summary=sm,test=collect("test"),pairs=pairs,shifts=bind(shifts))
}
save_data <- function(r,fit,opt,out,replot){
  par <- c(r$s,list(basis=opt$basis,ttest=opt$ttest,style=opt$style,scope=opt$scope,
          reference=r$sel$group[opt$ref],pairs=paste(opt$pairs,collapse=","),sig=opt$sig,
          numbers=opt$numbers,layout=opt$layout,x_pt=opt$x_pt,y_pt=opt$y_pt,title_pt=opt$title_pt,
          star_pt=opt$star_pt,p_pt=opt$p_pt,width_pct=opt$width_pct))
  par$algorithm <- alg_names[r$s$method]
  par$basis_name <- basis_names[opt$basis]
  par$rise_method <- if(r$s$method==2L)"raw"else"SG"
  if(r$s$method>=4L){
    par$skip_post_min <- 10L;par$LOESS_half <- 151L;par$Gaussian_sd <- 30L;par$SG_search_width <- 241L
  }
  mode <- r$s$method>=4L
  notes <- data.frame(Notes=c(
    "DAM Auto LD Peak 1.2. One retained fly is one statistical unit. No DD samples or Fourier cutoffs.",
    "Settings: algorithm is the selected peak detector. method is an internal legacy code, not the menu number.",
    "peak_min = minutes from lights-on or lights-off. Negative = earlier. ZT 0 = lights-on.",
    "Individuals gives the values tested. Flags prompt review; flagged candidates remain. Absent peaks are blank.",
    "PhaseShift = group minus reference (minutes). Positive = later. Comparisons are B minus A.",
    "Two groups: two-sided t test, auto selects Welch for F_p < 0.05, Student otherwise if testable.",
    "3+ groups: one-way ANOVA and Tukey adjusted p within each outcome and section, no correction across outcomes.",
    "Basis 1: find the peak of each fly's complete-day mean profile. Its boundaries wrap at 24 h.",
    "Basis 2: average valid daily values per fly. The first morning lacks a preceding night. See daily_n_*.",
    "Daily: only real minutes in the selection. One missing minute invalidates the affected search window.",
    "Rise duration is independent: pre-switch minimum to subsequent maximum, SG except for raw_max.",
    "Rise uses the mean profile for basis 1 and 3, valid daily values for basis 2. Negative SG lobes are retained.",
    "AveragePeaks: means across retained channels at each minute BEFORE fitting. selected marks the main basis.",
    "AverageDaily: real daily windows on those same group means. Missing observations are never replaced by zeros.",
    "AverageCurves: group means and primary fitted curves, profile and cross_day. mean_daily times use AverageDaily.",
    "AverageActivity: mean counts per fly per 5 min. Average* tables are descriptive. n counts retained channels.",
    "diff_from_ref_min is the difference in group-curve times (group minus reference). No significance is inferred.",
    "GroupPeaks and GroupCurves preserve 1.1 outputs (averaging fitted individual curves). See Average* for 1.2.",
    "P01 etc. contain the selected channels' mean counts. Legacy contains every observed raw row including exclusions.",
    "MinuteData retains all selected source rows. Use the intact workbook to recalculate or redraw.",
    if(mode)c(
    "LOESS, SG and Gaussian use log1p counts. The first 10 minutes after each transition have zero fitting weight.",
    "Local quadratic tricube half-width 151 min; local cubic SG half-width 120 min; Gaussian SD 30 min, radius 90.",
    "Basis 3: mean of geometric means over distinct day pairs. Require complete days covering each true window.",
    "With a single usable window the candidate is provisional. No usable window gives no cross-day peak.",
    "Candidates must have prominence >=20%, half-prominence width >=30 min, and be >=30 min from either edge.",
    "Within +/-30 min require 3 observed active minutes spanning >=15 min outside the masked interval.",
    "Select highest prominence. Height and amplitude use expm1(fitted score), not raw counts or the arithmetic mean.",
    "MethodComparison uses the selected basis across 3 detectors. Neither its alternatives nor flags switch the primary.",
    "CrossDay.status reflects the repeatability screen, not a statistical test. Inspect nearby light responses manually.",
    "Group curves: equal-weight mean of fitted fly profiles; basis 2 visualizes the mean profiles, not the mean time.",
    "Raw and old SG reference offsets remain in Daily and MeanProfile. The primary output is peak_min.")else c(
    "Legacy algorithms: SG_nearest = nearest SG local maximum. SG_max = max SG. raw_max = max unsmoothed count.",
    "The height is measured on the selected curve. Amplitude subtracts its preceding minimum within the search window.",
    "weak_candidate: below 10% of SG maximum. SG_spans_switch: the SG kernel can sample both sides."),
    "These LD peaks do not establish endogenous clock phase. SG reference: Persons et al., doi 10.1177/07487304221093114."))
  if(mode){
    d <- fit$individual
    check <- d[!is.finite(d$peak_min)|(!is.na(d$review_reason)&nzchar(d$review_reason)),]
  }else check <- r$per[is.na(r$per$peak_min)|grepl("weak_candidate|no_nearby_counts|not_SG_maximum",r$per$peak_flags),
              c("group","channel","section","peak_min","sg_max_min","peak_fraction","raw_sum_15min_each_side","peak_flags")]
  tabs <- list(Individuals=fit$individual,PhaseShift=fit$shifts,Summary=fit$summary,
            Review=if(nrow(check))check else NULL,Overall=fit$test,
            Comparisons=fit$pairs,MethodComparison=r$comparison,CrossDay=r$cross,MeanProfile=r$per,Daily=r$daily,GroupPeaks=r$gp,GroupCurves=r$curves,
            Days=r$days,Channels=r$sel,Settings=as.data.frame(par,stringsAsFactors=FALSE),Guide=notes)
  if(!is.null(r$average))tabs <- c(tabs,r$average[c("AveragePeaks","AverageDaily","AverageCurves","AverageActivity")])
  tabs <- Filter(Negate(is.null),tabs)
  csv <- file.path(out,"CSV")
  dir.create(csv)
  for(key in setdiff(names(tabs),"Guide"))write_excel_csv(tabs[[key]],file.path(csv,paste0(key,".csv")))
  book <- c(tabs,r$profiles)
  if(!is.null(r$records))book$MinuteData <- r$records
  write_book(book,file.path(out,"LD_peaks.xlsx"))
}
read_saved <- function(path){
  tabs <- openxlsx::getSheetNames(path)
  get <- function(n)openxlsx::read.xlsx(path,sheet=n,check.names=FALSE,skipEmptyRows=FALSE,
                         skipEmptyCols=FALSE,na.strings=character())
  if(!all(c("MeanProfile","Daily","GroupPeaks","GroupCurves","Days","Channels","Settings")%in%tabs))
    ct_stop("请选择本工具保存的完整 LD_peaks.xlsx。")
  s <- as.list(get("Settings"))
  if(!s$version%in%c("LDpeak1","LDpeak1.1","LDpeak1.2"))ct_stop("工作簿版本不匹配。")
  previous <- as.integer(s$basis)
  if(s$version%in%c("LDpeak1.1","LDpeak1.2")&&!"MinuteData"%in%tabs)ct_stop("工作簿缺少 MinuteData，请使用完整工作簿。")
  s <- s[seq_len(match("guard",names(s)))]
  if(!is.finite(s$width)||!(s$width %in% seq(5,719,by=2))||!s$method %in% 1:6||
     !all(c(s$m_before,s$m_after,s$e_before,s$e_after) %in% 0:719)||
     s$first<1||s$last<s$first||s$last>s$ld)ct_stop("找峰设置不完整，请重新选择原工作簿。")
  sel <- get("Channels")
  keys <- sprintf("P%02d",seq_len(nrow(sel)))
  profiles <- setNames(lapply(keys,get),keys)
  r <- list(sel=sel,days=get("Days"),per=get("MeanProfile"),daily=get("Daily"),
    gp=get("GroupPeaks"),curves=get("GroupCurves"),profiles=profiles,s=s,prev_basis=previous,
            records=if("MinuteData"%in%tabs)get("MinuteData")else NULL)
  key <- function(d)paste(d$file,d$group,d$channel,d$section,sep="\r")
  if(anyDuplicated(sel$group)||anyDuplicated(key(r$per))||anyDuplicated(paste(key(r$daily),r$daily$day))||
     !identical(sort(rep(key(r$per),s$last-s$first+1L)),sort(key(r$daily)))||
     !identical(r$curves$group,rep(sel$group,each=1440L))||
     !all(r$curves$ZT_min==rep(0:1439,nrow(sel))))ct_stop("组别、日期或个体重复或缺失，请使用未编辑的工作簿。")
  for(i in seq_along(keys)){
    ids <- setdiff(1:32,if(sel$exclude[i]=="0")integer() else ct_delete(sel$exclude[i]))
    d <- r$per[r$per$group==sel$group[i],]
    if(!identical(names(profiles[[i]]),c("ZT_min",sprintf("Ch%02d",ids)))||
       nrow(profiles[[i]])!=1440L||!all(profiles[[i]][,1]==0:1439)||
       nrow(d)!=2L*length(ids)||!all(d$channel==rep(ids,each=2L))||
       !identical(d$section,rep(seasons,length(ids))))ct_stop("个体或通道名单不匹配，请使用原工作簿。")
  }
  r
}
profile_plot <- function(r,section,opt){
  s <- r$s
  g <- r$sel$group
  raw <- s$method==2L
  z <- anchor(s,section)
  win <- peak_window(s,section)
  d <- r$curves
  d$x <- ((d$ZT_min-z+720)%%1440-720)
  d <- d[d$x %in% win,]
  d$val <- if(s$method>=4L)d$fitted else if(raw)d$raw else d$sg
  d$err <- if(s$method>=4L)d$fitted_SEM else if(raw)d$raw_SEM else d$sg_SEM
  d <- d[order(d$group,d$x),]
  mark <- r$gp[r$gp$section==section,]
  cols <- setNames(palette_for(length(g)),g)
  ticks <- sort(unique(c(min(win),0,pretty(range(win),5),max(win))))
  ticks <- ticks[ticks %in% c(min(win),max(win),0) |
                 pmin(abs(ticks-min(win)),abs(ticks-max(win)))>.09*diff(range(win))]
  ticks <- ticks[ticks>=min(win)&ticks<=max(win)]
  night <- if(section=="Morning")c(min(win),0) else c(0,max(win))
  p <- ggplot2::ggplot(d,ggplot2::aes(x=x,y=val,colour=group,group=group))+
     ggplot2::annotate("rect",xmin=night[1],xmax=night[2],ymin=-Inf,ymax=Inf,fill="#E8EBEF")+
     ggplot2::geom_hline(yintercept=0,linewidth=.3,colour="#A3AFB8")+
     ggplot2::geom_vline(xintercept=0,linetype=2,colour="#586774",linewidth=.38)
  b <- d[is.finite(d$err),]
  if(nrow(b))p <- p+ggplot2::geom_ribbon(data=b,ggplot2::aes(ymin=val-err,ymax=val+err,fill=group),
           alpha=.13,colour=NA,show.legend=FALSE)
  p+ggplot2::geom_line(linewidth=if(raw).38 else .76,na.rm=TRUE)+
     ggplot2::geom_point(data=mark,ggplot2::aes(x=peak_min,y=height),shape=21,fill="white",
                         size=2.7,stroke=.96,show.legend=FALSE,na.rm=TRUE)+
     ggplot2::scale_colour_manual(values=cols,limits=g,labels=paste0(g,"  (n = ",mark$n,")"),drop=FALSE)+
     ggplot2::scale_fill_manual(values=cols,guide="none")+
     ggplot2::scale_x_continuous(breaks=ticks,expand=c(0,0))+
     ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=c(.04,.13)))+
     ggplot2::coord_cartesian(clip="off")+
     ggplot2::labs(x=if(section=="Morning")"Time from lights-on (min)" else "Time from lights-off (min)",
        y=if(s$method>=4L)"Fitted activity (counts/min)"else if(raw)"Activity (counts/min)" else "SG-smoothed activity (counts/min)",colour=NULL)+
     ggplot2::theme_classic(base_size=opt$x_pt,base_family="sans")+
     ggplot2::theme(panel.background=ggplot2::element_rect(fill="#FFF9E4",colour=NA),
       axis.text.x=ggplot2::element_text(size=opt$x_pt,colour="black"),
       axis.text.y=ggplot2::element_text(size=opt$y_pt,colour="black"),
       axis.title=ggplot2::element_text(size=opt$title_pt),legend.position="bottom",
       legend.key=ggplot2::element_rect(fill="white",colour=NA),legend.key.height=grid::unit(.48,"cm"),
       legend.text=ggplot2::element_text(size=opt$x_pt),plot.margin=ggplot2::margin(12,18,8,12))+
     ggplot2::guides(colour=ggplot2::guide_legend(ncol=min(3L,if(length(g)==4L)2L else length(g)),byrow=TRUE))
}
# 一份多页核对图保留逐分钟计数和 SG 的负旁瓣。纵轴线性，全图不裁剪计数。
review <- function(r,path,opt){
  s <- r$s
  kernel <- signal::sgolay(3L,s$width)[(s$width+1L)%/%2L,]
  if(capabilities("cairo"))grDevices::cairo_pdf(path,width=11,height=10.5) else
    grDevices::pdf(path,width=11,height=10.5)
  on.exit(grDevices::dev.off())
  for(i in seq_len(nrow(r$sel))){
    t <- r$profiles[[i]]
    ids <- names(t)[-1]
    g <- r$sel$group[i]
    for(batch in split(ids,ceiling(seq_along(ids)/4))){
      frames <- points <- list()
      for(name in batch){
        x <- t[[name]]
        y <- smooth_vec(x,kernel,TRUE)
        for(section in seasons){
          sel <- r$per[r$per$group==g&r$per$channel==as.integer(sub("Ch","",name))&r$per$section==section,]
          w <- range(c(peak_window(s,section),rise_window(s,section)))
          tm <- seq.int(w[1],w[2])
          ix <- (tm+anchor(s,section))%%1440+1L
          raw <- x[ix]
          line <- y[ix]
          if(s$method>=4L){
            j <- which(r$per$group==g&r$per$channel==as.integer(sub("Ch","",name))&r$per$section==section)
            view <- r$displays[[j]]
            raw <- line <- rep(NA_real_,length(tm))
            ids0 <- match(view$w,tm)
            line[ids0] <- expm1(view$curves[[alg_names[s$method]]])
            raw[ids0] <- view$raw
            if(opt$basis==3L)for(k0 in c("peak_min","height"))sel[[k0]] <- r$cross[[k0]][j]
          }
          tag <- paste(g,name,if(section=="Morning")"lights-on" else "lights-off",
                         if(is.finite(sel$peak_min))sprintf("%+d min",sel$peak_min) else "NA",sep="   |   ")
          frames[[length(frames)+1L]] <- data.frame(tag=tag,time=tm,raw=raw,sg=line,riseSG=if(s$method>=4L)y[ix]else NA_real_)
          points[[length(points)+1L]] <- data.frame(tag=tag,time=c(sel$peak_min,sel$trough_min,sel$rise_top_min),
               y=c(sel$height,sel$trough_value,sel$rise_top_value),type=c("Peak","Rise start","Rise end"))
        }
      }
      df <- bind(frames)
      marks <- bind(points)
      lev <- unique(df$tag)
      df$tag <- factor(df$tag,levels=lev)
      marks$tag <- factor(marks$tag,levels=lev)
      p <- ggplot2::ggplot(df,ggplot2::aes(x=time))+
        ggplot2::geom_segment(ggplot2::aes(xend=time,y=0,yend=raw),linewidth=.23,colour="#A3B2C3",na.rm=TRUE)+
        ggplot2::geom_vline(xintercept=0,linetype=2,linewidth=.4,colour="#475569")+
        ggplot2::geom_line(ggplot2::aes(y=riseSG),colour="#9F88B4",linewidth=.35,linetype=3,na.rm=TRUE)+
        ggplot2::geom_line(ggplot2::aes(y=sg),colour="#006B65",linewidth=.62,na.rm=TRUE)+
        ggplot2::geom_point(data=marks,ggplot2::aes(y=y,shape=type,colour=type),size=2.7,stroke=.95,na.rm=TRUE)+
        ggplot2::scale_colour_manual(values=c(Peak="#AC1844","Rise start"="#3246A0","Rise end"="#CE6712"))+
        ggplot2::scale_shape_manual(values=c(Peak=1,"Rise start"=17,"Rise end"=3))+
        ggplot2::facet_wrap(ggplot2::vars(tag),scales="free",ncol=2)+
        ggplot2::theme_classic(base_size=10)+
        ggplot2::labs(x="Minutes from light transition",y="Activity (counts/min)",shape=NULL,colour=NULL,
          caption=if(s$method>=4L)paste0("Grey: mean counts    Green: ",alg_names[s$method],
          if(opt$basis==3L)" (cross-day)"else" (mean profile)","    Purple: SG for rise duration    Dashed: light transition")else "Grey bars: 1-min profile     Green: SG     Dashed line: switch     Markers: selected method on the mean profile")+
        ggplot2::theme(legend.position="bottom",strip.background=ggplot2::element_rect(fill="#E9F1F3",colour=NA),
                    strip.text=ggplot2::element_text(face="bold",colour="#173348"),panel.spacing=grid::unit(1.1,"lines"))
      print(p)
    }
  }
}
draw_all <- function(r,fit,opt,out){
  fig <- file.path(out,"Figures")
  dir.create(fig)
  k <- nrow(r$sel)
  scale <- max(1,opt$x_pt/10,opt$y_pt/10,opt$title_pt/11)
  mark <- if(opt$sig==4L)1 else max(1,if(opt$numbers)opt$p_pt/9 else opt$star_pt/12)
  chars <- max(nchar(r$sel$group,type="width"))
  w <- max(4.7,1.5+k*.99,.085*min(18,chars)*k+.65)*scale
  extra <- if(tilted_names(r$sel$group)) .055*chars*opt$x_pt/9 else 0
  for(section in seasons){
    cat("绘制 ",section,"\n",sep="")
    write_pair(profile_plot(r,section,opt),file.path(fig,paste0(section,"_group_profile")),
               max(6.4,min(w,10))*scale^.3,(4+.32*ceiling(k/3))*scale)
    plots <- lapply(1:4,function(j)draw_metric(fit,section,j,opt))
    h <- vapply(plots,function(p)max(4.5,3.9+.32*mark*attr(p,"levels_used"))*scale+extra,numeric(1))
    if(opt$layout!=1L)for(j in 1:4)
      write_pair(plots[[j]],file.path(fig,paste0(section,"_",metrics$file[j])),w,h[j])
    if(opt$layout!=2L)write_pair(patchwork::wrap_plots(plots,ncol=2),
      file.path(fig,paste0(section,"_combined")),w*2,max(h)*2)
  }
  if(!is.null(r$average))draw_average(r,opt,fig)
  if(opt$review==1L)review(r,file.path(fig,"Profile_review.pdf"),opt)
}
# 组平均先合并同一时刻的原始计数。名单固定，整机异常和缺行保持缺失。
# 新表只用于描述，不会传给 individuals() 或 make_fit()。
average_ld <- function(r,z,times,opt){
  s <- r$s
  modern <- s$method>=4L
  alg <- alg_names[s$method]
  ref <- r$sel$group[opt$ref]
  kernel <- signal::sgolay(3L,s$width)[(s$width+1L)%/%2L,]
  original <- s
  if(modern)original$method <- 1L
  dates <- s$first:s$last
  peaks <- charts <- curves <- activity <- list()
  mn <- function(x)if(any(is.finite(x)))mean(x[is.finite(x)])else NA_real_
  for(i in seq_along(z)){
    g <- r$sel$group[i]
    ids <- unique(r$per$channel[r$per$group==g])
    stopifnot(length(ids)==r$sel$n[i],length(ids)>0L)
    mat <- z[[i]]$x[match(times,z[[i]]$t),ids,drop=FALSE]
    x <- rowMeans(mat)
    ok <- r$days$used_for_profile[r$days$group==g]
    stopifnot(all(ok==(colSums(is.finite(matrix(x,1440L)))==1440L)))
    avg <- if(any(ok))rowMeans(matrix(x,1440L)[,ok,drop=FALSE])else rep(NA_real_,1440)
    stopifnot(isTRUE(all.equal(avg,r$curves$raw[r$curves$group==g],tolerance=1e-10)))
    sg <- smooth_vec(avg,kernel,TRUE)
    ys <- smooth_vec(x,kernel)
    activity[[i]] <- data.frame(group=g,n=length(ids),day=rep(dates,each=288L),
      ZT_min=rep(seq.int(0L,1435L,5L),length(dates)),start=ct_fmt(times[seq.int(1L,length(x),5L)]),
      counts_per_fly_5min=colSums(matrix(x,5L)))
    for(sec in seasons){
      w <- peak_window(s,sec)
      a <- anchor(s,sec)
      ix <- 1L+(a+w)%%1440L
      pr <- measure(avg,sg,a,sec,original,TRUE)
      dd <- lapply(seq_along(dates),function(j)measure(x,ys,(j-1L)*1440L+a,sec,original))
      if(modern){
        ans <- analyze_series(x,avg,ok,sec,s,opt$basis,details=TRUE)
        pr[names(ans$per)] <- ans$per
        for(j in seq_along(dd))dd[[j]][names(ans$daily[[j]])] <- ans$daily[[j]]
      }
      daily <- row_table(dd)
      modes <- c("profile","mean_daily",if(modern&&length(dates)>1L)"cross_day",paste0("LD",dates))
      for(mode in modes){
        j <- match(mode,paste0("LD",dates))
        daily_mode <- !is.na(j)
        cross <- mode=="cross_day"
        rec <- if(daily_mode)dd[[j]]else pr
        used <- dates[ok]
        if(daily_mode)used <- dates[j]
        if(cross){
          rec[names(ans$cross)] <- ans$cross
          used <- dates[ans$keep]
        }
        if(mode=="mean_daily"){
          for(k in metrics$key)rec[[k]] <- mn(daily[[k]])
          valid <- is.finite(daily$peak_min)
          used <- dates[valid]
          rec$peak_flags <- if(any(valid))paste(unique(daily$peak_flags[valid & nzchar(daily$peak_flags)]),collapse=" | ")else"no_valid_daily_peak"
          rec$rise_flags <- paste(unique(daily$rise_flags[nzchar(daily$rise_flags)]),collapse=" | ")
        }
        if(modern){
          raw <- if(daily_mode)ans$matrix[,j]else if(cross)ans$repeat_raw else avg[ix]
          view <- lapply(ans$candidates,function(c){
            score <- if(daily_mode)c$daily[,j]else if(cross)c$pair else c$profile
            expm1(score)
          })
          tm <- vapply(ans$candidates,function(c)if(daily_mode)c$tt[j]else unname(c$peak[mode]),numeric(1))
          stopifnot(isTRUE(all.equal(unname(tm[alg]),as.numeric(rec$peak_min),tolerance=1e-9)))
        }else{
          if(daily_mode){
            idx <- (j-1L)*1440L+a+1L+w
            idx[idx<1L|idx>length(x)] <- NA_integer_
            raw <- x[idx]; smooth <- ys[idx]
          }else{raw <- avg[ix];smooth <- sg[ix]}
          view <- setNames(list(if(s$method==2L)raw else smooth),alg)
          tm <- setNames(rec$peak_min,alg)
        }
        if(daily_mode&&any(!is.finite(raw)))used <- integer()
        p <- rec$peak_min
        row <- data.frame(group=g,n=length(ids),section=sec,basis=mode,selected=mode==basis_names[opt$basis],
          day=if(daily_mode)dates[j]else NA_integer_,algorithm=alg,peak_clock=show_clock(s$on_min+a+p),
          peak_min=p,peak_ZT_h=(a+p)%%1440/60,height=rec$height,amplitude=rec$amplitude,rise_min=rec$rise_min,
          windows=length(used),window_days=paste(used,collapse=","),peak_flags=rec$peak_flags,
          rise_flags=rec$rise_flags,channels=fmt_ids(ids),file=r$sel$file[i],stringsAsFactors=FALSE)
        if(modern){
          for(k in modern_names)row[[k]] <- tm[[k]]
          row$disagree <- !all(is.finite(tm))||diff(range(tm))>30
        }
        id <- length(peaks)+1L
        peaks[[id]] <- row
        if(modern)charts[[id]] <- list(w=w,raw=raw,curves=view)
        if(mode%in%c("profile","cross_day")){
          curves[[length(curves)+1L]] <- data.frame(group=g,n=length(ids),section=sec,basis=mode,
            minute=w,clock=show_clock(s$on_min+a+w),raw=raw,fitted=view[[alg]],algorithm=alg)
        }
      }
    }
  }
  tab <- bind(peaks)
  key <- paste(tab$section,tab$basis)
  target <- tab$group==ref
  tab$reference <- ref
  tab$diff_from_ref_min <- tab$peak_min-tab$peak_min[target][match(key,key[target])]
  list(rows=tab,charts=charts,AveragePeaks=tab[is.na(tab$day),],
    AverageDaily=tab[!is.na(tab$day),],AverageCurves=bind(curves),AverageActivity=bind(activity))
}

# 复用原版 ggplot2 绘图，只替换为“先求组均值，再拟合”的数据。
# 拟合后的组曲线只有一条，不套用个体拟合值的 SEM。
draw_average <- function(r,opt,fig){
  a <- r$average
  mode <- if(opt$basis==3L)"cross_day"else"profile"
  curves <- a$AverageCurves[a$AverageCurves$basis==mode,]
  r$gp <- a$AveragePeaks[a$AveragePeaks$basis==mode,]
  r$curves$raw_SEM <- r$curves$sg_SEM <- r$curves$fitted_SEM <- NA_real_
  r$curves$fitted <- NA_real_
  for(sec in seasons){
    for(g in r$sel$group){
      v <- curves[curves$group==g & curves$section==sec,]
      ii <- which(r$curves$group==g)[1L+(anchor(r$s,sec)+v$minute)%%1440L]
      r$curves$fitted[ii] <- r$curves$sg[ii] <- v$fitted
    }
    q <- profile_plot(r,sec,opt)
    vals <- curves$fitted[curves$section==sec]
    if(any(is.finite(vals))){
      ticks <- pretty(range(c(0,vals[is.finite(vals)])),n=5L)
      if(max(ticks)>0){
        axis <- q$scales$get_scales("y")
        axis$breaks <- ticks
        axis$expand <- ggplot2::expansion(mult=c(.01,.018))
        q <- q+ggplot2::expand_limits(y=range(ticks))
      }
    }
    if(opt$basis==2L){
      marks <- a$AveragePeaks[a$AveragePeaks$basis=="mean_daily"&a$AveragePeaks$section==sec,]
      q <- q+ggplot2::geom_vline(data=marks[is.finite(marks$peak_min),],ggplot2::aes(xintercept=peak_min,colour=group),
                 linetype=3,show.legend=FALSE,linewidth=.6)
    }
    scale <- max(1,opt$x_pt/10,opt$y_pt/10,opt$title_pt/11)
    write_pair(q,file.path(fig,paste0(sec,"_average_peak")),7.3*scale,(4.25+.31*ceiling(nrow(r$sel)/3))*scale)
  }
  draw_double(r,opt,fig)
}
# 双绘图只使用逐日的真实窗口。早峰如在开灯前，点应落在前一暗期。
draw_double <- function(r,opt,fig){
  s <- r$s
  days <- s$first:s$last
  n <- length(days)
  g <- r$sel$group
  labels <- paste0(g,"  (n = ",r$sel$n,")")
  tag <- function(d)factor(d,levels=g,labels=labels)
  double <- function(d){
    dd <- d[d$day>s$first,]
    dd$x <- dd$x+24
    dd$y <- dd$y+1
    rbind(d,dd)
  }
  bg <- double(data.frame(day=days,x=0,y=n-seq_along(days)))
  v <- r$average$AverageActivity
  bars <- double(data.frame(tag=tag(v$group),day=v$day,x=v$ZT_min/60,y=s$last-v$day,value=v$counts_per_fly_5min))
  b <- bars[is.finite(bars$value)&bars$value>0,]
  u <- r$average$AverageDaily
  u <- u[is.finite(u$peak_min),]
  tm <- (ifelse(u$section=="Morning",0,s$light)+u$peak_min)/60
  day <- u$day+floor(tm/24)
  pt <- double(data.frame(tag=tag(u$group),event=u$day,section=u$section,day=day,x=tm%%24,y=s$last-day+.62))
  # 对照前一天的实际时刻，缺测日或跨图边界均不连线。
  key <- function(a,b,c,d)paste(a,b,c,d,sep="\r")
  last <- match(key(pt$tag,pt$section,pt$event-1,pt$y+1),key(pt$tag,pt$section,pt$event,pt$y))
  pt$prev <- pt$x[last]
  seg <- pt[which(abs(pt$prev-pt$x)<12),]
  cols <- min(length(g),if(length(g)==4)2L else 3L)
  p <- ggplot2::ggplot()+
    ggplot2::geom_rect(data=bg,ggplot2::aes(xmin=x,xmax=x+24,ymin=y,ymax=y+1),fill="#E2E6EA")+
    ggplot2::geom_rect(data=bg,ggplot2::aes(xmin=x,xmax=x+s$light/60,ymin=y,ymax=y+1),fill="#FFF8DE")+
    ggplot2::geom_rect(data=bars[is.na(bars$value),],ggplot2::aes(xmin=x,xmax=x+1/12,ymin=y,ymax=y+1),fill="#E98D78")+
    ggplot2::geom_rect(data=b,ggplot2::aes(xmin=x,xmax=x+1/12,ymin=y,ymax=y+.93*pmin(value,30)/30),fill="#183447")+
    ggplot2::geom_hline(yintercept=0:n,colour="#BDCAD2",linewidth=.21)+
    ggplot2::geom_vline(xintercept=24,colour="#8899A5",linewidth=.28)+
    ggplot2::geom_segment(data=seg,ggplot2::aes(x=prev,xend=x,y=y+1,yend=y,colour=section),linewidth=.53,show.legend=FALSE)+
    ggplot2::geom_point(data=pt,ggplot2::aes(x=x,y=y,fill=section),shape=21,colour="white",size=2.2,stroke=.38,show.legend=TRUE)+
    ggplot2::scale_fill_manual(values=c(Morning="#006BC2",Evening="#C51D3E"),limits=seasons,labels=c("Morning peak","Evening peak"),drop=FALSE,name=NULL)+
    ggplot2::scale_colour_manual(values=c(Morning="#006BC2",Evening="#C51D3E"),guide="none")+
    ggplot2::facet_wrap(~tag,ncol=cols,drop=FALSE)+
    ggplot2::scale_y_continuous(breaks=rev(seq_len(n))-.5,labels=paste("LD",days),expand=c(0,0),limits=c(0,n))+
    ggplot2::scale_x_continuous(breaks=seq(0,48,12),limits=c(0,48),expand=c(0,0),
       sec.axis=ggplot2::dup_axis(breaks=c(0,12,24,36),labels=clock(s$on_min+c(0,720,1440,2160)),name=NULL))+
    ggplot2::labs(x="Time (h)",y="Mean activity (counts / 5 min), 0-30")+
    ggplot2::theme_classic(base_size=opt$title_pt)+
    ggplot2::theme(axis.line=ggplot2::element_blank(),axis.ticks=ggplot2::element_blank(),
      axis.text.x=ggplot2::element_text(colour="#233F51",size=opt$x_pt),
      axis.text.y=ggplot2::element_text(colour="#233F51",size=opt$y_pt),
      strip.background=ggplot2::element_blank(),strip.text=ggplot2::element_text(face="bold",colour="#183447"),
      plot.margin=ggplot2::margin(9,19,9,12),panel.spacing=grid::unit(5,"mm"),legend.position="bottom")
  scale <- max(1,opt$x_pt/10,opt$y_pt/10,opt$title_pt/11)
  width <- (1.0+cols*5.25)*scale
  height <- (1.33+ceiling(length(g)/cols)*(.65+max(3,n)*.41))*scale
  height <- max(if(length(g)==1)3.8 else 3.4,height)
  dest <- file.path(fig,"LD_AverageWplot")
  ggplot2::ggsave(paste0(dest,".png"),p,width=width,height=height,dpi=min(300,floor(10500/max(width,height))),limitsize=FALSE,bg="white")
  dev <- if(capabilities("cairo"))grDevices::cairo_pdf else grDevices::pdf
  ggplot2::ggsave(paste0(dest,".pdf"),p,width=width,height=height,device=dev,limitsize=FALSE)
}

# 离线对照页使用 R 算出的拟合与峰位。显示切换不重算统计。
compare_html <- function(r,fit,opt,out){
  if(is.null(r$comparison)||!requireNamespace("jsonlite",quietly=TRUE))return(invisible(NULL))
  keys <- c("group","section","LOESS","SG","Gaussian","disagree")
  d <- r$comparison[,c(keys,"channel")]
  d$clock <- ifelse(d$section=="Morning",r$s$on,r$s$off)
  show <- lapply(r$displays,function(a)list(first=min(a$w),raw=round(a$raw,5),
                    fitted=lapply(a$curves,function(v)round(expm1(v),5))))
  gr <- r$average$rows[,c(keys,"basis","n","channels","windows","window_days","peak_flags")]
  gr$clock <- ifelse(gr$section=="Morning",r$s$on,r$s$off)
  gShow <- lapply(r$average$charts,function(a)list(first=min(a$w),raw=round(a$raw,5),
                    fitted=lapply(a$curves,function(v)round(v,5))))
  images <- lapply(c("LD_AverageWplot","Morning_average_peak","Evening_average_peak"),function(name){
    path <- file.path(out,"Figures",paste0(name,".png"))
    gsub("[\r\n]","",jsonlite::base64_enc(readBin(path,"raw",n=file.size(path))))
  })
  model <- list(images=images,rows=d,charts=show,method=alg_names[r$s$method],basis=opt$basis,first=r$s$first,last=r$s$last,
    groups=gr,averages=gShow,reference=r$sel$group[opt$ref])
  data <- as.character(jsonlite::toJSON(model,auto_unbox=TRUE,na="null",null="null",digits=8))
  data <- gsub("<","\\u003c",data,fixed=TRUE)
  writeLines(enc2utf8(c(page_start,data,page_end)),file.path(out,"Compare.html"),useBytes=TRUE)
}

page_start <- paste(c(
"<!doctype html><html lang=\"zh-CN\"><meta charset=\"UTF-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>DAM Auto · 早晚峰算法对照</title>",
"<style>",
"*{box-sizing:border-box}body{margin:0;color:#193547;background:#f1f5f5;font:15px/1.55 system-ui,\"Microsoft YaHei\",sans-serif}main{width:min(1060px,95%);margin:22px auto}b{color:#03675c}h1{font-size:25px;margin:3px 0}small,.hint{color:#526e7b;font-size:14px}section{background:white;border:1px solid #cbdadb;border-radius:12px;margin:15px 0;padding:18px}.row{display:flex;gap:12px;align-items:center;flex-wrap:wrap}.row.between{justify-content:space-between}label{display:flex;align-items:center;gap:6px;max-width:100%;color:#3a5d70}button,select{font:inherit;background:white;color:inherit;border:1px solid #a3bbc3;border-radius:6px;padding:6px 10px;cursor:pointer;max-width:100%}button{color:#05675e;font-weight:600}button:hover,select:focus{background:#ecf9f5}#method{border-color:#03675c;color:#045e55;font-weight:650}.methods{display:grid;grid-template-columns:repeat(3,1fr);gap:10px;margin:17px 0 4px}.methods button{color:var(--color);text-align:left;padding:11px 14px;line-height:1.45;border-color:#d2dfe2}.methods button.active{background:color-mix(in srgb,var(--color) 6%,white);border-color:var(--color);box-shadow:inset 0 0 0 1px var(--color)}strong{display:block;font-size:24px;line-height:1.4}.scroll{overflow-x:auto}svg{width:100%;display:block;min-width:700px}#live{text-align:center;margin:0 0 12px;color:#355364;min-height:24px;font-size:14px;font-variant-numeric:tabular-nums}#memo{padding:12px 14px;background:#edf6f4;border-radius:7px;margin-top:12px}#memo em{color:#9c4611;font-style:normal}#summary{color:#536e7d;font-size:14px}table{border-collapse:collapse;min-width:610px;width:100%;margin:8px 0}th,td{text-align:right;border-bottom:1px solid #dae4e5;padding:7px 10px;font-variant-numeric:tabular-nums}th:first-child,td:first-child{text-align:left}th{font-weight:600;color:#496777;background:#f4f7f8}td.active{background:#edf6f4;color:#035c50;font-weight:650}h2{font-size:17px;margin:0}p{margin:4px 0 0}@media(max-width:620px){section{padding:12px}.methods{gap:6px}.methods button{padding:8px 6px;font-size:13px}strong{font-size:17px}.methods small{font-size:12px}.row{gap:7px}button,select{padding:6px 7px}main{margin-top:14px}}",
"",
"[hidden]{display:none!important}main{max-width:1130px;width:96%;margin:14px auto}h1{font-size:21px}",
"#switcher{display:flex;gap:2px;background:#edf2f4;border-radius:8px;padding:3px}",
"#switcher button{background:transparent;box-shadow:none;border:0;border-radius:6px;color:#375667}",
"#switcher button[aria-pressed=true]{background:#007569;color:white}",
".row{gap:10px}.row.tools{gap:14px}section{margin:11px 0;padding:15px 17px}#note{display:flex;align-items:center;justify-content:space-between;gap:8px;flex-wrap:wrap;background:#eaf6f3;color:#18564f;border-radius:7px;padding:9px 12px;margin-top:12px;font-size:14px}",
"#note details{max-width:100%}#note summary{font-weight:600;cursor:pointer}",
"#ids{max-width:100%;overflow-wrap:anywhere}#groups button{border:none;color:#046e64;background:none;padding:3px}",
"#groups tr.chosen{background:#f3f8f7}#groups tr.chosen button{text-decoration:underline;text-underline-offset:3px}",
"#groups td small{font-size:13px}#groups td.active small{color:#147466}",
"#chart svg{max-height:418px}#live{margin-bottom:5px}.methods{margin-top:12px;margin-bottom:9px}",
".methods button{padding:9px 12px}.methods button.active{background:var(--soft);box-shadow:inset 0 0 0 1px var(--color)}",
"#controls{justify-content:space-between}#noData{padding:28px;background:#f8f9fa;margin:16px auto;color:#41586a;text-align:center;border-radius:8px}",
"@media(max-width:740px){main{width:96%}#summary{font-size:13px}.row.tools,.row{gap:7px}section{padding:11px}.methods button{padding:7px 5px}.methods strong{font-size:19px}.methods small{font-size:11px}#live{font-size:12px}#memo,#desc{font-size:13px}label{font-size:14px}#note{font-size:13px}}",
"#allplots{background:#edf6f4;border-color:#c3e0da;font-size:14px}#allplots[aria-expanded=true]{color:white;background:#006d61}#plotback{display:block;width:100%;max-width:950px;margin:10px auto 0}#plotview{padding:8px 0 0}#plotview a{font-weight:600;color:#066960}#plotname{font-weight:600}#plotselect{font-size:14px}#plotview .hint{margin:8px 0}#plotview img{max-height:520px;object-fit:contain}#plotview .row{justify-content:space-between}",
"</style>",
"<main><div class=\"row between\"><h1><b>DAM Auto</b>　早晚峰算法对照</h1><span id=\"summary\"></span></div>",
"<section><div class=\"row tools\" id=\"controls\"><div class=\"row\">",
"<div id=\"switcher\" role=\"group\" aria-label=\"观察对象\"><button id=\"mean\" aria-pressed=\"true\">组平均</button><button id=\"individual\" aria-pressed=\"false\">单通道</button></div>",
"<label>组别<select id=\"group\"></select></label><label id=\"chan\" hidden>通道<select id=\"channel\"></select></label>",
"<label id=\"mode\">视图<select id=\"basis\"></select></label><label>时段<select id=\"phase\"><option value=\"Evening\">晚峰</option><option value=\"Morning\">早峰</option></select></label></div><label>查看算法<select id=\"method\"></select></label></div>",
"<div id=\"note\"><span id=\"scope\"></span><div class=\"row\"><details id=\"members\"><summary>查看纳入通道</summary><span id=\"ids\"></span></details><button id=\"allplots\" aria-expanded=\"false\" aria-controls=\"plotview\">查看组平均合图</button></div></div>",
"<div id=\"plotview\" hidden>",
" <div class=\"row\"><label>R 原图<select id=\"plotselect\"><option value=\"0\">逐日双绘图</option><option value=\"1\">早峰曲线</option><option value=\"2\">晚峰曲线</option></select></label><span id=\"plotname\"></span><a id=\"saveplot\" download>下载 PNG</a></div>",
" <img id=\"plotback\" alt=\"R 生成的组平均图\"><p class=\"hint\" id=\"plotnote\"></p>",
"</div>",
"<div class=\"methods\" id=\"tabs\"></div>",
"<div class=\"row between\"><label><input type=\"checkbox\" checked id=\"overlay\">叠加三条曲线</label><button id=\"next\">下一处算法分歧</button></div>",
"<div id=\"noData\" hidden></div><div id=\"chart\" class=\"scroll\"></div><div id=\"live\"></div>",
"<div class=\"hint\" id=\"desc\"></div><div id=\"memo\"></div></section>",
"<section><div class=\"row between\"><h2 id=\"tabTitle\"></h2><span class=\"hint\" id=\"ref\"></span></div><div class=\"scroll\"><table><thead><tr><th>组别</th><th>LOESS</th><th>SG</th><th>高斯</th><th id=\"comparison\">与参照组之差</th></tr></thead><tbody id=\"groups\"></tbody></table></div><div class=\"hint\" id=\"explain\"></div></section>",
"<p class=\"hint\">此页面仅切换显示。若要更改主算法并重新生成统计和图片，请在 R 中输入 <b>ld_peak_auto()</b>，选择 LD_peaks.xlsx，再选择算法。建议一次比较的所有组使用同一算法和统计口径。</p>",
"</main>",
"<script id=\"model\" type=\"application/json\">"
),collapse="\n")
page_end <- paste(c(
"",
"</script>",
"<script>",
"const $=id=>document.getElementById(id),d=JSON.parse($(\"model\").textContent),a=d.rows,methods=['LOESS','SG','Gaussian'],label={LOESS:'LOESS 局部回归',SG:'SG 平滑',Gaussian:'高斯平滑'},colors={LOESS:'#00685f',SG:'#b74911',Gaussian:'#4a5bad'},unique=arr=>[...new Set(arr)],groups=unique(a.map(r=>r.group)),sign=t=>(t>0?'+':'')+t,fmt=t=>Number.isFinite(t)?sign(Math.round(t*10)/10)+' 分钟':'无候选';",
"function roundEven(t){const v=Math.floor(t);return t-v===.5?v+v%2:Math.round(t)}",
"function clock(r,t){if(t==null)return '—';let [h,m]=r.clock.split(':').map(Number),v=(roundEven(60*h+m+t)+1440)%1440;return [Math.floor(v/60),v%60].map(x=>String(x).padStart(2,0)).join(':')}",
"function add(k,v,t){$(k).add(new Option(t,v))}",
"const primary=['','profile','mean_daily','cross_day'][d.basis],title={profile:'多日平均曲线',mean_daily:'逐日峰时均值',cross_day:'跨日重复峰'};",
"const cohort=d.groups;",
"let groupMode=true,idx=0;",
"const groupN=g=>cohort.find(x=>x.group===g).n;",
"groups.forEach(g=>add('group',g,g+' · '+groupN(g)+' 只'));",
"methods.forEach(k=>add('method',k,label[k]));$('method').value=d.method;",
"unique(cohort.map(x=>x.basis)).forEach(m=>add('basis',m,(title[m]||m.replace('LD','LD '))+(m===primary?' · 主分析':'')));",
"$('basis').value=primary;",
"$('summary').textContent='LD '+d.first+'–'+d.last+'　·　主分析 '+label[d.method]+' / '+title[primary];",
"function channels(){",
" $('channel').length=0;",
" unique(a.filter(x=>x.group===$('group').value).map(x=>x.channel)).forEach(c=>add('channel',c,'Ch '+String(c).padStart(2,'0')))",
"}",
"function rows(){return groupMode?cohort:a}",
"function available(r){return !groupMode||r.basis===$('basis').value}",
"function jump(i){",
" let r=rows()[i];$('group').value=r.group;channels();",
" if(groupMode)$('basis').value=r.basis;else $('channel').value=r.channel;",
" $('phase').value=r.section;render()",
"}",
"function figure(){",
" const j=+$('plotselect').value, src='data:image/png;base64,'+d.images[j];",
" $('plotback').src=src;$('saveplot').href=src;",
" $('saveplot').download=['LD_AverageWplot','Morning_average_peak','Evening_average_peak'][j]+'.png';",
" $('plotname').textContent='固定用 R 主分析 · '+label[d.method]+' / '+(j?title[primary]:'逐日峰位');",
" $('plotnote').textContent=j?'空心点标出组平均曲线的候选峰。'+(primary==='mean_daily'?'彩色竖虚线表示逐日峰时均值。':'')+'下方切换算法仅用于核对，不会修改 R 原图。':'每行显示 48 小时，后半段在下一行重复。蓝点为早峰，红点为晚峰。缺测和未找到的峰留空。首日缺少前一晚时不标早峰。';",
"}",
"$('plotselect').onchange=figure;",
"$('allplots').onclick=()=>{",
" const open=$('plotview').hidden;",
" $('allplots').setAttribute('aria-expanded',String(open));",
" $('allplots').textContent=open?'收起组平均合图':'查看组平均合图';",
" $('plotview').hidden=!open;",
" if(open)figure()",
"};",
"function switchMode(mean){",
" if(!mean&&!$('plotview').hidden)$('allplots').click();",
" $('allplots').hidden=!mean;",
" groupMode=mean;",
" $('mean').setAttribute('aria-pressed',String(mean));$('individual').setAttribute('aria-pressed',String(!mean));",
" $('chan').hidden=mean;$('mode').hidden=!mean;$('members').hidden=!mean;",
" $('members').open=false;render();",
"}",
"$('mean').onclick=()=>switchMode(true);$('individual').onclick=()=>switchMode(false);",
"$('group').onchange=()=>{channels();render()};['channel','phase','method','overlay','basis'].forEach(k=>$(k).onchange=()=>render());",
"$('next').onclick=()=>{",
" let pool=rows();",
" for(let j=1;j<=pool.length;j++){let k=(idx+j)%pool.length;if(available(pool[k])&&pool[k].disagree){jump(k);break}}",
"};",
"function render(){",
" const pool=rows();",
" idx=pool.findIndex(v=>v.group===$('group').value&&v.section===$('phase').value&&(groupMode?available(v):v.channel==+$('channel').value));",
" const mode=groupMode?$('basis').value:primary;",
" let r=pool[idx],v=(groupMode?d.averages:d.charts)[idx],active=$('method').value,transition=r.section==='Morning'?'开灯':'关灯',day=mode==='mean_daily';",
" $('next').disabled=!pool.some((x,j)=>j!==idx&&available(x)&&x.disagree);",
" const detail=mode==='profile'?'按相同 ZT 合并完整日，再找峰。':day?'逐日找峰，再平均有效峰时。':mode==='cross_day'?'寻找多天重复出现的峰。':'仅使用该次转换前后的实测记录。';",
" const used=groupMode&&active===d.method&&title[mode]?'　'+(r.window_days?'纳入 LD '+r.window_days.replaceAll(',','、'):'无完整可用窗口'):'';",
" $('scope').textContent=(groupMode?(r.n===1?'仅保留 1 只，结果等同单通道。':'先对 '+r.n+' 只果蝇逐分钟取平均。'):'单通道 · '+title[primary]+'。')+detail+used;",
" $('ids').textContent=groupMode?r.channels.replaceAll(',',', '):'';",
" $('tabs').replaceChildren();",
" for(let k of methods){",
" let btn=document.createElement('button');btn.style.setProperty('--color',colors[k]);btn.style.setProperty('--soft',colors[k]+'0c');btn.className=k===active?'active':'';btn.setAttribute('aria-pressed',k===active);",
" btn.innerHTML=label[k]+'<strong>'+clock(r,r[k])+'</strong><small>'+fmt(r[k])+'</small>';btn.onclick=()=>{$('method').value=k;render()};$('tabs').append(btn)",
" }",
" const missing=!v.raw.some(Number.isFinite);",
" $('chart').hidden=$('live').hidden=$('desc').hidden=$('memo').hidden=missing;",
" $('noData').hidden=!missing;",
" if(missing){",
"   $('chart').replaceChildren();",
"   $('noData').textContent=mode==='LD'+d.first && r.section==='Morning'?'所选首日缺少开灯前的记录，此日早峰留空。可切换到多日平均曲线或后续日期。':'没有完整的活动窗口，未估计峰位。请核对日期和仪器状态。';",
"   if(day && methods.some(k=>r[k]!=null))$('noData').textContent='没有完整日可绘制平均轮廓。上方峰时来自仍有效的逐日窗口。';",
"   drawTable(r,active);return",
" }",
" const f=v.first,n=v.raw.length,last=f+n-1,X=t=>70+(t-f)*824/(last-f),nice=x=>{let z=10**Math.floor(Math.log10(x||1));return Math.ceil(x/z*2)/2*z||1};",
" const raw=nice(Math.max(...v.raw)),hi=nice(Math.max(...methods.flatMap(k=>v.fitted[k]))),Y=x=>142-106*x/raw,F=x=>359-168*x/hi;",
" let svg='<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 930 420\" role=\"img\" aria-label=\"每分钟活动计数与平滑结果\"><g font-size=\"13\" fill=\"#365466\">';",
" const ticks=unique([f,...Array.from({length:25},(_,i)=>60*(i-12)).filter(t=>t>f+.07*(last-f)&&t<last-.07*(last-f)),last]).filter(t=>t===0||Math.abs(t)>.045*(last-f));",
" for(let [y,m,unit] of [[Y,raw,'平均计数 / 分钟'],[F,hi,'拟合计数 / 分钟']]){",
" svg+='<rect x=\"'+X(0)+'\" y=\"'+y(m)+'\" width=\"'+Math.max(0,X(Math.min(last,10))-X(0))+'\" height=\"'+(y(0)-y(m))+'\" fill=\"#e7ebef\"/>';",
" for(let t of [0,.5,1])svg+='<path d=\"M70 '+y(m*t)+'H894\" stroke=\"#d8e1e5\"/><text x=\"62\" y=\"'+(y(t*m)+4)+'\" text-anchor=\"end\">'+ +(m*t).toPrecision(4)+'</text>';",
" svg+='<text transform=\"translate(16 '+y(m/2)+') rotate(-90)\" text-anchor=\"middle\">'+unit+'</text><path d=\"M'+X(0)+' '+y(m)+'V'+y(0)+'\" stroke=\"#536877\" stroke-dasharray=\"4 3\"/>';",
" }",
" svg+='<text x=\"'+X(0)+'\" y=\"23\" text-anchor=\"'+(last<30?'end':'middle')+'\">'+transition+' '+r.clock+'</text>';",
" v.raw.forEach((x,j)=>{if(x>0)svg+='<path stroke=\"#708595\" stroke-width=\"1.32\" d=\"M'+X(f+j)+' 142V'+Y(x)+'\"/>'});",
" for(let k of [...methods.filter(x=>x!==active&&$('overlay').checked),active]){",
" const line=v.fitted[k],path=line.map((y,j)=>y==null?'':X(f+j).toFixed(2)+','+F(y).toFixed(2)).join(' ');",
" svg+='<polyline fill=\"none\" stroke=\"'+colors[k]+'\" stroke-width=\"'+(k===active?2.8:1.8)+'\" '+(k===active?'':'stroke-dasharray=\"5 3\" opacity=\".7\"')+' points=\"'+path+'\"/>';",
" let t=r[k];if(t!=null){let x=X(t);if(day)svg+='<path stroke=\"'+colors[k]+'\" stroke-dasharray=\"2 3\" d=\"M'+x+' 192V359\"/>';",
" else if(line[t-f]!=null)svg+='<circle cx=\"'+x+'\" cy=\"'+F(line[t-f])+'\" r=\"'+(k===active?5:3.5)+'\" fill=\"white\" stroke=\"'+colors[k]+'\" stroke-width=\"2.3\"/>'}",
" }",
" for(let t of ticks)svg+='<text x=\"'+X(t)+'\" y=\"380\" text-anchor=\"middle\">'+sign(t)+'</text>';",
" svg+='<text x=\"482\" y=\"408\" text-anchor=\"middle\">相对'+transition+'时间（分钟）</text><path id=\"probe\" d=\"M0 36V359\" stroke=\"#354855\" visibility=\"hidden\"/></g></svg>';",
" $('chart').innerHTML=svg;$('live').textContent='指向或点按曲线查看每分钟的数据';",
" function move(e){let rect=e.currentTarget.getBoundingClientRect(),j=Math.round(((e.clientX-rect.left)/rect.width*930-70)*(n-1)/824);j=Math.min(n-1,Math.max(0,j));$('probe').setAttribute('transform','translate('+X(f+j)+' 0)');$('probe').setAttribute('visibility','visible');$('live').textContent=clock(r,f+j)+'　平均计数 '+(v.raw[j]??'—')+'　'+methods.map(k=>(k==='Gaussian'?'高斯':k)+' '+(v.fitted[k][j]?.toFixed(3)??'—')).join('　')}",
" const chart=$('chart').firstChild;chart.onpointermove=move;chart.onclick=move;",
" $('desc').textContent='灰带为拟合时跳过的切换后前 10 分钟，原始计数仍在上图。实线为当前查看的方法。'+(day?'曲线为多日平均轮廓，彩色竖线为逐日候选时刻的平均值，两者峰位可以不同。':'圆点标出候选峰。')+' 时钟显示取整到分钟。';",
" $('memo').innerHTML=(r.disagree?'<em>有方法没有找到峰，或候选时间相差超过 30 分钟，建议复核。</em> ':'')+({LOESS:'LOESS 按距离加权，在局部拟合二次曲线。',SG:'SG 在 241 分钟窗口内拟合三次曲线，屏蔽处和边缘重新拟合。',Gaussian:'高斯平滑按时间远近加权平均，标准差为 30 分钟。'})[active]+' 三种方法都按峰的突出度与宽度选峰。';",
" if(groupMode&&mode==='cross_day'&&r.windows===1)$('memo').prepend('只有一个有效窗口，无法确认跨日重复性。');",
" if(groupMode&&active===d.method&&r.peak_flags?.includes('near_switch'))$('memo').prepend('当前峰靠近开关灯，请结合原始活动复核。');",
" drawTable(r,active);",
"}",
"function drawTable(r,active){",
" const titlePart=r.section==='Morning'?'早峰':'晚峰';",
" $('tabTitle').textContent=titlePart+(groupMode?' · 组平均活动的峰时':' · 各组的个体峰时均值');",
" $('ref').textContent=groupMode?'参照组 '+d.reference+'　·　'+label[active]:'每只果蝇权重相同';",
" $('comparison').hidden=!groupMode;",
" $('explain').textContent=groupMode?'时钟下方为相对开关灯的分钟数。最右列为当前算法下本组减去参照组的时间差。负值表示提前，正值表示延后。组曲线仅供描述，显著性检验使用个体结果。':'每格为个体峰时相对开关灯的平均分钟数和有效样本量。缺失峰不补零。';",
" $('groups').replaceChildren();",
" const filtered=rows().filter(x=>available(x)&&x.section===r.section);",
" const ref=filtered.find(x=>x.group===d.reference);",
" for(let g of groups){",
"  const tr=$('groups').insertRow(),button=document.createElement('button'),xs=filtered.filter(x=>x.group===g),x=xs[0];",
"  tr.classList.toggle('chosen',g===r.group);",
"  button.textContent=g+(groupMode?'  (n = '+x.n+')':'');",
"  button.onclick=()=>{$('group').value=g;channels();render();$('controls').scrollIntoView({block:'start'})};",
"  tr.insertCell().append(button);",
"  for(let k of methods){",
"    const td=tr.insertCell();",
"    if(k===active)td.className='active';",
"    if(groupMode){",
"      td.textContent=clock(x,x[k]);",
"      if(x[k]!=null){let sm=document.createElement('small');sm.textContent=fmt(x[k]);td.append(document.createElement('br'),sm)}",
"    }else{",
"      const z=xs.map(row=>row[k]).filter(Number.isFinite);",
"      td.textContent=(z.length?sign(+(z.reduce((s,val)=>s+val,0)/z.length).toFixed(1)):'—')+'　(n = '+z.length+')';",
"    }",
"  }",
"  if(groupMode)tr.insertCell().textContent=g===d.reference?'参照':x[active]==null||ref[active]==null?'—':fmt(x[active]-ref[active])",
" }",
"}",
"jump(cohort.findIndex(r=>r.section==='Evening'&&r.basis===primary));",
"",
"</script></html>"
),collapse="\n")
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
  cat("\nLD 早晚峰分析 1.2  |  回车使用默认值，Q 退出。\n",
      "选 Monitor TXT 或 Channel_selection.csv。重画选择 LD_peaks.xlsx。\n",sep="")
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
  needs <- c(signal="0.7-7",ggplot2="3.4.0",ggprism="1.0.5",openxlsx="4.2.5")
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
    s <- r$s
    groups <- r$sel$group
    temp <- tempfile("ld_source_")
    dir.create(temp)
    on.exit(unlink(temp,recursive=TRUE),add=TRUE)
    input <- restore(r,path,temp)
    if(is.null(input)){
      if(!is.null(config[["algorithm"]])||!is.null(config[["method"]]))
        ct_stop("1.0 版工作簿换算法需要原来同目录的 Legacy 文件夹。也可重新选择 QC 名单。")
      cat("旧版工作簿旁未找到完整的 Legacy 文件夹。只重画原有结果。要切换算法，请保留同目录的 Legacy 或选 QC 名单。\n")
    }else{
      cat("沿用工作簿中的日期、分组与通道。可以选择其他算法，结果将另存。\n")
      s$method <- choose_algorithm(ask,invalid,config,s$method)
      sel <- input$sel; z <- input$z; times <- input$times
    }
  } else {
    home <- dirname(files[1])
    md <- unname(tools::md5sum(files))
    if(anyNA(md)||(!is.null(q)&&!identical(tolower(md),tolower(q$md5))))ct_stop("原始文件无法核对。")
    z <- lapply(files,function(f){cat("读取 ",basename(f),"\n");ct_read(f)})
    lo <- max(vapply(z,function(d)d$t[1],numeric(1)))
    hi <- min(vapply(z,function(d)tail(d$t,1),numeric(1)))
    cat("共同时间范围  ",ct_fmt(lo)," 至 ",ct_fmt(hi),"\n",sep="")
    setting <- function(k,def)if(!is.null(q)&&k%in%names(q))q[[k]][1] else def
    on <- clock_input("on","实验日起点／参考开灯时间",setting("on","08:00"))
    off <- clock_input("off","参考关灯时间",setting("off",clock(ct_clock(on)+720)))
    if(off==on)ct_stop("开灯和关灯时刻不能相同。")
    begin <- lo+(ct_clock(on)-lo)%%1440L
    total <- (hi+1-begin)%/%1440L
    if(total<1)ct_stop("按此起点没有完整实验日。")
    full <- begin-1+seq_len(total*1440)
    guess <- vapply(z,function(d){
      ii <- match(full,d$t)
      ok <- !is.na(ii)&d$status[ii]=="1"
      if(!all(d$light[ii][ok]%in%c("0","1")))return(NA_integer_)
      valid <- colSums(matrix(ok,1440L))
      n <- colSums(matrix(ok & d$light[ii]=="1",1440L))
      if(any(valid==0)||any(valid==n)||any(diff(as.integer(n>0))>0))return(NA_integer_)
      as.integer(sum(n>0))
    },integer(1))
    defld <- if(length(unique(guess))==1&&!anyNA(guess))guess[1] else ""
    cat("共 ",total," 天。第 10 列仅供预填，LD 天数按灯控记录确认。\n",sep="")
    ld <- num("ld","从开头连续几天是 LD？请按实际灯控确认",setting("ld",defld),seq_len(total))
    first_default <- 1L
    last_default <- ld
    if(!is.null(q)){
      # 优先采用已复核的 LD 天数，按时间而非文件夹顺序对齐。
      stamp <- function(v)as.numeric(as.POSIXct(v,tz="UTC",format="%Y-%m-%d %H:%M"))/60
      f0 <- max(1L,1L+ceiling((max(stamp(q$start))-begin)/1440))
      f1 <- min(ld,floor((min(stamp(q$end_inclusive))+1-begin)/1440))
      if(is.finite(f0)&&is.finite(f1)&&f0<=f1){first_default <- f0;last_default <- f1}
    }
    f <- num("first","从 LD 第几天开始",first_default,seq_len(ld))
    last <- num("last","到 LD 第几天结束（含当天）",max(f,last_default),f:ld)
    first <- begin+(f-1L)*1440L
    end <- begin+last*1440L
    times <- seq.int(first,end-1L)
    light <- (ct_clock(off)-ct_clock(on))%%1440
    if(min(light,1440-light)<60L)ct_stop("请核对开灯和关灯时间。该分析适用于每天明、暗期均至少 1 小时的 LD。")
    cat("仅使用 LD ",f,"–",last,"，",ct_fmt(first)," 至 ",ct_fmt(end-1L),"。\n",sep="")
    suspect <- vapply(z,function(d){
      at <- match(times,d$t)
      v <- d$light[at]
      ok <- !is.na(at)&d$status[at]=="1"&v%in%c("0","1")
      any(colSums(matrix(ok & v=="1",1440L))==0L)
    },logical(1))
    if(any(suspect) && toupper(ask("verify_ld","部分记录未检测到亮灯，确认所选时段都是 LD？Y 继续，N 退出","N"))!="Y")
      ct_stop("请核对 LD 天数和灯控记录。")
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
      cat("手动分组。排除通道保留在 Legacy 的原始记录中，不纳入 LD 分析。\n")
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
    sel <- data.frame(file=basename(files),group=groups,exclude=exclude,
      n=vapply(exclude,function(x)if(x=="0")32L else 32L-length(ct_delete(x)),integer(1)),
      md5=md,path=files,complete_days=0L,row.names=NULL)
    method <- choose_algorithm(ask,invalid,config)
    cat("早晚峰默认窗口为开关灯前 6 小时至后 3 小时。短明暗期自动缩短。\n",
        "上升时长单独计算，默认在转换前 9 小时取最低点到随后最高点，排除转换当分钟。\n",
        "新算法的找峰平滑宽度固定。下方可调整搜索范围和上升时长参数。\n",sep="")
    keys <- c("width","distance","m_before","m_after","e_before","e_after","m_rise","e_rise","endpoint","guard")
    advanced <- num("advanced","参数  1 用默认值  2 自定义（分钟）",if(any(keys%in%names(config)))2L else 1L,1:2)
    param <- function(k,label,def,allow)if(advanced==1L)def else num(k,label,def,allow)
    width <- param("width","上升时长与旧版 SG 对照窗口（5–719 的奇数）",241L,seq(5L,719L,by=2L))
    distance <- param("distance","旧版 SG 对照的候选峰最小间隔（1–720）",180L,1:720)
    night <- 1440L-light
    before <- function(x)min(360L,floor(x*.55))
    after <- function(x)min(180L,floor(x*.35))
    repeat{
      mb <- param("m_before","早峰从开灯前多少分钟开始找",before(night),1:min(night-1,719L))
      ma <- param("m_after","早峰找至开灯后多少分钟（0 表示到开灯当分钟）",after(light),0:min(light-1,719L))
      eb <- param("e_before","晚峰从关灯前多少分钟开始找",before(light),1:min(light-1,719L))
      ea <- param("e_after","晚峰找至关灯后多少分钟（0 表示到关灯当分钟）",after(night),0:min(night-1,719L))
      if(ma+eb<light && ea+mb<night && max(mb+ma,eb+ea)<=720L)break
      invalid("两个找峰窗不能重叠，每个窗口跨度不超过 720 分钟。")
    }
    mr <- param("m_rise","早峰上升时间分析取开灯前多少分钟",min(night,540L),2:night)
    er <- param("e_rise","晚峰上升时间分析取关灯前多少分钟",min(light,540L),2:light)
    endpoint <- param("endpoint","上升窗口终点  1 不含转换当分钟  2 包含转换当分钟",1L,1:2)
    guard <- param("guard","峰靠近开关灯前后多少分钟提示复核（不自动排除）",15,0:180)
    s <- list(version="LDpeak1",on=on,off=off,on_min=ct_clock(on),light=light,ld=ld,first=f,last=last,
       start=ct_fmt(first),last_time=ct_fmt(end-1L),method=method,order=3L,width=width,distance=distance,
       m_before=mb,m_after=ma,e_before=eb,e_after=ea,m_rise=mr,e_rise=er,endpoint=endpoint,guard=guard)
  }
  k <- length(groups)
  new_mode <- s$method>=4L
  if(new_mode&&min(s$m_before+s$m_after,s$e_before+s$e_after)<60L)
    ct_stop("三种新方法要求每个搜索窗跨度至少为 60 分钟。建议用默认窗口。")
  cat("\n开灯 ",s$on,"，关灯 ",s$off,"。LD ",s$first,"–",s$last,"。找峰方法为",
      alg_cn[s$method],"。\n",sep="")
  for(i in seq_along(groups))cat(sprintf("  %d  %s\n",i,groups[i]))
  cat("统计单位为每只果蝇。无论选哪种，都会另存逐日与多日平均轮廓的结果。\n",
      "  1  每只先按 ZT 平均多日活动，再找峰\n",
      "  2  每只先按天找峰，再平均有效峰时\n",sep="")
  allowed <- if(new_mode&&s$last>s$first)1:3 else 1:2
  if(length(allowed)==3L)cat("  3  跨日重复峰，优先找在不同天均出现的活动峰。只有一个有效窗口时标为待复核。\n")
  cat("逐日和跨日模式不借用选区外的数据，首日通常没有完整早峰窗口。\n")
  pref <- if(new_mode&&s$last-s$first>=2L)3L else 1L
  if(replot&&r$prev_basis%in%allowed&&s$method==r$s$method)pref <- r$prev_basis
  basis <- num("basis","选择统计依据",pref,allowed)
  if(new_mode)cat("本次为",alg_cn[s$method],"。其他算法只供核对，不会按显著性自动换算法。\n",
    "无有效峰的位置留空，待复核的候选保留并标记。上升时长独立使用 SG。\n",sep="")
  cat("每项独立检验。有效样本不足 2 只的组仅保留描述统计。\n")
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
  opt$layout <- num("layout","早晚峰指标图  1 合图  2 每项单独一张  3 两种都保存",2,1:3)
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
  opt$basis <- basis
  if(k>=2L && opt$scope!=2L)opt$ref <- num("ref","计算提前或延迟时的参照组编号",1,seq_len(k))
  opt$review <- num("review","个体峰位核对图（多页 PDF）  1 保存  2 跳过",1,1:2)
  if(toupper(ask("confirm","确认生成？Y 继续，N 退出","Y"))!="Y")return(invisible(NULL))
  dest <- file.path(home,paste0(if(replot)"LD_peaks_redraw_" else "LD_peaks_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  out <- dest
  id <- 1L
  while(file.exists(out)){id <- id+1L;out <- paste0(dest,"_",id)}
  if(!dir.create(out))ct_stop("无法创建结果目录。")
  cat("结果目录  ",out,"\n",sep="")
  if(!replot||!is.null(input)){
    source_md5 <- if(replot)r$sel$md5 else sel$md5
    s$version <- "LDpeak1.2"
    old <- s
    if(new_mode)old$method <- 1L
    r <- calculate(z,sel,old,times,out)
    r$sel$md5 <- source_md5
    r$s <- s
    r <- add_records(r,out)
    cat("按保留名单计算组平均。先逐分钟平均活动计数，再定位早晚峰。\n")
    r$average <- average_ld(r,z,times,opt)
    if(new_mode){
      cat("计算三种平滑方法的候选，主分析采用",alg_cn[s$method],"。\n")
      r <- new_modes(r,z,times,basis)
    }
  }else{
    dir.create(file.path(out,"Legacy"))
    writeLines("Source TXT unavailable. Original 1.0 workbook redrawn without changing peak detection.",
      file.path(out,"Legacy","Legacy_readme.txt"))
    write_excel_csv(r$per,file.path(out,"Legacy","MeanProfile.csv"))
    write_excel_csv(r$daily,file.path(out,"Legacy","Daily.csv"))
  }
  fit <- make_fit(r,opt)
  if(new_mode){
    chosen <- r$comparison[[alg_names[s$method]]]
    if(!isTRUE(all.equal(as.numeric(chosen),as.numeric(fit$individual$peak_min),tolerance=1e-8)))
      ct_stop("主算法与峰时对照表不一致，已停止。")
  }
  save_data(r,fit,opt,out,replot)
  draw_all(r,fit,opt,out)
  if(new_mode){
    compare_html(r,fit,opt,out)
    if(file.exists(file.path(out,"Compare.html")))cat("打开 Compare.html 可切换组平均、单通道和三种平滑方法。\n")
    else cat("可选安装 jsonlite 后重画以生成 Compare.html。Excel 中保留三种峰时。\n")
  }
  if(!is.null(r$average))cat("组平均峰时见 AveragePeaks，逐日峰时见 AverageDaily。统计检验仍使用 Individuals。\n")
  print(r$sel[,c("group","n","complete_days")],row.names=FALSE)
  if(any(!r$days$used_for_profile))cat("完整日与跨日分析跳过异常日，逐日分析按窗口判断，详见 Days。\n")
  if(new_mode)cat("结果见 Individuals。三种算法的个体峰时见 MethodComparison，需核对的记录见 Review。\n")
  if(!is.null(fit$shifts)){
    cat("相对参照组的峰时差（分钟）。负数为提前，正数为延迟。\n")
    print(fit$shifts[c("section","reference","group","n_ref","n","difference_min","method","significance")],row.names=FALSE)
  }
  cat("峰靠近开关灯或存在多个候选时，请核对逐日曲线和原始活动。\n",
      "上升时长和峰时差是两个指标。组平均曲线及其峰位只供展示。\n",sep="")
  cat("完成。统计表见 LD_peaks.xlsx，重画可直接选择该工作簿。\n")
  if(!batch&&interactive()&&.Platform$OS.type=="windows")try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(list(folder=out,algorithm=alg_names[s$method],basis=basis_names[basis],method_comparison=r$comparison,
                 average_peaks=r$average$AveragePeaks,average_daily=r$average$AverageDaily,
                 cross_day=r$cross,individuals=fit$individual,daily=r$daily,group_peaks=r$gp,summary=fit$summary,
                 overall=fit$test,comparisons=fit$pairs,shifts=fit$shifts))
}
})
message("已加载 ld_peak_auto() 1.2  |  LD 早晚峰与活动上升时间")
