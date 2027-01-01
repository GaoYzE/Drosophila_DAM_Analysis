# DAM Auto | DD 相位追踪 0.3（研究试用版）
# 在 RStudio 中用 UTF-8 打开，点 Source 后在控制台输入 dd_phase_auto()
# 名单放在原 TXT 旁边或其下一级。可直接读取 Fourier_selection.csv。
# 只创建 dd_phase_auto 一个入口。示例与文献见随附说明。
dd_phase_auto <- local({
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
labels_day <- function(days,ld) ifelse(days<=ld,paste("LD",days),paste("DD",days-ld))
clock <- function(v) sprintf("%02d:%02d",as.integer(v%/%60)%%24L,as.integer(v%%60))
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

methods_dd <- c("Acrophase","Evening","Dominant","Rise50","Fall50")
names_dd <- c("全天活动重心","主观晚峰候选","全天主峰","晚峰半高上升点","晚峰半高下降点")
diff24 <- function(x)(x+720)%%1440-720
phasevec <- exp((2i*pi/1440)*(0:1439))
mid5 <- seq(2,1437,by=5)
# 在等间隔格点使用固定跨度的二次局部回归。等价于逐点加权最小二乘的截距。
# 两端在同一天内循环，不借 LD 或其他天的数据。
localkernel <- function(half){
  u <- seq(-half,half)/half
  w <- (1-abs(u)^3)^3
  X <- cbind(1,u,u^2)
  drop(solve(crossprod(X,w*X),t(w*X))[1,])
}
getday <- function(x,anchor,kw,search,limits) {
  flags <- rep("",5)
  pos <- rep(NA_real_,5)
  miss <- sum(!is.finite(x))
  total <- if(miss) NA_real_ else sum(x)
  r <- alt <- altE <- NA_real_
  y <- numeric()
  floor0 <- 0
  peaks <- integer()
  result <- function() list(pos=pos,flags=flags,missing=miss,total=total,R=r,second=alt,second_E=altE,
      profile=list(y=unname(y),base=unname(floor0),peaks=unname(peaks-1L),ac=flags[1],dom=flags[3]))
  if(miss || total==0){
    flags[] <- if(miss)"gap" else "zero"
    return(result())
  }
  v <- sum(phasevec*x)
  r <- Mod(v)/total
  if (r>1e-10) pos[1] <- floor(Arg(v)*1440/(2*pi)+0.5)%%1440
  # 有向量不代表能可靠追踪。分散或双峰可能让重心落在低活动区。
  if(r<limits$rho || !is.finite(pos[1]))flags[1] <- "diffuse"
  b <- colSums(matrix(x,nrow=5))
  y <- expm1(pmax(0,as.numeric(stats::filter(log1p(b),kw,circular=TRUE))))
  floor0 <- as.numeric(stats::quantile(y,.1,names=FALSE))
  peaks <- which(y>c(y[288],y[1:287]) & y>=c(y[2:288],y[1]) & y>floor0+1e-7)
  peaks <- peaks[order(-y[peaks])]
  ratio <- function(k,others) {
    other <- others[abs(diff24(mid5[others]-mid5[k]))>=180]
    if(!length(other))return(0)
    (max(y[other])-floor0)/(y[k]-floor0)
  }
  if(length(peaks)){
    k <- peaks[1]
    pos[3] <- mid5[k]
    alt <- ratio(k,peaks)
    if(alt>=limits$twin)flags[3] <- "twin"
    # 全天重心另记录多峰提示。只要向量未相互抵消，仍可解释为重心。
  } else flags[3] <- "flat"
  ec <- peaks[abs(diff24(mid5[peaks]-anchor))<=search]
  if(!length(ec)){
    flags[c(2,4,5)] <- "no_peak"
  } else {
    k <- ec[1]
    pos[2] <- mid5[k]
    altE <- ratio(k,ec)
    if(altE>=limits$twin)flags[2] <- "twin"
    if(abs(diff24(pos[2]-anchor))>=search-15)flags[2] <- "edge"
    flags[4:5] <- flags[2]
    # 晚峰两侧最近的半高交点。只在 6 小时内搜索。
    half <- (y[k]+floor0)/2
    for(a in c(-1,1)){
      ix <- if(a<0)4 else 5
      steps <- which(y[(k-1+a*seq_len(72))%%288+1]<=half)[1]
      if(is.na(steps))flags[ix] <- "broad" else pos[ix] <- (mid5[k]+a*steps*5)%%1440
    }
  }
  if(sum(x>0)<10 || max(b)/total>.65)flags[] <- "sparse"
  result()
}
# 不用 Fourier 周期引导寻峰。仅用前一日通过初筛的候选来更新晚峰窗口。
track <- function(x,off,from,to,kw,limits,edits=NULL){
  n <- ncol(x)
  anchor <- off
  fresh <- TRUE
  locks <- matrix(FALSE,5,n)
  actions <- matrix("",5,n)
  notes <- matrix("",5,n)
  if(nrow_safe(edits)){
    loc <- cbind(match(edits$method,methods_dd),edits$day)
    actions[loc] <- edits$op
    notes[loc] <- edits$note
    locks <- actions=="set"
  }
  candidate <- vector("list",n)
  for(d in seq_len(n)){
    z <- getday(x[,d],anchor,kw,if(fresh)360 else 300,limits)
    z$anchor <- anchor
    if(z$flags[2]=="" && !fresh && abs(diff24(z$pos[2]-anchor))>limits$jump)
      z$flags[c(2,4,5)] <- "jump"
    # 晚峰的人工位置优先。缺失会中断半高点和拟合，明确锁定的其他标记保留。
    if(any(actions[,d]!="")){
      for(m in c(2L,1L,3L,4L,5L)){
        op <- actions[m,d]
        if(op=="")next
        if(op=="missing"){
          dep <- if(m==2)c(2,4,5) else m
          z$pos[dep] <- NA_real_
          z$flags[dep] <- "omitted"
          next
        }
        if(z$missing>0 || z$total==0)ct_stop("缺测或全零日不能人工指定位置。")
        pos <- edits$minute[edits$day==d & edits$method==methods_dd[m]]
        z$pos[m] <- pos
        z$flags[m] <- ""
        if(m==2){
          # 半高随锁定的晚峰重新求取。无可用高度时停止，避免把低谷当作峰。
          y <- z$profile$y
          base <- z$profile$base
          k <- pos%/%5+1
          z$flags[4:5] <- "broad"
          z$pos[4:5] <- NA_real_
          z$second_E <- NA_real_
          if(y[k]>base+1e-7)for(a in c(-1,1)){
            steps <- which(y[(k-1+a*seq_len(72))%%288+1]<=(y[k]+base)/2)[1]
            ix <- if(a<0)4 else 5
            if(!is.na(steps)){
              z$pos[ix] <- (mid5[k]+a*steps*5)%%1440
              z$flags[ix] <- ""
            }
          }
        }
      }
    }
    fresh <- z$flags[2]!=""
    if(!fresh) anchor <- z$pos[2]
    candidate[[d]] <- z
  }
  out <- lapply(seq_along(methods_dd),function(m){
    p <- vapply(candidate,function(a)a$pos[m],numeric(1))
    flag <- vapply(candidate,function(a)a$flags[m],character(1))
    d <- seq_len(n)
    delta <- unwrapped <- rep(NA_real_,n)
    seg <- integer(n)
    run <- 0L
    for(k in d){
      if(flag[k]!="" || !is.finite(p[k]))next
      if(k>1 && seg[k-1]>0){
        change <- diff24(p[k]-p[k-1])
        if(abs(change)>limits$jump){
          if(locks[m,k]){
            # 保留人工位置，但不把超过阈值的跳变硬连成一条线。
            run <- run+1L
            seg[k] <- run
            unwrapped[k] <- p[k]
            next
          }
          flag[k] <- "jump"
          next
        }
        delta[k] <- change
        unwrapped[k] <- unwrapped[k-1]+change
      } else {
        run <- run+1L
        unwrapped[k] <- p[k]
      }
      seg[k] <- run
    }
    ok <- seg>0 & d>=from & d<=to
    used <- rep(FALSE,n)
    slope <- tau <- rms <- r2 <- NA_real_
    state <- "too_short"
    best <- 0L
    if(any(ok)){
      group <- which.max(tabulate(seg[ok]))
      best <- sum(ok & seg==group)
      if(best>=limits$minimum){
        used <- ok & seg==group
        fit <- stats::lm(unwrapped ~ d,subset=used)
        slope <- unname(stats::coef(fit)[2])
        tau <- 24+slope/60
        err <- sum(stats::residuals(fit)^2)
        rms <- sqrt(err/sum(used))
        if(stats::var(unwrapped[used])>0)r2 <- 1-err/sum((unwrapped[used]-mean(unwrapped[used]))^2)
        state <- if(rms>60)"unstable" else if(best<(to-from+1))"partial" else "complete"
      }
    }
    list(days=data.frame(method=methods_dd[m],DD=d,minute=p,delta_min=delta,
        unwrapped_min=unwrapped,segment=ifelse(seg==0,NA,seg),flag=ifelse(flag=="","ok",flag),used=used,action=actions[m,],note=notes[m,]),
      fit=data.frame(method=methods_dd[m],state=state,usable=sum(ok),longest=best,
         fit_days=paste(which(used),collapse=","),n_fit=sum(used),drift_min_day=slope,
         tau_h=tau,RMSE_min=rms,R2=r2))
  })
  days <- do.call(rbind,lapply(out,"[[","days"))
  for(i in c("total","missing","R","second","second_E","anchor"))
    days[[i]] <- rep(vapply(candidate,"[[",numeric(1),i),length(out))
  list(days=days,profile=lapply(candidate,"[[","profile"),fit=do.call(rbind,lapply(out,"[[","fit")))
}

# 复核记录是纯数据。只读入数据标识、参数和逐点操作，不执行任何脚本。
nrow_safe <- function(x) !is.null(x) && nrow(x)>0L
blank_log <- function()data.frame(file=character(),channel=integer(),method=character(),day=integer(),
                                   op=character(),minute=integer(),note=character(),at=character())
review_meta <- function(path,q,ld,on,off,from,to,w,ndd,start){
  tag <- basename(path)
  side <- file.path(dirname(path),"Individuals.csv")
  list(format="DAM-DD-03",input=tag,hash=unname(tools::md5sum(path)),
       side=if(tolower(tag)=="fourier_selection.csv"&&file.exists(side))unname(tools::md5sum(side)) else "",
       files=q[c("file","md5","group","exclude")],ld=ld,on=clock(on),off=clock(on+off),
       from=from,to=to,width_min=w,dd=ndd,first=ct_fmt(start))
}
safe_num <- function(x,lo,hi) is.numeric(x) && length(x)>0 && all(is.finite(x)&x>=lo&x<=hi&x==floor(x))
read_review <- function(path,ui,base){
  fail <- function()ct_stop("复核记录无效或版本不符。请选择由 DD 0.2 或 0.3 导出的 JSON。")
  r <- tryCatch(jsonlite::fromJSON(paste(readLines(path,encoding="UTF-8",warn=FALSE),collapse="\n")),error=function(e)fail())
  m <- r$meta
  prev <- is.list(m) && identical(m$format,"DAM-DD-02")
  if(prev)m$format <- "DAM-DD-03"
  if(!is.list(m)||!identical(m$format,"DAM-DD-03")||!is.data.frame(m$files)||!nrow(m$files)||
     !identical(names(m$files),c("file","md5","group","exclude"))||anyNA(m$files)||
     !all(vapply(m$files,is.character,logical(1)))||!is.character(m$input)||length(m$input)!=1||
     !grepl("^(Fourier_selection[.]csv|Channel_selection[.]csv|[^/\\\\:]+[.]txt)$",m$input,ignore.case=TRUE)||
     !is.character(m$hash)||length(m$hash)!=1||!grepl("^[0-9a-f]{32}$",m$hash))fail()
  for(n in c("ld","from","to","dd","width_min"))if(length(m[[n]])!=1||!safe_num(m[[n]],0,1e6))fail()
  if(!is.character(m$on)||!is.character(m$off))fail()
  a <- r$events
  if(is.list(a)&&length(a)==0L)a <- blank_log()
  if(!is.data.frame(a)||!setequal(names(a),names(blank_log()))||anyNA(a))fail()
  a <- a[names(blank_log())]
  if(nrow(a)){
    if(!all(vapply(a[c("file","method","op","note","at")],is.character,logical(1)))||
       !all(a$file%in%m$files$file)||!all(a$method%in%methods_dd)||!safe_num(a$channel,if(prev)1 else -3,32)||any(a$channel==0)||
       !safe_num(a$day,1,m$dd)||!all(a$op%in%c("set","missing","reset"))||
       !safe_num(a$minute,-1,1439)||any((a$op=="set")!=(a$minute>=0))||
       any(!nzchar(trimws(a$note))|nchar(a$note)>180|grepl("^[[:space:]]*[=+@-]|[[:cntrl:]]",a$note))||
       any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+Z$",a$at)))fail()
  }
  if(length(r$method)!=1||!r$method%in%methods_dd||length(r$display)!=1||!safe_num(r$display,1,2)||
     length(r$source)!=1||!safe_num(r$source,1,3)||length(r$font)!=1||!safe_num(r$font,8,18))fail()
  # 在保存位置旁查找原始输入。如另存到下载目录，只需再选一次原名单。
  parent <- dirname(path)
  valid <- function(f) file.exists(f)&&!dir.exists(f)&&identical(basename(f),m$input)&&
    identical(unname(tools::md5sum(f)),m$hash)
  if(is.null(base)){
    for(f in file.path(c(file.path(parent,"Legacy"),parent),m$input))if(valid(f)){base <- f;break}
  }
  if(is.null(base)&&ui){
    cat("请再选上次结果 Legacy 文件夹中的 ",m$input,"。\n",sep="")
    base <- file.choose()
  }
  if(is.null(base)||!valid(base))ct_stop("找不到与本次复核匹配的 ",m$input,"。可将 JSON 放在上次结果的 Review.html 旁。")
  cfg <- list(from=m$from,to=m$to,source=r$source,method=match(r$method,methods_dd),
              display=r$display,font=r$font,width_min=m$width_min)
  if(!is.null(r$mean_cap))cfg$mean_cap <- r$mean_cap
  if(tolower(m$input)!="fourier_selection.csv"){
    cfg$ld <- m$ld
    cfg$on <- m$on
    cfg$off <- m$off
  }
  if(grepl("[.]txt$",m$input,ignore.case=TRUE)){
    cfg$groups <- m$files$group
    cfg$exclude <- m$files$exclude
  }
  list(meta=m,events=a,config=cfg,base=normalizePath(base,winslash="/"),parent=parent)
}
current_edits <- function(a){
  last <- !duplicated(a[c("file","channel","method","day")],fromLast=TRUE)
  a[last & a$op!="reset",,drop=FALSE]
}

# 同一个 Monitor 在不同名单下有不同的平均活动。内部标识 -1/-2/-3
# 只用于复核记录和查找，绝不会写入个体表或当成另一只果蝇。
scope_names <- c("Raw","Manual","Fourier")
average_sets <- function(key,source,isFT){
  rows <- lapply(unique(key$file),function(f){
    v <- key[key$file==f,]
    use <- list(rep(TRUE,nrow(v)),v$manual_keep)
    if(isFT)use[[3]] <- v$fourier_keep
    do.call(rbind,lapply(seq_along(use),function(k){
      ids <- v$channel[use[[k]]]
      data.frame(file=f,group=v$group[1],scope=scope_names[k],n=length(ids),
        members=paste(ids,collapse=","),selected=k==source,
        description=if(!length(ids))"empty" else if(length(ids)==1)"single" else "mean")
    }))
  })
  do.call(rbind,rows)
}
average_key <- function(sets){
  a <- sets[sets$n>0,]
  data.frame(file=a$file,group=a$group,channel=-match(a$scope,scope_names),
      manual_keep=NA,fourier_keep=NA,strength=NA_real_,fourier_h=NA_real_,boundary="",selected=a$selected)
}
average_tables <- function(fit,days,sets,mean_key,bins,t,ld){
  meta <- sets[sets$n>0,]
  # 每个平均轨迹用 file + scope 标识。保留完整名单便于复核。
  labels <- function(z){
    ii <- match(paste(z$file,z$channel),paste(mean_key$file,mean_key$channel))
    m <- meta[ii,c("file","group","scope","n","selected")]
    cbind(m,z[,setdiff(names(z),c(names(mean_key),"diff_min","comparable")),drop=FALSE])
  }
  id <- seq(1,length(t),by=5)
  table <- data.frame(start=ct_fmt(t[id]),day=labels_day((id-1)%/%1440+1,ld))
  for(k in seq_len(nrow(mean_key))){
    # 异常段保留时间留空数值，图上另标示原始读数，完整 TXT 保存在 Legacy。
    p <- bins[[k]]
    y <- p$counts
    y[p$bad+1L] <- NA_real_
    table[[paste(meta$scope[k],meta$group[k],sep=" / ")]] <- y
  }
  list(AverageSets=sets,AverageFits=labels(fit),AverageDaily=labels(days),AverageActivity=table)
}
audit_table <- function(a){
  a$target <- ifelse(a$channel<0,"average","individual")
  a$scope <- ""
  j <- which(a$channel<0)
  if(length(j)){
    a$scope[j] <- scope_names[-a$channel[j]]
    a$channel[j] <- NA_integer_
  }
  a
}

guide <- function()data.frame(field=c("Overview","Fits / Daily","selected","minute","delta_min","unwrapped_min","R","multi_peak","second / second_E","anchor","flag","flag (2)","used","state","tau_h","RMSE_min","comparable","diff_min","Fourier","Legacy","Diagram"),
  meaning=c("每组各方法的通道数与拟合情况。只统计本次筛选保留的通道。",
    "全部原始编号。每只果蝇有 5 套结果。一个通道算一个个体，逐日值不可当独立重复。",
    "TRUE 为本次合图和汇总对象。原始 32、人工保留与 Fourier 达标使用相同的逐只计算结果。",
    "从每日原开灯时刻起算的分钟。time 为实际记录时间，DD 没有实际开关灯。",
    "今天相对昨天的有符号差值，正为变晚，负为变早。跨缺失或待复核日留空。",
    "连续段内展开的相位，用于拟合。一天边界两侧的 23:50 和 00:10 相差 20 分钟。",
    "第一谐波合向量长度除以总计数，0 到 1。与 Fourier 强度不是同一指标。",
    "全日相隔至少 3 小时的次峰达到主峰的 80%。重心可以落在两峰之间。",
    "全日或晚峰窗内的次峰与主峰之比。两者均先减去平滑曲线第 10 百分位数。",
    "晚峰搜索窗中心，单位为分钟。首日以原关灯时间为中心，之后优先接续可信晚峰。",
    "ok 通过初筛。gap 缺测，zero 全日为零，sparse 过于稀疏，diffuse 重心分散，flat 无局部峰。",
    "twin 多个相近高峰，edge 峰靠近窗口边缘，jump 变化超过 4 小时，no_peak 窗内无峰，broad 半高点超出 6 小时。",
    "实际参与拟合的日期。取指定范围内最长连续可用段，至少 4 天。并列取较早的一段。",
    "complete 覆盖拟合窗，partial 覆盖部分，unstable 残差均方根大于 60 分钟，too_short 连续天数不足。",
    "24 + drift_min_day / 60，逐日相位线性拟合的近似周期。短记录、切换双峰或波形改变时须复核。",
    "相位与拟合直线的均方根偏差，单位为分钟。残差和 R² 不能单独判断节律显著性。",
    "仅同一 DD 日范围、拟合完整、Fourier 表中有达标周期且不在搜索端点时对照。时间端点沿用各自方法。",
    "拟合周期减 Fourier 周期，单位分钟。差异不代表真实误差。",
    "只复用原输出。名单控制选择，周期不参与寻峰。达标也可能出现无可用拟合的通道。",
    "原始 TXT 和所用名单副本。此新模块没有旧版 DD 追踪结果。",
    "每行两天，右半重复次日。红点为通过初筛的候选，空心橙点待复核。柱高上限见 Settings，粉色标出异常时段。"))
book <- function(all,folder){
  all$Guide <- rbind(all$Guide,data.frame(field=c("action / origin","auto_*","History / Manual","Manual point","Recalculation"),
    meaning=c("set 指定或确认，missing 排除。origin 中 retracked 代表受到其他标记影响而改变的候选。omitted 表示人工缺失或晚峰排除后无半高点。",
    "始终为未经人工修改的自动结果。修改重心后相位线代表人工复核位置，不能再等同于纯算法重心。",
    "History 为逐次操作，Manual 为当前有效标记。记录中的 minute 是从参考起点算起的分钟，-1 表示无指定时间，at 为 UTC。",
    "蓝色菱形表示人工锁定。与前一日位置相差超过 4 小时时开始新段。空心橙点不参与拟合。",
    "晚峰改变会更新当日半高点和后续未锁定晚峰。标记仅对相应个体生效，不改变原始计数、筛选名单或 Fourier 结果。")))
  all$Guide <- rbind(all$Guide,data.frame(field=c("AverageSets","AverageActivity","AverageDaily","AverageFits","Scope","Review"),
    meaning=c("按名单列出每组实际纳入的原通道。n=0 无相位，n=1 是单只记录。selected 指本次合图所用名单。",
      "每只每 5 分钟先求和，再按固定名单取平均。计算用未截断的计数。整机异常时段留空。",
      "先将每分钟活动按固定名单平均，再用相同的 5 种方法找逐日位置。组平均轨迹与单通道独立复核。",
      "组平均活动曲线的拟合结果，不能作为独立个体参与组间检验，也不等于逐只拟合周期的均值。",
      "Raw 原始全部，Manual 人工保留，Fourier 人工保留且达标。DD 名单同时用于绘制 LD。空组只列在 AverageSets。",
      "History 和 Manual 的 target 区分 individual 单通道和 average 组平均。组平均按 file 和 scope 区分。")))
  wb <- openxlsx::createWorkbook()
  style <- openxlsx::createStyle(fontColour="#FFFFFF",fgFill="#154258",textDecoration="bold",valign="center")
  for(n in names(all)){
    a <- all[[n]]
    openxlsx::addWorksheet(wb,n,gridLines=FALSE)
    openxlsx::writeData(wb,n,a,headerStyle=style,withFilter=n!="Guide",keepNA=FALSE)
    openxlsx::freezePane(wb,n,firstActiveRow=2,firstActiveCol=if(n%in%c("Fits","Daily","Channels"))4 else 2)
    wide <- pmax(14,nchar(names(a))+4)
    wide[names(a)%in%c("time","first_day","file","start","end_inclusive","field","group","fit_days")] <- 26
    wide[names(a)%in%c("md5","exclude","fourier_keep")] <- 42
    if(n=="Guide")wide[2] <- 105
    if(n=="AverageSets")wide[names(a)=="members"] <- 86
    openxlsx::setColWidths(wb,n,cols=seq_along(a),widths=wide)
    openxlsx::setRowHeights(wb,n,1,24)
    if(n=="Guide"){
      openxlsx::addStyle(wb,n,openxlsx::createStyle(wrapText=TRUE,valign="center"),rows=2:(nrow(a)+1),cols=2,gridExpand=TRUE)
      openxlsx::setRowHeights(wb,n,2:(nrow(a)+1),36)
    }
  }
  # 纯表格输出。有的 openxlsx 版本仍会写入指向不存在的空图层的关系，以及只含 A1 的工作表范围。
  # 对本工具自己的文件修正这两项，便于 Excel 以外的读取程序逐行读取数据。
  tmp <- tempfile(fileext=".xlsx")
  openxlsx::saveWorkbook(wb,tmp,overwrite=FALSE)
  target <- file.path(normalizePath(folder,winslash="/"),"DD_phase.xlsx")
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

  unlink(c(root,tmp),recursive=TRUE)
}
render_html <- function(key,bins,days,fit,settings,folder,profiles,events,meta){
  html <- paste(c(
"<!doctype html><html lang=\"zh-CN\"><head><meta charset=\"utf-8\">",
"<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>DAM Auto · DD 相位复核</title>",
"<style>",
"*{box-sizing:border-box}body{margin:0;background:#f2f6f7;color:#1e3c4e;font:14px/1.55 -apple-system,BlinkMacSystemFont,\"Segoe UI\",\"Microsoft Yahei\",\"Noto Sans CJK SC\",sans-serif;font-variant-numeric:tabular-nums}main{max-width:1490px;margin:auto;padding:16px 22px}",
"header,.line,.controls,.tools,.metrics,.legend,.row,.tabs{display:flex;align-items:center;gap:10px;flex-wrap:wrap}header{margin-bottom:14px;justify-content:space-between}header strong{font:700 23px Georgia;color:#006e64;border-right:1px solid #bcced4;padding-right:14px;letter-spacing:-.4px}h1,h2,p{margin:0}h1{font-size:20px}h2{font-size:16px}.sub,small,summary{color:#526b7c;font-size:13px}.controls,section,.metrics,details.panel{background:white;padding:14px 16px;border:1px solid #d7e3e6;border-radius:11px}section{min-width:0}.controls{align-items:center;gap:12px}label{font-size:13px;color:#456475}button,select,input{font:inherit;color:#173749;background:white;border:1px solid #b6ccd3;border-radius:6px;padding:6px 10px;min-height:34px;line-height:1.33}button,select,summary{cursor:pointer}button:hover:enabled,select:hover{border-color:#027a70;background:#f3f9f8}button:focus-visible,input:focus,select:focus{outline:2px solid #68b4ae;outline-offset:1px}button.active,button.active:hover:enabled{background:#076e63;color:#fff;border-color:#076e63}button:disabled{opacity:.42;cursor:default}select{max-width:100%;font-size:14px}button{white-space:nowrap}.tools{gap:6px}.line{justify-content:space-between}.metrics{margin-bottom:12px;padding:10px 16px;gap:0}.metrics>div{flex:1;min-width:139px;border-right:1px solid #e2eaec;padding-left:16px}.metrics>div:first-child{padding-left:0}.metrics>div:last-child{border:0}.metrics b{display:block;font-size:19px;line-height:1.4}.metrics>div:first-child b{color:#007466}.grid{display:grid;grid-template-columns:minmax(0,1fr) minmax(400px,35%);gap:12px;align-items:start}.legend{padding:6px 0 0;font-size:12px;color:#456577;gap:11px}.legend b{font-size:15px}.red{color:#bd2238}.amber{color:#a95300}.teal{color:#007568}.blue{color:#07649b}canvas{display:block;width:100%;cursor:crosshair;touch-action:pan-y}.scroll{overflow:auto}.note,.notice{padding:9px 11px;background:#ebf6f4;border-radius:6px;color:#205356;line-height:1.6;font-size:13px;margin-top:9px}.notice{background:#fff5e6;color:#854e13}.line .sub{font-size:12px}",
"#meta{margin:8px 2px;color:#476579;font-size:13px}table{width:100%;font-size:13px;white-space:nowrap;border-collapse:collapse;margin:9px 0}td,th{text-align:right;padding:6px;border-bottom:1px solid #e5ecef}th{font-weight:500;color:#486778;background:#f3f7f8}th:first-child,td:first-child{text-align:left}tr.used td:last-child{color:#007769;font-weight:700}tr.warn{color:#a14f08}#body tr:hover{background:#f2f8f7}#body tr.chosen{background:#e1f3ef;box-shadow:inset 3px 0 #00796c}#body tr{cursor:pointer}#body tr td:nth-child(3){font-weight:600}#body tr.manual{color:#005e91}input{accent-color:#077667;min-width:0}input[type=checkbox]{min-height:0;vertical-align:middle}.tools input{font-size:14px}#foot{margin:12px 0}#nodata{padding:28px;background:white;border:1px solid #e5d1b5;border-radius:8px}#nodata button{margin-top:12px}summary{font-weight:600}details{margin-top:10px}details p{margin:8px 0}#status,#count{font-size:12px;color:#176055;background:#dbf1ec;border-radius:5px;padding:3px 8px}#group{max-width:215px}#edit{border-top:1px solid #dae5e7;margin-top:12px;padding-top:12px}#time{font-size:17px;padding:4px 7px;max-width:125px}#why{width:100%;margin:9px 0;display:block}#tips,#notice{font-size:13px}#notice{color:#007164}#starter{border:0;background:transparent;padding:0;color:#00746b}#candidates{margin:7px 0;display:flex;gap:5px;flex-wrap:wrap}#candidates button,.compact{font-size:12px;padding:4px 8px;min-height:28px}#candidates button{color:#07645a;border-color:#bad9d3}#why::placeholder{color:#718894}#reset{border-color:transparent;color:#265d78}#skip{color:#91472c}#msg{padding:5px 0 0;font-size:13px;color:#1e6355}#msg.bad{color:#a34d0b}#profile{margin-top:12px;padding-top:10px;border-top:1px solid #dbe6ea}#method{font-weight:600;color:#0a6058}#tip{margin-top:3px}#history td{max-width:420px;white-space:normal;overflow-wrap:anywhere}#files{margin-left:auto}.tabs{gap:5px}.tabs button{font-size:13px}.scroll table{min-width:355px}#dirty{font-size:12px;padding-left:4px}#daytable{max-height:335px}#daytable th{position:sticky;top:0}",
"@media(max-width:1100px){main{padding:11px}#plot,#zoom{min-width:540px}.controls{gap:8px}.metrics>div{min-width:115px;padding-left:10px}}",
"@media(max-width:990px){.grid{grid-template-columns:100%}.metrics{row-gap:12px}#plot,#zoom{min-width:605px}#files{margin:0}}",
"@media(max-width:650px){main{padding:8px}.metrics{padding:8px}.metrics>div,.metrics>div:first-child{min-width:33%;padding-left:6px;border:0}.metrics b{font-size:16px}.metrics small{font-size:11px}section,.controls,details.panel{padding:10px}h1{font-size:17px}header strong{font-size:20px}label{max-width:100%}header{margin:7px 0 10px}.tools button{font-size:13px;padding:6px 8px}#daytable td,#daytable th{padding:6px 3px}.scroll table{min-width:310px}#group{max-width:180px}.line{gap:6px}}",
"[hidden]{display:none!important}",
"#mode{display:inline-flex;border-radius:9px;background:#edf2f5;padding:3px;gap:2px}",
"#mode button{font-size:14px;border:none;background:transparent;color:#456274;padding:6px 12px;min-height:30px;font-weight:600}",
"#mode button.active{background:#08796f;color:white;box-shadow:0 1px 3px #0e4a4f20}",
"#guideMean{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:6px;padding:8px 13px;margin:0 0 12px;background:#e5f4f0;color:#21594f;font-size:13px;border-radius:8px}",
"#guideMean details{margin:0;max-width:100%}#guideMean summary{font-size:13px;color:#00665e}#members{overflow-wrap:anywhere}",
"#guideMean.single{color:#8a4d0d;background:#fff2d8}",
"#manual{margin-right:6px}#scope{max-width:100%}",
"</style></head><body><main>",
"<header><div class=\"row\"><strong>DAM Auto</strong><h1>DD 相位复核</h1><span class=\"sub\">0.3</span></div>",
"<div class=\"tools\" id=\"files\"><span id=\"count\"></span><span id=\"dirty\" class=\"amber\"></span>",
"<button id=\"undo\" disabled>撤销</button><button id=\"redo\" disabled>重做</button>",
"<button id=\"load\">载入记录</button><input type=\"file\" id=\"file\" hidden accept=\".json\">",
"<button id=\"csv\">导出明细</button><button class=\"active\" id=\"export\">保存复核记录</button></div></header>",
"<div class=\"controls\"><div id=\"mode\" role=\"group\" aria-label=\"追踪对象\"><button id=\"mean\" class=\"active\" aria-pressed=\"true\">组平均</button><button id=\"individual\" aria-pressed=\"false\">单通道</button></div><label>范围 <select id=\"scope\"></select></label><label>组别 <select id=\"group\"></select></label>",
"<div class=\"tools\" id=\"channelTools\"><label>通道 <select id=\"channel\"></select></label><button id=\"prev\" aria-label=\"上一只\">‹</button><button id=\"next\" aria-label=\"下一只\">›</button></div>",
"<label>红线 <select id=\"method\"></select></label><button id=\"find\" class=\"compact\">下一处待复核 →</button></div>",
"<div class=\"line\"><div id=\"meta\"></div><div id=\"notice\" role=\"status\"></div></div>",
"<div id=\"nodata\" hidden><p>这组在当前范围内没有可显示的通道。原始活动记录仍然保留。</p><button id=\"manual\" class=\"active\">改看人工保留</button><button id=\"raw\">查看原始 32 通道</button></div>",
"<div id=\"view\">",
"<div id=\"guideMean\"><span id=\"meanInfo\"></span><details><summary>查看纳入通道</summary><div id=\"members\"></div></details></div>",
"<div class=\"metrics\"><div><small>复核后周期</small><b id=\"tau\"></b></div><div><small>自动拟合周期</small><b id=\"autoTau\"></b></div><div><small>每日变化</small><b id=\"drift\"></b></div><div><small>拟合残差 RMS</small><b id=\"rmse\"></b></div><div><small id=\"m5\">Fourier 周期</small><b id=\"fourier\"></b></div><div><small id=\"m6\">Fourier 强度</small><b id=\"strength\"></b></div></div>",
"<div class=\"grid\"><section>",
"<div class=\"line\"><h2 id=\"title\"></h2><div class=\"tabs\"><button id=\"ld\">LD + DD</button><button id=\"dd\">仅 DD</button><button id=\"save\">保存图像</button></div></div>",
"<div class=\"legend\"><span><b class=\"red\">●</b> 自动</span><span><b class=\"amber\">○</b> 待复核</span><span><b class=\"blue\">◆</b> 人工锁定</span><label><input type=\"checkbox\" id=\"fit\"> 拟合线</label><label id=\"limitBox\">每 5 分钟上限 <select id=\"limit\" aria-label=\"组平均图柱高上限\"></select> 次/只</label><span id=\"limitSingle\" hidden>每 5 分钟 0–50 次</span></div>",
"<div class=\"scroll\"><canvas id=\"plot\" aria-label=\"双绘活动图。点击 DD 时段选择日期和位置\"></canvas></div>",
"<p id=\"tip\" class=\"sub\"></p>",
"<div id=\"profile\"><div class=\"line\"><h2 id=\"zoomTitle\"></h2><small>灰柱为活动计数，绿线为局部回归，蓝色虚线为预选</small></div>",
"<div class=\"scroll\"><canvas id=\"zoom\" aria-label=\"当日活动曲线。点击预选位置\"></canvas></div></div>",
"<p class=\"sub\" id=\"zoomText\"></p>",
"<div id=\"desc\" class=\"note\"></div>",
"</section>",
"<section><div class=\"line\"><h2>逐日位置</h2><span id=\"status\"></span></div>",
"<div class=\"scroll\" id=\"daytable\"><table><thead><tr><th>DD</th><th>自动</th><th>当前</th><th>较前日</th><th>状态</th><th>拟合</th></tr></thead><tbody id=\"body\"></tbody></table></div>",
"<div class=\"line\"><small>点击行选日期。变化以分钟计，正数表示变晚。</small></div>",
"<div id=\"edit\">",
"<div class=\"line\"><h2 id=\"editTitle\"></h2><span class=\"sub\" id=\"editDate\"></span></div>",
"<div id=\"candidates\"></div>",
"<div class=\"tools\"><label>实际时刻 <input type=\"text\" id=\"time\" inputmode=\"text\" placeholder=\"HH:MM\" maxlength=\"5\" size=\"6\"></label><button id=\"minus\">−1 分</button><button id=\"plus\">+1 分</button></div>",
"<input type=\"text\" maxlength=\"180\" id=\"why\" aria-label=\"复核理由\" placeholder=\"修改或排除时填写原因，例如双峰、记录异常\">",
"<div class=\"tools\"><button id=\"lock\" class=\"active\">锁定位置</button><button id=\"skip\">标为缺失</button><button id=\"reset\">恢复自动</button></div>",
"<div id=\"msg\" role=\"status\"></div>",
"</div>",
"<div class=\"note\" id=\"result\"></div><div class=\"notice\" id=\"caution\" hidden></div>",
"</section></div></div>",
"<details class=\"panel\" id=\"audit\"><summary id=\"auditTitle\">复核历史</summary><div class=\"scroll\"><table><thead><tr><th>复核对象</th><th>标记</th><th>日期</th><th>操作</th><th>时刻</th><th>原因</th><th>记录时间</th></tr></thead><tbody id=\"history\"></tbody></table></div></details>",
"<details class=\"panel\"><summary>如何改点、保存和重新生成 Excel</summary>",
"<p>1. 点击双绘图中的 DD 位置或右侧日期行。在下方单日图上点选时间，用 ±1 分微调。点击“锁定位置”才会应用。确认原候选可直接锁定。换点或排除请填写原因。</p>",
"<p>2. 修改晚峰会按新位置重算两侧半高点及后续未锁定晚峰。蓝色菱形始终保留。跨越 4 小时以上的人工跳变会开启新段。全零或缺测日不允许补画。† 表示当天有相近的多个活动峰。</p>",
"<p>3. 点击“保存复核记录”下载 DD_review.json。下次可在此页面载入。若需重出 Excel 和通道合图，把 JSON 放在原 Review.html 旁，重新运行 dd_phase_auto() 选择 JSON 即可。若文件另存，按提示选择 Legacy 中的对应输入。结果另存到新文件夹。</p>",
"<p>每行的右半重复次日。DD 全程黑暗，两种灰色仅用于对照原作息。粉色表示记录异常。单通道图上限固定为 50，组图上限可调，仅限制显示。红线不跨缺测日，穿过每日参考起点时图上断线、计算仍按圆周取差。</p>",
"<p>“组平均”先在每分钟对相同名单的活动取平均，再追踪 5 项标记。黑柱为每只每 5 分钟的平均活动，保留小数。单通道的人工标记不改变组平均，三个范围也独立复核。聚合会让不同步的峰互相抵消，个体统计请看 Fits 和 Daily。</p>",
"<p>导出明细跟随当前视图。组平均明细含当前范围下的所有非空组，个体明细保留全部通道。保存复核记录会一起保存两种视图的标记。在组平均页保存时，R 将按当前范围生成合图，在单通道页保存时沿用最初的名单。红线类型和显示天数跟随保存时的设置。</p>",
"</details><p id=\"foot\" class=\"sub\">复核记录仅保存在当前页面。关闭前请点“保存复核记录”下载 JSON，下次载入即可继续。所有计算在本地完成。</p>",
"</main><script type=\"application/json\" id=\"data\">@@DATA@@</script>",
"<script>",
"'use strict';",
"const data=JSON.parse(document.querySelector('#data').textContent),s=data.settings[0],$=id=>document.getElementById(id);",
"const set=(id,v)=>$(id).textContent=v, opt=(id,name,value)=>$(id).add(new Option(name,value));",
"const labels={omitted:\"已排除\",ok:'通过',gap:'缺测',zero:'全零',diffuse:'分散',sparse:'稀疏',twin:'多峰',jump:'跳变',edge:'窗边',no_peak:'无峰',broad:'半高不明',flat:'平坦'};",
"const states={complete:'完整拟合',partial:'部分天数',unstable:'波动较大',too_short:'连续天数不足'};",
"const hints=['活动重心综合一天内所有活动。双峰时重心可以落在两峰之间，甚至落在几乎没有活动的时刻。','初次寻找原关灯前后 6 小时内的峰。后续以最近可信晚峰为中心接着找。遇到歧义时以橙圈提示。','每天单独找局部回归平滑后的全日最高峰。早晚两个峰轮流占优势时，红线可能跳到另一支。','从候选晚峰向前寻找半高位置，反映活动升高的时间。它和第一次活动的时刻含义不同。','从候选晚峰向后寻找半高位置，反映活动回落的时间。它和最后一次活动的时刻含义不同。'];",
"const num=(x,n=2,unit='')=>Number.isFinite(x)?x.toFixed(n)+unit:'—',signed=(x,n=1,unit='')=>Number.isFinite(x)?(x>0?'+':'')+num(x,n,unit):'—';",
"const pad=x=>String(x).padStart(2,'0'),mins=t=>Number(t.slice(0,2))*60+Number(t.slice(3,5)),tm=m=>pad(Math.floor(m/60)%24)+':'+pad(m%60);",
"const on=mins(s.on.padStart(5,'0')),lengthL=(mins(s.off.padStart(5,'0'))-on+1440)%1440;",
"const N=s.LD+s.DD, M=data.methods.length,groups=[...new Set(data.rows.map(r=>r.group))];",
"let i,ms,ff,dd,vis,onlyDD=s.display===2,shape;",
"opt('scope','原始 32 通道',1);opt('scope','人工保留',2);if(s.FT_threshold!==null)opt('scope','人工保留且强度 ≥ '+s.FT_threshold,3);",
"$('scope').value=s.source;",
"data.methods.forEach((m,j)=>opt('method',data.labels[j],m));$('method').value=s.method;",
"let meanMode=true,lastChannel=new Map();",
"for(const c of [5,10,15,20,25,30,40,50])opt('limit',String(c),c);",
"$('limit').value=String(s.mean_cap);",
"const cap=()=>meanMode?+$('limit').value:50;",
"$('limit').onchange=()=>{draw();paintZoom()};",
"const scopeLabel=r=>({Raw:'原始全部',Manual:'人工保留',Fourier:'Fourier 达标'}[r.scope]||'');",
"const subject=r=>r.channel<0?scopeLabel(r)+'组平均 (n = '+r.n+')':'Ch '+pad(r.channel);",
"function allowedIndividual(r){return r.channel>0&&[true,r.manual_keep,r.fourier_keep][+$('scope').value-1]}",
"function allowed(r){return meanMode?r.channel===-(+$('scope').value):allowedIndividual(r)}",
"function modeSwitch(mean){",
" meanMode=mean;",
" for(const id of ['mean','individual']){",
"   const on=mean===(id==='mean');",
"   $(id).classList.toggle('active',on);$(id).setAttribute('aria-pressed',String(on))",
" }",
" regroup()",
"}",
"$('mean').onclick=()=>modeSwitch(true);$('individual').onclick=()=>modeSwitch(false);",
"$('manual').onclick=()=>{$('scope').value=2;regroup()};",
"function regroup(initial=false){",
" const old=$('group').value;",
" $('group').replaceChildren();",
" groups.forEach(g=>opt('group',g+'  ·  '+data.rows.filter(r=>r.group===g&&allowedIndividual(r)).length+' 只',g));",
" if(groups.includes(old))$('group').value=old;",
" else if(initial)$('group').value=data.rows.find(allowed)?.group||groups[0];",
" channels();",
"}",
"function channels(){",
" const group=$('group').value,old=lastChannel.get(group)??'';",
" $('channelTools').hidden=meanMode;",
" $('channel').replaceChildren();",
" data.rows.forEach((r,k)=>{if(r.group===group&&allowed(r))opt('channel',subject(r),k)});",
" if(old!==''&&[...$('channel').options].some(o=>o.value===old))$('channel').value=old;",
" show()",
"}",
"function show(){",
" const e=$('channel');$('prev').disabled=e.selectedIndex<=0;$('next').disabled=e.selectedIndex>=e.length-1;",
" $('nodata').hidden=!!e.length;$('view').hidden=!e.length;",
" const info='LD '+s.LD+' 天 · DD '+s.DD+' 天　拟合范围 DD '+s.fit_from+'–'+s.fit_to+'　每日起点 '+s.on;",
" $('find').disabled=!e.length;",
" if(!e.length){set('meta',info);$('nodata').querySelector('p').textContent=$('group').value+' 在当前范围内为 0 只，无法绘制活动轨迹或拟合周期。';return}",
" if(!meanMode)lastChannel.set($('group').value,e.value);",
" $('guideMean').hidden=!meanMode;$('limitBox').hidden=!meanMode;$('limitSingle').hidden=meanMode;",
" set('tip','左半为当天，右半为次日。点击 DD 区域选点，下方可查看当日曲线。');",
" i=+e.value;ms=$('method').selectedIndex;const now=evaluate(i,locks)[ms];ff=now.fit;dd=now.rows;",
" set('autoTau',num(data.fit[i*M+ms].tau_h,2,' h'));",
" if(focusKey!==i+'|'+ms){",
"   activeDay=dd.find(z=>z.flag!=='ok'&&!blocked(i,z.DD)&&!z.action)?.DD||Math.min(s.fit_from,s.DD);",
"   focusKey=i+'|'+ms",
" }",
" const r=data.rows[i];set('meta',r.file+'　'+info+'　'+(!r.manual_keep?'已人工排除':r.fourier_keep===false?'人工保留，Fourier 未入选':r.fourier_keep?'人工保留，Fourier 达标':'人工保留'));",
" if(meanMode){",
"   set('meta',r.file+'　'+info+'　'+scopeLabel(r));",
"   $('guideMean').classList.toggle('single',r.n===1);",
"   set('meanInfo',r.n===1?'仅 1 只，曲线等同于该通道的活动记录。这里的复核标记单独保存。':'先按同一时刻平均 '+r.n+' 只的活动，再定位红线。组平均和单通道的标记独立保存。');",
"   set('members',r.members.split(',').join('、'))",
" }",
" set('title',r.group+'  /  '+(meanMode?(r.n===1?'仅 1 只':'组平均'):'Ch '+pad(r.channel))+' · '+data.labels[ms]);set('desc',hints[ms]);set('status',states[ff.state]);",
" set('drift',signed(ff.drift_min_day,1,' min'));set('tau',num(ff.tau_h,2,' h'));set('rmse',num(ff.RMSE_min,1,' min'));",
" set('m5',meanMode?'纳入个体':'Fourier 周期');set('m6',meanMode?'有效拟合日':'Fourier 强度');",
" set('fourier',meanMode?r.n+' 只':num(r.fourier_h,2,' h'));set('strength',meanMode?dd.filter(d=>d.used).length+' / '+(s.fit_to-s.fit_from+1)+' 天':num(r.strength,3));",
" $('body').replaceChildren();",
" for(const d of dd){",
"  const tr=document.createElement('tr');tr.dataset.day=d.DD;tr.tabIndex=0;",
"  tr.className=[d.used?'used':'',d.flag!=='ok'?'warn':'',d.action==='set'?'manual':''].join(' ');",
"  tr.onclick=()=>pick(d.DD);tr.onkeydown=e=>{if(e.key==='Enter')pick(d.DD)};",
"  const lab=d.action==='set'?(d.split?'锁定分段':'已锁定'):d.flag==='ok'&&d.changed?'重算':labels[d.flag];",
"  [d.DD,labelTime(d.auto_minute),labelTime(d.minute),signed(d.delta_min,0),lab+(d.multi_peak&&d.flag==='ok'&&!d.action?' †':''),d.used?'✓':''].forEach(x=>{const td=document.createElement('td');td.textContent=x;td.title=(d.time||'')+' '+d.note;tr.append(td)});",
"  $('body').append(tr)",
" }",
" set('result',(ff.fit_days?'实际拟合日为 DD '+ff.fit_days.replaceAll(',','、')+'。':'有效日期不足连续 4 天，未估算周期。')+(ff.diff_min!==null?'拟合周期与 Fourier 的差值为 '+signed(ff.diff_min,1,' 分钟')+'。':'')+(meanMode?' 这是组活动轨迹的周期估计，不能当作个体周期的平均值。':'')+(s.FT_from!==null?' Fourier 使用 DD '+s.FT_from+'–'+s.FT_to+'。':''));",
" let notes=[];",
" if(dd.some(d=>d.multi_peak&&d.flag==='ok'))notes.push('† 当天有相近的多个高峰，请核对红线所指的位置。');",
" if(ff.state==='unstable')notes.push('残差超过 60 分钟，拟合仅供复核。');",
" if(r.boundary)notes.push('Fourier 峰位于搜索边界，需复核。');",
" if(ff.diff_min!==null&&Math.abs(ff.diff_min)>=30)notes.push('两种周期估计相差至少半小时，请结合原始活动判断。');",
" $('caution').hidden=!notes.length;set('caution',notes.join(' '));",
" pick(activeDay)",
"}",
"function draw(exportOnly=false){",
" if($('view').hidden||!dd)return;",
" $('dd').classList.toggle('active',onlyDD);$('ld').classList.toggle('active',!onlyDD);",
" const start=onlyDD?s.LD:0,n=N-start,cv=$('plot'),ctx=cv.getContext('2d');",
" const w=Math.max(640,Math.floor(cv.getBoundingClientRect().width)),l=49,r=22,t=29,H=Math.ceil(Math.max(25,Math.min(56,346/n))),height=H*n+t+35,U=(w-l-r)/576;",
" shape={start,n,l,t,U,H};",
" cv.width=w*2;cv.height=height*2;cv.style.height=height+'px';ctx.scale(2,2);",
" ctx.fillStyle='white';ctx.fillRect(0,0,w,height);ctx.font='12px system-ui,sans-serif';ctx.textAlign='center';ctx.fillStyle='#395365';",
" for(let j=0;j<5;j++){const x=l+144*j*U;ctx.fillText(tm(on+720*j),x,t-10);ctx.fillText(String(12*j),x,height-20)}",
" ctx.fillText('Time (h)',(l+w-r)/2,height-4);",
" const b=data.bins[i],bad=new Set(b.bad),points=[[],[]];",
" const use=dd.filter(d=>d.used);",
" const phasefit=d=>{",
"  if(!use.length||!d.used)return null;",
"  let a=use[0].minute,mean=0;",
"  for(let j=0;j<use.length;j++){",
"    if(j>0)a+=use[j].delta_min;",
"    mean+=a-ff.drift_min_day*(use[j].DD-d.DD)",
"  }",
"  return (mean/use.length+1440*use.length)%1440",
" };",
" for(let j=0;j<n;j++){",
"  const a=start+j,y=t+j*H;",
"  ctx.fillStyle='#304e61';ctx.textAlign='right';ctx.fillText(a<s.LD?'LD '+(a+1):'DD '+(a-s.LD+1),l-8,y+H*.58);",
"  for(let h=0;h<=1;h++){",
"   const day=a+h;if(day>=N)continue;",
"   const x=l+h*288*U,q=lengthL/5;",
"   ctx.fillStyle=day<s.LD?'#fff8de':'#f2f3f4';ctx.fillRect(x,y,q*U,H);",
"   ctx.fillStyle=day<s.LD?'#e2e6ea':'#d4dae1';ctx.fillRect(x+q*U,y,(288-q)*U,H);",
"   for(let k=0;k<288;k++){",
"    const u=day*288+k,val=b.counts[u],bar=H*.93*Math.min(val,cap())/cap();",
"    if(bad.has(u)){ctx.fillStyle='#f4a99b';ctx.fillRect(x+k*U,y,Math.max(1,U),H)}",
"    if(val>0){ctx.fillStyle='#183447';ctx.fillRect(x+k*U,y+H-bar,U+.09,bar)}",
"   }",
"   ctx.fillStyle='#c5d1d9';ctx.fillRect(x,y+H-.6,U*288,.6);",
"   if(!exportOnly&&day-s.LD+1===activeDay){",
"     ctx.strokeStyle='#438d86';ctx.lineWidth=1;ctx.strokeRect(x+.5,y+.5,288*U-1,H-1)",
"   }",
"   if(day>=s.LD){",
"    const d=dd[day-s.LD],pred=phasefit(d);",
"    points[h].push({x:d.minute===null?null:x+d.minute*U/5,y:y+.52*H,z:pred===null?null:x+pred*U/5,d})",
"   }",
"  }",
" }",
" ctx.fillStyle='#8c9daa';ctx.fillRect(l+288*U-.4,t,.8,n*H);",
" for(const pp of points){",
"  const path=(key,color,width,dash)=>{",
"    ctx.beginPath();ctx.lineWidth=width;ctx.strokeStyle=color;ctx.setLineDash(dash);",
"    for(let j=1;j<pp.length;j++){",
"      const p=pp[j-1],q=pp[j];",
"      if(p[key]===null||q[key]===null||q.d.delta_min===null||Math.abs(q[key]-p[key])>144*U)continue;",
"      ctx.moveTo(p[key],p.y);ctx.lineTo(q[key],q.y)",
"    }",
"    ctx.stroke();ctx.setLineDash([])",
"  };",
"  path('x','#c0253d',1.8,[]);if($('fit').checked)path('z','#007566',2,[4,3]);",
"  for(const p of pp)if(p.x!==null){",
"   if(p.d.action==='set'){",
"    ctx.save();ctx.translate(p.x,p.y);ctx.rotate(Math.PI/4);ctx.fillStyle='#0267ab';ctx.fillRect(-4,-4,8,8);ctx.strokeStyle='white';ctx.lineWidth=1;ctx.strokeRect(-4,-4,8,8);ctx.restore();continue",
"   }",
"   const ok=p.d.flag==='ok';ctx.beginPath();ctx.arc(p.x,p.y,ok?3.5:4.2,0,Math.PI*2);",
"   ctx.fillStyle=ok?'#c0253d':'white';ctx.fill();ctx.strokeStyle=ok?'white':'#bf6700';ctx.lineWidth=ok?1:2;ctx.stroke()",
"  }",
" }",
"}",
"$('plot').onmousemove=e=>{",
" const {l,t,U,H,start,n}=shape,x=Math.floor((e.offsetX-l)/U),y=Math.floor((e.offsetY-t)/H);",
" if(x<0||x>=576||y<0||y>=n)return;",
" const d=start+y+Math.floor(x/288);if(d>=N)return;",
" const u=d*288+x%288,v=data.bins[i].counts[u],m=x%288*5+on;",
" set('tip',(d<s.LD?'LD '+(d+1):'DD '+(d-s.LD+1))+'　'+tm(m)+'–'+tm(m+5)+'　'+(v===null?'缺测':(meanMode?num(v,3)+' 次/只':v+' 次'))+(data.bins[i].bad.includes(u)?'，记录异常，仅供复核':'')+(v>cap()?'，柱高按 '+cap()+' 显示':''))",
"};",
"$('plot').onmouseleave=()=>set('tip','左半为当天，右半为次日。点击 DD 区域选点，下方可查看当日曲线。');",
"$('scope').onchange=()=>regroup();$('group').onchange=channels;$('channel').onchange=show;$('method').onchange=show;",
"$('prev').onclick=()=>{$('channel').selectedIndex--;show()};$('next').onclick=()=>{$('channel').selectedIndex++;show()};",
"$('raw').onclick=()=>{$('scope').value=1;regroup()};$('fit').onchange=()=>draw();",
"$('dd').onclick=()=>{onlyDD=true;draw()};$('ld').onclick=()=>{onlyDD=false;draw()};",
"$('save').onclick=()=>{draw(true);const a=document.createElement('a');a.href=$('plot').toDataURL('image/png');a.download=ff.method+'_'+data.rows[i].file+(meanMode?'_Average_'+data.rows[i].scope+'_n'+data.rows[i].n:'_Ch'+pad(data.rows[i].channel))+'.png';a.click();draw()};",
"// 同一套峰候选来自 R。在原始日曲线的基础上依次追踪，再按有效连续段拟合。",
"const meta=JSON.parse(data.meta);",
"const diff24=v=>((v+720)%1440+1440)%1440-720;",
"const mid=k=>5*k+2;",
"const idx=(j,m,d)=>((j*M+m)*s.DD+d-1);",
"const autoAt=(j,m,d)=>data.days[idx(j,m,d)];",
"const identity=(j,m,d)=>j+'|'+m+'|'+d;",
"const startUTC=Date.parse(s.first_day.replace(' ','T')+':00Z');",
"const datetime=(d,min)=>min===null?null:new Date(startUTC+((s.LD+d-1)*1440+min)*60000).toISOString().slice(0,16).replace('T',' ');",
"const blocked=(j,d)=>['gap','zero'].includes(data.profiles[j][d-1].ac[0]);",
"function halfOf(g,k,sign){",
" const y=g.y;",
" if(k===null||!y.length||y[k]<=g.base[0]+1e-7)return null;",
" const v=(y[k]+g.base[0])/2;",
" for(let t=1;t<=72;t++){",
"  const p=(k+sign*t+288)%288;",
"  if(y[p]<=v)return mid(p)",
" }",
" return null",
"}",
"function estimate(rows,j){",
" let run=0,last=null,part=[],best=[];",
" const consider=()=>{if(part.length>best.length)best=part;part=[]};",
" for(const r of rows){",
"   r.used=false;r.delta_min=null;r.unwrapped_min=null;r.segment=null;r.split=false;",
"   if(r.flag==='ok'&&r.minute!==null){",
"    if(last){",
"      const step=diff24(r.minute-last.minute);",
"      if(Math.abs(step)>s.max_step_min){",
"        if(r.action==='set')r.split=true;",
"        else r.flag='jump'",
"      }else r.delta_min=step",
"    }",
"    if(r.flag==='ok'){",
"      if(r.delta_min===null){run++;r.unwrapped_min=r.minute}",
"      else r.unwrapped_min=last.unwrapped_min+r.delta_min;",
"      r.segment=run",
"    }",
"   }",
"   if(r.segment===null||r.delta_min===null)consider();",
"   last=r.segment!==null?r:null;",
"   if(last&&r.DD>=s.fit_from&&r.DD<=s.fit_to)part.push(r);",
"   r.changed=r.auto_minute!==r.minute||r.auto_flag!==r.flag;",
" }",
" consider();",
" const f={method:rows[0].method,state:'too_short',fit_days:'',drift_min_day:null,tau_h:null,RMSE_min:null,diff_min:null};",
" const n=best.length;",
" if(n<s.min_consecutive)return f;",
" const mean=fun=>best.reduce((a,b)=>a+fun(b),0)/n;",
" const x=mean(r=>r.DD),y=mean(r=>r.unwrapped_min);",
" const slope=mean(r=>(r.DD-x)*(r.unwrapped_min-y))/mean(r=>(r.DD-x)**2);",
" const rms=Math.sqrt(mean(r=>(r.unwrapped_min-y-slope*(r.DD-x))**2));",
" best.forEach(r=>r.used=true);",
" f.fit_days=best.map(r=>r.DD).join(',');f.drift_min_day=slope;f.tau_h=24+slope/60;f.RMSE_min=rms;",
" f.state=rms>60?'unstable':n===s.fit_to-s.fit_from+1?'complete':'partial';",
" const key=data.rows[j];",
" if(s.FT_from===s.fit_from&&s.FT_to===s.fit_to&&f.state==='complete'&&Number.isFinite(key.fourier_h)&&!key.boundary)f.diff_min=(f.tau_h-key.fourier_h)*60;",
" return f",
"}",
"function evaluate(j,locks){",
" const rows=data.methods.map(()=>[]);",
" let anchor=lengthL,fresh=true;",
" for(let d=1;d<=s.DD;d++){",
"  const pr=data.profiles[j][d-1],y=pr.y,base=pr.base[0],width=fresh?360:300;",
"  const ec=pr.peaks.filter(k=>Math.abs(diff24(mid(k)-anchor))<=width);",
"  const pos=data.methods.map((_,m)=>autoAt(j,m,d).minute);",
"  const flags=[pr.ac[0],'',pr.dom[0],'',''].map(x=>x||'ok');",
"  for(const m of [1,3,4])pos[m]=null;",
"  if(!ec.length)flags[1]='no_peak';",
"  else{",
"    const k=ec[0],alt=ec.find(t=>Math.abs(diff24(mid(t)-mid(k)))>=180);",
"    pos[1]=mid(k);",
"    if(alt!==undefined&&((y[alt]-base)/(y[k]-base))>=s.twin_ratio)flags[1]='twin';",
"    if(Math.abs(diff24(pos[1]-anchor))>=width-15)flags[1]='edge';",
"    pos[3]=halfOf(pr,k,-1);pos[4]=halfOf(pr,k,1)",
"  }",
"  for(const h of [3,4])flags[h]=ec.length&&pos[h]===null?'broad':flags[1];",
"  if(['sparse','gap','zero'].includes(flags[0]))flags.fill(flags[0]);",
"  if(flags[1]==='ok'&&!fresh&&Math.abs(diff24(pos[1]-anchor))>s.max_step_min)flags[1]=flags[3]=flags[4]='jump';",
"  const actions=data.methods.map((_,m)=>locks.get(identity(j,m,d)));",
"  for(const m of [1,0,2,3,4]){",
"    const e=actions[m];if(!e)continue;",
"    if(e.op==='missing'){",
"      for(const h of (m===1?[1,3,4]:[m])){pos[h]=null;flags[h]='omitted'}",
"    }else{",
"      pos[m]=e.minute;flags[m]='ok';",
"      if(m===1)for(const h of [3,4]){",
"        pos[h]=halfOf(pr,Math.floor(e.minute/5),h===3?-1:1);",
"        flags[h]=pos[h]===null?'broad':'ok'",
"      }",
"    }",
"  }",
"  rows.forEach((rr,m)=>{",
"    const a=autoAt(j,m,d);",
"    rr.push({...a,anchor,width,minute:pos[m],time:datetime(d,pos[m]),flag:flags[m],action:actions[m]?.op||'',note:actions[m]?.note||'',auto_minute:a.minute,auto_flag:a.flag})",
"  });",
"  fresh=flags[1]!=='ok';",
"  if(!fresh)anchor=pos[1]",
" }",
" return rows.map(rr=>({rows:rr,fit:estimate(rr,j)}))",
"}",
"function readEvents(list){",
" if(!Array.isArray(list))throw Error('记录格式不符。');",
" const map=new Map();",
" for(const e of list){",
"   const j=data.rows.findIndex(r=>r.file===e.file&&r.channel===e.channel),m=data.methods.indexOf(e.method);",
"   if(j<0||m<0||!Number.isInteger(e.day)||e.day<1||e.day>s.DD||!['set','missing','reset'].includes(e.op)||",
"     !Number.isInteger(e.minute)||(e.op==='set'?(e.minute<0||e.minute>=1440||blocked(j,e.day)):e.minute!==-1)||",
"     typeof e.at!=='string'||!/^\\d{4}-\\d\\d-\\d\\dT[\\d.:]+Z$/.test(e.at)||typeof e.note!=='string'||!validNote(e.note))",
"     throw Error('记录中存在不匹配的通道、时间或备注。');",
"   const k=identity(j,m,e.day);",
"   if(e.op==='reset')map.delete(k);else map.set(k,e)",
" }",
" return map",
"}",
"function validNote(n){return n.trim().length>0&&n.length<=180&&!/^[=+@-]|[\\u0000-\\u001f]/.test(n.trim())&&!/[\\u0000-\\u001f]/.test(n)}",
"let events=data.events.slice(),locks=readEvents(events),dirty=false,undos=[],redos=[];",
"",
"let activeDay=1,pending=null,focusKey='',zoomShape;",
"const labelTime=min=>min===null?'—':tm(min+on);",
"const findRow=e=>data.rows.findIndex(r=>r.file===e.file&&r.channel===e.channel);",
"const locate=e=>identity(findRow(e),data.methods.indexOf(e.method),e.day);",
"function message(value,bad=false){set('msg',value);$('msg').classList.toggle('bad',bad)}",
"function sync(){",
" set('dirty',dirty?'尚未下载':'');",
" set('count',locks.size+' 处标记');",
" $('undo').disabled=!undos.length;$('redo').disabled=!redos.length;",
" set('auditTitle','复核历史 · '+events.length+' 条操作');",
" $('history').replaceChildren();",
" for(const ev of events.slice().reverse()){",
"  const tr=document.createElement('tr');",
"  const vals=[data.rows[findRow(ev)].group+' / '+subject(data.rows[findRow(ev)]),data.labels[data.methods.indexOf(ev.method)],'DD '+ev.day,",
"    {set:'锁定',missing:'缺失',reset:'恢复自动'}[ev.op],ev.op==='set'?labelTime(ev.minute):'—',ev.note,new Date(ev.at).toLocaleString()];",
"  for(const v of vals){const td=document.createElement('td');td.textContent=v;tr.append(td)}",
"  $('history').append(tr)",
" }",
"}",
"function pick(d,value=undefined,clear=true){",
" activeDay=d;",
" const r=dd[d-1],pr=data.profiles[i][d-1],off=blocked(i,d);",
" for(const tr of $('body').children)tr.classList.toggle('chosen',+tr.dataset.day===d);",
" const selected=$('body').children[d-1],box=$('daytable');",
" const y=selected.getBoundingClientRect().top-box.getBoundingClientRect().top;",
" if(y<30||y+selected.offsetHeight>box.clientHeight)box.scrollTop+=y-box.clientHeight/2;",
" set('editTitle','DD '+d+' · '+data.labels[ms]);",
" set('zoomTitle','DD '+d+'　单日活动');",
" if(clear)$('why').value='';",
" $('candidates').replaceChildren();",
" const choices=new Set();",
" function choice(text,p){",
"  if(p===null||choices.has(p)||off)return;",
"  choices.add(p);",
"  const b=document.createElement('button');b.textContent=text+' '+labelTime(p);b.onclick=()=>propose(p);$('candidates').append(b)",
" }",
" choice('原自动',r.auto_minute);",
" if(r.action!=='missing')choice('当前',r.minute);",
" const cands=pr.peaks.filter(k=>ms!==1||Math.abs(diff24(mid(k)-r.anchor))<=r.width);",
" if(ms!==0)for(const k of cands){",
"   if(choices.size>=4)break;",
"   const p=ms===3?halfOf(pr,k,-1):ms===4?halfOf(pr,k,1):mid(k);",
"   if(p!==null&&![...choices].some(v=>Math.abs(diff24(v-p))<30))choice('候选',p)",
" }",
" for(const name of ['time','minus','plus','lock'])$(name).disabled=off;",
" $('skip').disabled=off||r.action==='missing';$('reset').disabled=!r.action;",
" $('why').disabled=off&&!r.action;",
" propose(off?null:value===undefined?r.minute:value);",
" if(off)message('该日'+labels[r.flag]+'，不能补画相位点。',true);",
" else if(r.action&&value===undefined)message((r.action==='missing'?'已排除。':'已锁定。')+'原因为“'+r.note+'”。'+(r.split?' 与前一点相差超过 4 小时，已另起一段。':''));",
" else if(!r.action&&value===undefined)message(ms===0?'重心由全天活动计算。改点后会单独标为人工位置。':'点图或候选时间预选，再按“锁定位置”应用。');",
" draw()",
"}",
"function propose(p){",
" pending=p;",
" if(p===null){$('time').value='';set('editDate',datetime(activeDay,0).slice(0,10)+' 起')}",
" else{",
"   $('time').value=labelTime(p);set('editDate',datetime(activeDay,p));",
"   const r=dd[activeDay-1];",
"   message(p===r.minute?'已选中当前时刻。':'预选 '+labelTime(p)+'，点击“锁定位置”后生效。');",
" }",
" paintZoom()",
"}",
"function paintZoom(){",
" if(!dd||$('view').hidden)return;",
" const cv=$('zoom'),c=cv.getContext('2d'),w=Math.max(540,Math.floor(cv.getBoundingClientRect().width));",
" const H=159,l=38,r=22,t=15,h=113,u=(w-l-r)/288;",
" zoomShape={l,u};",
" const b=data.bins[i],start=(s.LD+activeDay-1)*288,a=b.counts.slice(start,start+288),pr=data.profiles[i][activeDay-1];",
" const flags=new Set(b.bad),Y=v=>t+h-Math.min(v,cap())*h/cap();",
" cv.width=w*2;cv.height=H*2;cv.style.height=H+'px';c.scale(2,2);",
" c.fillStyle='#fff';c.fillRect(0,0,w,H);c.fillStyle='#f5f8fa';c.fillRect(l,t,288*u,h);",
" c.font='11px system-ui,sans-serif';c.textAlign='right';",
" for(const v of [0,cap()/2,cap()]){c.fillStyle='#536c7b';c.fillText(v,l-6,Y(v)+4);c.fillStyle='#d7e0e5';c.fillRect(l,Y(v),288*u,.8)}",
" for(let k=0;k<288;k++){",
"   if(flags.has(start+k)){c.fillStyle='#f4a99b';c.fillRect(l+k*u,t,Math.max(u,1),h)}",
"   if(a[k]>0){c.fillStyle='#90a7b6';c.fillRect(l+k*u,Y(a[k]),Math.max(.7,u-.22),Y(0)-Y(a[k]))}",
" }",
" c.textAlign='center';c.fillStyle='#536c7b';",
" for(let k=0;k<=288;k+=48)c.fillText(tm(on+5*k),l+k*u,Y(0)+19);",
" c.strokeStyle='#008170';c.lineWidth=2.3;c.beginPath();pr.y.forEach((v,k)=>{if(k===0)c.moveTo(l+u*(k+.5),Y(v));else c.lineTo(l+u*(k+.5),Y(v))});c.stroke();",
" function line(v,col,dashed){",
"   if(v===null)return;",
"   const x=l+(v+.5)/5*u;c.beginPath();c.setLineDash(dashed?[4,3]:[]);c.lineWidth=dashed?2:1.5;c.strokeStyle=col;c.moveTo(x,t-4);c.lineTo(x,t+h);c.stroke();c.setLineDash([])",
" }",
" const z=dd[activeDay-1];",
" if(z.auto_minute!==z.minute)line(z.auto_minute,'#a0a6aa',true);",
" line(z.minute,z.action==='set'?'#07649b':z.flag==='ok'?'#c0253d':'#bc6200',false);",
" if(pending!==z.minute)line(pending,'#1664a1',true);",
" const k=Math.floor(pending/5);",
" set('zoomText',pending===null?'在单日曲线上点选位置。':tm(on+k*5)+'–'+tm(on+k*5+5)+(meanMode?'　组平均 '+num(a[k],3)+' 次/只':'　原始 '+(a[k]??'缺测')+' 次')+(a[k]>cap()?'（图上限 '+cap()+'）':'')+'　平滑 '+num(pr.y[k],2)+' 次　·　时间可微调至分钟。')",
"}",
"function go(j,m,d){",
" const row=data.rows[j];",
" if(row.channel<0)$('scope').value=String(-row.channel);",
" else if(!allowedIndividual(row))$('scope').value='1';",
" modeSwitch(row.channel<0);",
" $('group').value=row.group;channels();$('channel').value=String(j);$('method').selectedIndex=m;show();pick(d)",
"}",
"function commit(op){",
" const z=dd[activeDay-1];",
" let note=$('why').value.trim();",
" if(op==='set'&&(blocked(i,activeDay)||pending===null)){message('请先选定一个有效时刻。',true);return}",
" if(op==='set'&&pending===z.minute&&!note)note='核对后确认当前位置';",
" if(op==='reset')note='恢复自动追踪';",
" if(!validNote(note)){message('请简述修改或排除的原因。备注请用文字开头。',true);$('why').focus();return}",
" const after={file:data.rows[i].file,channel:data.rows[i].channel,method:data.methods[ms],day:activeDay,op,minute:op==='set'?pending:-1,note,at:new Date().toISOString()};",
" const before=locks.get(locate(after))||{...after,op:'reset',minute:-1,note:'撤销本次标记'};",
" undos.push({before,after});redos=[];",
" add(after)",
"}",
"function add(e){",
" const next=events.concat(e);",
" locks=readEvents(next);events=next;dirty=true;",
" const j=findRow(e),m=data.methods.indexOf(e.method);",
" if(j===i&&m===ms&&!$('view').hidden){show();pick(e.day)}else go(j,m,e.day);",
" sync();set('notice','已重新计算。关闭前请保存记录。')",
"}",
"function undo(redo=false){",
" const action=(redo?redos:undos).pop();if(!action)return;",
" (redo?undos:redos).push(action);",
" const item=redo?action.after:action.before;",
" add({...item,at:new Date().toISOString(),note:((redo?'重做 · ':'撤销 · ')+item.note).slice(0,180)})",
"}",
"$('undo').onclick=()=>undo();$('redo').onclick=()=>undo(true);",
"$('lock').onclick=()=>commit('set');$('skip').onclick=()=>commit('missing');$('reset').onclick=()=>commit('reset');",
"$('time').onchange=()=>{",
" let v=$('time').value.trim().replace('：',':');",
" if(/^\\d{4}$/.test(v))v=v.slice(0,2)+':'+v.slice(2);",
" if(!/^([01]?\\d|2[0-3]):[0-5]\\d$/.test(v)){",
"   propose(null);message('请按 24 小时制输入，例如 20:15。',true);return",
" }",
" propose((mins(v.padStart(5,'0'))-on+1440)%1440)",
"};",
"$('minus').onclick=()=>propose(Math.max(0,(pending??1)-1));",
"$('plus').onclick=()=>propose(Math.min(1439,(pending??-1)+1));",
"$('plot').onclick=e=>{",
" const {l,t,U,H,start,n}=shape,x=(e.offsetX-l)/U,y=Math.floor((e.offsetY-t)/H),d=start+y+Math.floor(x/288)-s.LD+1;",
" if(x<0||x>=576||y<0||y>=n||d<=0||d>s.DD){set('notice','请点击有记录的 DD 区域。');return}",
" set('notice','');pick(d,mid(Math.floor(x%288)),d!==activeDay)",
"};",
"$('zoom').onclick=e=>{",
" const k=Math.floor((e.offsetX-zoomShape.l)/zoomShape.u);",
" if(k>=0&&k<288&&!blocked(i,activeDay))propose(mid(k))",
"};",
"$('find').onclick=()=>{",
" if($('view').hidden)return;",
" const group=$('group').value,ids=data.rows.map((r,j)=>r.group===group&&allowed(r)?j:-1).filter(j=>j>=0);",
" let pos=ids.indexOf(i)*s.DD+activeDay-1,cache=new Map();",
" for(let n=1;n<=ids.length*s.DD;n++){",
"   const ix=(pos+n)%(ids.length*s.DD),j=ids[Math.floor(ix/s.DD)],d=ix%s.DD+1;",
"   if(!cache.has(j))cache.set(j,evaluate(j,locks)[ms].rows);",
"   const r=cache.get(j)[d-1];",
"   if(!r.action&&!blocked(j,d)&&r.flag!=='omitted'&&(r.flag!=='ok'||r.multi_peak)){",
"     go(j,ms,d);set('notice','已定位本组下一处待复核记录。');return",
"   }",
" }",
" set('notice','本组当前指标没有待复核候选。')",
"};",
"function download(name,content,type){",
" const link=document.createElement('a'),url=URL.createObjectURL(new Blob([content],{type}));",
" link.href=url;link.download=name;link.click();setTimeout(()=>URL.revokeObjectURL(url),60000)",
"}",
"function snapshot(){",
" return {meta,events,mean_cap:+$('limit').value,source:meanMode?+$('scope').value:s.source,mode:meanMode?'average':'individual',method:$('method').value,display:onlyDD?2:1,font:s.font}",
"}",
"$('export').onclick=()=>{",
" download('DD_review.json',JSON.stringify(snapshot(),null,2),'application/json;charset=utf-8');",
" dirty=false;sync();set('notice','已请求下载。请确认保存的 JSON，之后可用它继续复核或重新出图。')",
"};",
"function restore(r){",
" if(r.meta?.format==='DAM-DD-02'&&Array.isArray(r.events)&&r.events.every(e=>e.channel>0))r.meta.format='DAM-DD-03';",
" if(!r.meta||JSON.stringify(r.meta)!==JSON.stringify(meta))throw Error('数据、名单或拟合条件不一致，原记录已保留。');",
" const next=readEvents(r.events);",
" if(![...$('scope').options].some(x=>+x.value===r.source)||!data.methods.includes(r.method)||![1,2].includes(r.display))throw Error('显示设置不匹配。');",
" if(dirty&&!confirm('载入会替换尚未下载的修改。要继续吗？'))return;",
" locks=next;events=r.events;dirty=false;undos=[];redos=[];onlyDD=r.display===2;",
" if([...$('limit').options].some(x=>+x.value===r.mean_cap))$('limit').value=String(r.mean_cap);",
" $('method').value=r.method;$('scope').value=String(r.source);sync();modeSwitch(r.mode==='average');",
" const ev=events.slice().reverse().find(e=>allowed(data.rows[findRow(e)])&&e.method===r.method);",
" if(ev)go(findRow(ev),data.methods.indexOf(ev.method),ev.day);",
" set('notice','已载入 '+events.length+' 条操作。')",
"}",
"$('load').onclick=()=>$('file').click();",
"$('file').onchange=async e=>{",
" const f=e.target.files[0];if(!f)return;",
" try{restore(JSON.parse(await f.text()))}catch(err){set('notice',err.message)}",
" e.target.value=''",
"};",
"$('csv').onclick=()=>{",
" const out=[],cols=['file','group','channel','selected','method','DD','auto_time','current_time','delta_min','auto_flag','flag','origin','used','auto_tau_h','tau_h','fit_days','note'];",
" if(meanMode)cols.splice(2,2,'scope','n','members');",
" out.push(cols.join(','));",
" const quote=v=>'\"'+(typeof v==='boolean'?(v?'TRUE':'FALSE'):String(v??'')).replaceAll('\"','\"\"')+'\"';",
" data.rows.forEach((r,j)=>evaluate(j,locks).forEach(({rows,fit},m)=>{",
"  if(meanMode?!allowed(r):r.channel<0)return;",
"  for(const z of rows){",
"   const origin=z.action==='set'?'manual':z.action==='missing'?'missing':z.changed?'retracked':'auto';",
"   out.push([r.file,r.group,...(meanMode?[r.scope,r.n,r.members]:[r.channel,r.selected]),z.method,z.DD,datetime(z.DD,z.auto_minute),z.time,z.delta_min,z.auto_flag,z.flag,origin,z.used,data.fit[j*M+m].tau_h,fit.tau_h,fit.fit_days,z.note].map(quote).join(','))",
"  }",
" }));",
" download(meanMode?'DD_average_'+['','Raw','Manual','Fourier'][+$('scope').value]+'.csv':'DD_reviewed.csv','\\ufeff'+out.join('\\r\\n'),'text/csv;charset=utf-8')",
"};",
"window.addEventListener('beforeunload',e=>{if(dirty){e.preventDefault();e.returnValue=''}});",
"window.onresize=()=>{draw();paintZoom()};",
"sync();regroup(true)",
"",
"</script></body></html>"),collapse="\n")
  keep <- c("method","DD","minute","delta_min","flag","used","R","multi_peak","time")
  model <- list(meta=jsonlite::unbox(as.character(jsonlite::toJSON(meta,auto_unbox=TRUE,na="null"))),
     events=events,profiles=profiles,settings=settings,methods=methods_dd,labels=names_dd,rows=key,
     bins=bins,days=days[keep],fit=fit[c("method","state","fit_days","drift_min_day","tau_h","RMSE_min","diff_min")])
  js <- as.character(jsonlite::toJSON(model,digits=NA,auto_unbox=FALSE,na="null",dataframe="rows"))
  js <- gsub("<","\\u003c",js,fixed=TRUE)
  parts <- strsplit(html,"@@DATA@@",fixed=TRUE)[[1]]
  writeLines(enc2utf8(paste0(parts[1],js,parts[2])),file.path(folder,"Review.html"),useBytes=TRUE)
}
# 与 Wplot 一致，每行是当日和次日。跨日界时断开线段，避免画出 24 小时的跳跃。
plots <- function(key,bins,days,s,folder,mean_mode=FALSE){
  height_cap <- if(mean_mode)s$mean_cap else 50
  light <- ((ct_clock(s$off)-ct_clock(s$on))%%1440)/60
  nd <- s$LD+s$DD
  idx <- if(s$display==1)seq_len(nd) else s$LD+seq_len(s$DD)
  n <- length(idx)
  blocks <- rbind(data.frame(x=0,y=n:1,id=idx),data.frame(x=24,y=n:1,id=idx+1))
  blocks <- blocks[blocks$id<=nd,]
  ld <- blocks$id<=s$LD
  bg <- rbind(transform(blocks,end=x+light,col=ifelse(ld,"#FFF8DE","#F2F3F4")),
      transform(blocks,end=x+24,x=x+light,col=ifelse(ld,"#E2E6EA","#D4DAE1")))
  m <- rep(seq_len(288),nrow(blocks))
  row <- rep(seq_len(nrow(blocks)),each=288)
  at <- (blocks$id[row]-1)*288+m
  h <- data.frame(x=blocks$x[row]+(m-1)/12,y=blocks$y[row]-1)
  data <- days[days$method==s$method,]
  ddrow <- blocks[blocks$id>s$LD,]
  out <- file.path(folder,"Figures")
  dir.create(out,showWarnings=FALSE)
  keys <- which(key$selected)
  for(f in if(mean_mode)"AverageWplot" else unique(key$file[keys])){
    sub <- if(mean_mode)keys else keys[key$file[keys]==f]
    cat("绘制合图 ",f,"\n",sep="")
    point <- bars <- list()
    for(k in sub){
      label <- if(mean_mode)sprintf("%s  (n = %d)",key$group[k],key$n[k]) else sprintf("Ch %02d",key$channel[k])
      y <- bins[[k]]$counts[at]
      bad <- (at-1)%in%bins[[k]]$bad
      pick <- bad | (!is.na(y)&y>0)
      bb <- h[pick,,drop=FALSE]
      bb$tag <- rep(label,nrow(bb))
      bb$value <- y[pick]
      bb$bad <- bad[pick]
      bars[[length(bars)+1L]] <- bb
      a <- data[(k-1)*s$DD+seq_len(s$DD),]
      r <- a[ddrow$id-s$LD,]
      pt <- data.frame(tag=label,x=ddrow$x+r$minute/60,y=ddrow$y-.44,
        good=r$flag=="ok",manual=r$action=="set",connect=!is.na(r$delta_min),part=ddrow$x)
      pt$last <- c(NA,head(pt$x,-1))
      pt$connect <- pt$connect & pt$part==c(NA,head(pt$part,-1)) & abs(pt$x-pt$last)<12
      point[[length(point)+1L]] <- pt
    }
    b <- do.call(rbind,bars)
    a <- do.call(rbind,point)
    a$tag <- factor(a$tag,levels=unique(a$tag))
    seg <- a[which(a$connect),]
    manual <- a[a$manual & is.finite(a$x),]
    good <- a[a$good & !a$manual & is.finite(a$x),]
    warn <- a[!a$good & is.finite(a$x),]
    high <- b[!is.na(b$value)&b$value>0,]
    cols <- min(if(mean_mode)3L else 4L,length(sub))
    rows <- ceiling(length(sub)/cols)
    p <- ggplot2::ggplot(a)+
      ggplot2::geom_rect(data=bg,ggplot2::aes(xmin=x,xmax=end,ymin=y-1,ymax=y,fill=col),colour=NA)+
      ggplot2::scale_fill_identity()+
      ggplot2::geom_rect(data=b[b$bad,,drop=FALSE],ggplot2::aes(xmin=x,xmax=x+1/12,ymin=y,ymax=y+1),fill="#F5A898")+
      ggplot2::geom_hline(yintercept=0:n,colour="#C8D1DB",linewidth=.16)+
      ggplot2::geom_vline(xintercept=24,colour="#8899A5",linewidth=.22)+
      ggplot2::geom_rect(data=high,ggplot2::aes(xmin=x,xmax=x+1/12,ymin=y,ymax=y+.92*pmin(value,height_cap)/height_cap),fill="#183447",colour=NA)+
      ggplot2::geom_segment(data=seg,ggplot2::aes(x=last,xend=x,y=y+1,yend=y),colour="#BC243B",linewidth=.38)+
      ggplot2::geom_point(data=good,ggplot2::aes(x=x,y=y),shape=21,size=1.27,stroke=.23,colour="white",fill="#C3263E")+
      ggplot2::geom_point(data=manual,ggplot2::aes(x=x,y=y),shape=23,size=1.8,stroke=.28,colour="white",fill="#07649B")+
      ggplot2::geom_point(data=warn,ggplot2::aes(x=x,y=y),shape=21,size=1.37,stroke=.52,colour="#C36B00",fill="white")+
      ggplot2::facet_wrap(~tag,ncol=cols,drop=FALSE)+
      ggplot2::scale_y_continuous(breaks=rev(seq_len(n))-.5,labels=labels_day(idx,s$LD),expand=c(0,0),limits=c(0,n))+
      ggplot2::scale_x_continuous(breaks=seq(0,48,by=12),limits=c(0,48),expand=c(0,0),
         sec.axis=ggplot2::dup_axis(breaks=c(0,12,24,36),labels=clock(ct_clock(s$on)+c(0,720,1440,2160)),name=NULL))+
      ggplot2::labs(x="Time (h)",y=paste0(if(mean_mode)"Mean activity" else "Activity"," (counts / 5 min), 0-",height_cap))+
      ggplot2::theme_classic(base_size=s$font)+
      ggplot2::theme(axis.line=ggplot2::element_blank(),axis.ticks=ggplot2::element_blank(),
        axis.text=ggplot2::element_text(colour="#233F51",size=s$font*.78),
        strip.background=ggplot2::element_blank(),strip.text=ggplot2::element_text(face="bold",colour="#183447"),
        plot.margin=ggplot2::margin(9,19,9,12),panel.spacing=grid::unit(3,"mm"))
    name <- if(mean_mode)file.path(out,paste("AverageWplot",scope_names[s$source],s$method,sep="_")) else file.path(out,paste0(s$method,"_",tools::file_path_sans_ext(f)))
    width <- 1.4+cols*3.7*s$font/11
    height <- 1.3+rows*(.48+max(3,n)*.165)*s$font/11
    if(mean_mode){
      width <- 1.1+cols*5.1*s$font/11
      height <- 1.0+rows*(.68+max(4,n)*.28)*s$font/11
    }
    if(mean_mode && capabilities("cairo")){
      ggplot2::ggsave(paste0(name,".pdf"),p,width=width,height=height,units="in",limitsize=FALSE,device=grDevices::cairo_pdf)
    } else ggplot2::ggsave(paste0(name,".pdf"),p,width=width,height=height,units="in",limitsize=FALSE,device=grDevices::pdf,useDingbats=FALSE)
    ggplot2::ggsave(paste0(name,".png"),p,width=width,height=height,units="in",dpi=min(300,floor(10500/max(width,height))),limitsize=FALSE,bg="white")
  }
}

ids <- function(x) if(x=="0") integer() else ct_delete(x)
# 只有 Fourier 伴随表的组别、编号、人工名单、门槛及是否达标都匹配时才比较。
read_side <- function(path,key,th){
  f <- file.path(dirname(path),"Individuals.csv")
  if(!file.exists(f)){
    cat("未找到同目录的 Fourier Individuals.csv。沿用达标名单，Fourier 数值留空。\n")
    return(key)
  }
  z <- utils::read.csv(f,fileEncoding="UTF-8-BOM",colClasses=c(file="character",group="character"),na.strings=c("","NA"))
  need <- c("file","group","channel","manual_keep","valid","threshold","selected","strength","peak_h","period_h","section","boundary")
  fail <- function()ct_stop("同目录 Individuals.csv 与名单不符。请使用同一次 Fourier 的原始输出。")
  if(!all(need%in%names(z))||nrow(z)!=nrow(key)||!all(z$section %in% "DD"))fail()
  ix <- match(paste(key$file,key$channel),paste(z$file,z$channel))
  if(anyNA(ix)||anyDuplicated(ix))fail()
  z <- z[ix,]
  if(!isTRUE(all(z$group==key$group & z$threshold==th & z$manual_keep==key$manual_keep &
      z$selected==key$fourier_keep & z$selected==(z$manual_keep & z$valid & is.finite(z$strength) & z$strength>=th))))fail()
  if(!isTRUE(all(!z$selected | (is.finite(z$period_h) & z$period_h==z$peak_h))))fail()
  key$strength <- z$strength
  key$fourier_h <- z$period_h
  key$boundary <- ifelse(is.na(z$boundary),"",as.character(z$boundary))
  key
}
function(path=NULL,config=NULL){
  ui <- is.null(config) && interactive()
  if(is.null(config))config <- list()
  opts <- c("base","ld","on","off","from","to","source","method","display","font","mean_cap","width_min","groups","exclude","out","plot")
  if(length(config)&& (is.null(names(config))||!all(names(config)%in%opts)))ct_stop("请核对 config 参数。")
  ask <- function(key,title,def,values=NULL,lo=NULL,hi=NULL){
    repeat{
      x <- config[[key]]
      if(is.null(x))x <- if(ui)trimws(readline(sprintf("%s [%s] > ",title,def))) else def
      if(identical(x,""))x <- def
      if(ui && toupper(as.character(x))=="Q")ct_stop("已退出。")
      if(!is.null(lo))x <- suppressWarnings(as.numeric(x))
      if(length(x)==1 && !is.na(x) && (is.null(values)||x%in%values) &&
         (is.null(lo)||(is.finite(x)&&x==floor(x)&&x>=lo&&x<=hi)))return(x)
      if(!ui||!is.null(config[[key]]))ct_stop("参数无效，请核对 ",key)
      cat("请按提示重新输入。\n")
    }
  }
  required <- c("ggplot2","jsonlite","openxlsx","zip")
  lack <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
  if(length(lack)){
    if(ui && toupper(trimws(readline(paste0("缺少 ",paste(lack,collapse="、"),"。输入 Y 安装 > "))))=="Y")
      utils::install.packages(lack,repos="https://cloud.r-project.org")
    if(!all(vapply(lack,requireNamespace,logical(1),quietly=TRUE)))ct_stop("请先安装 ",paste(lack,collapse="、"))
  }
  if(utils::packageVersion("ggplot2")<"3.4.0")ct_stop("请先更新 ggplot2 至 3.4.0 或以上。")
  cat("\nDAM Auto  |  DD 逐日相位追踪 0.3\n选择 Fourier_selection.csv、Channel_selection.csv、Monitor TXT 或 DD_review.json。\n")
  if(is.null(path))path <- file.choose()
  path <- normalizePath(path,mustWork=TRUE,winslash="/")
  review <- NULL
  events <- blank_log()
  json_path <- NULL
  if(grepl("[.]json$",path,ignore.case=TRUE)){
    if(any(!names(config)%in%c("out","plot","base","font","mean_cap","method","display","source")))ct_stop("复核模式沿用原来的时间和筛选参数。")
    json_path <- path
    review <- read_review(path,ui,config$base)
    path <- review$base
    events <- review$events
    config <- utils::modifyList(review$config,config)
    cat("读取复核记录，沿用上次参数。独立生成新结果，原文件保留。\n")
  }
  updates <- current_edits(events)
  isFT <- tolower(basename(path))=="fourier_selection.csv"
  isQC <- tolower(basename(path))=="channel_selection.csv"
  if(isFT||isQC){
    a <- qc_selection(path)
    q <- if(isFT)check_selection(a$q) else a$q
    files <- a$path
    if(!all(c("on","off","ld")%in%names(q)))ct_stop("请重新导出通道名单。")
    if(!is.null(config$exclude)||!is.null(config$groups))ct_stop("已读取名单。如要改组名或通道，请选择原始 TXT。")
  } else {
    if(!grepl("[.]txt$",path,ignore.case=TRUE))ct_stop("请选择 TXT 或指定的名单 CSV。")
    files <- ct_batch(path)
    q <- data.frame(file=basename(files),group=tools::file_path_sans_ext(basename(files)),
      md5=unname(tools::md5sum(files)),exclude="0",on="08:00",off="20:00",ld=0)
    for(k in c("groups","exclude"))if(!is.null(config[[k]])&&length(config[[k]])!=nrow(q))ct_stop("每个文件需有一个 ",k," 参数。")
    for(i in seq_along(files)){
      cat(q$file[i],"\n")
      g <- if(!is.null(config$groups))as.character(config$groups[i]) else ask("group","组名",q$group[i])
      if(is.na(g)||!nzchar(g)||g%in%c("NA","NaN")||grepl("^[0-9]+([，, -]+[0-9]+)+$",g)||grepl("^[=+@-]|[[:cntrl:]]",g))ct_stop("请核对组名。")
      q$group[i] <- g
      e <- if(!is.null(config$exclude))as.character(config$exclude[i]) else ask("drop","排除的通道，例如 1,8 或 3-6，0 全保留","0")
      omit <- ids(e)
      if(anyNA(omit)||length(omit)>=32)ct_stop("请核对要排除的通道。")
      q$exclude[i] <- fmt_ids(omit)
    }
    if(anyDuplicated(q$group))ct_stop("组名重复，请为每台 Monitor 指定唯一组名。")
  }
  xx <- lapply(files,ct_read)
  on0 <- q$on[1]
  off0 <- q$off[1]
  if(!isFT){
    on0 <- ask("on","原 LD 开灯时间，纯 DD 用每日参考起点",on0)
    off0 <- ask("off","原 LD 关灯时间，纯 DD 用晚峰参考时刻",off0)
  }
  on <- ct_clock(on0)
  off <- (ct_clock(off0)-on)%%1440
  if(!off)ct_stop("两个参考时间不能相同。")
  starts <- vapply(xx,function(a)a$t[1]+(on-a$t[1])%%1440,numeric(1))
  if(length(unique(starts))!=1L)ct_stop("各文件对齐后的起点不同，请检查是否为同一批。")
  start <- starts[1]
  nd <- floor((min(vapply(xx,function(a)max(a$t),numeric(1)))-start+1)/1440)
  if(nd<1)ct_stop("没有完整的 24 小时记录。")
  cat("共同完整记录 ",ct_fmt(start)," 至 ",ct_fmt(start+nd*1440-1),"，共 ",nd," 天。\n",sep="")
  if(isFT){
    ld <- q$ld[1]
    if(ld+q$dd_to[1]>nd || q$batch_start[1]!=ct_fmt(start) ||
       q$start[1]!=ct_fmt(start+(ld+q$dd_from[1]-1)*1440) ||
       q$end_inclusive[1]!=ct_fmt(start+(ld+q$dd_to[1]-1)*1440+1439))ct_stop("Fourier 时段与 TXT 对齐失败。")
    if(!is.null(config$ld)||!is.null(config$on)||!is.null(config$off))ct_stop("已按 Fourier 名单锁定 LD 天数和原开关灯时间。")
    cat(sprintf("沿用 %s / %s，LD %d 天。Fourier 取 DD %d–%d，门槛 ≥ %g。\n",on0,off0,ld,q$dd_from[1],q$dd_to[1],q$threshold[1]))
  } else {
    ld <- ask("ld","前几天是 LD，纯 DD 输入 0",as.integer(q$ld[1]),lo=0,hi=nd-1)
  }
  ndd <- nd-ld
  cat("DD 共 ",ndd," 天。只在 DD 追踪，第一天也保留候选。\n",sep="")
  from <- ask("from","拟合从第几天 DD 开始",if(isFT)q$dd_from[1] else if(ndd>=5)2 else 1,lo=1,hi=ndd)
  to <- ask("to","拟合到第几天 DD",if(isFT)max(from,q$dd_to[1]) else ndd,lo=from,hi=ndd)
  key <- do.call(rbind,lapply(seq_along(files),function(i){
    data.frame(file=q$file[i],group=q$group[i],channel=1:32,
      manual_keep=!(1:32%in%ids(q$exclude[i])),fourier_keep=if(isFT)1:32%in%ids(q$fourier_keep[i]) else NA,
      strength=NA_real_,fourier_h=NA_real_,boundary="")
  }))
  if(isFT)key <- read_side(path,key,q$threshold[1])
  source <- ask("source",paste0("组平均、通道合图和汇总  1 原始 32  2 人工保留",if(isFT)"  3 人工保留且 Fourier 达标" else ""),if(isFT)3 else 2,lo=1,hi=if(isFT)3 else 2)
  key$selected <- switch(as.integer(source),TRUE,key$manual_keep,key$fourier_keep)
  cat("当前合图与汇总纳入的通道数（切换查看范围不改变逐只计算）\n")
  for(g in q$group)cat("  ",g,"  ",sum(key$selected & key$group==g)," / 32\n",sep="")
  cat("五项都计算。选择合图红线，网页里可随时切换。\n")
  for(i in 1:5)cat(i,names_dd[i],"\n")
  method <- ask("method","红线指标",1,lo=1,hi=5)
  display <- ask("display","合图天数  1 全部 LD + DD  2 只显示 DD",1,lo=1,hi=2)
  font <- ask("font","合图基本字号 8–18",11,lo=8,hi=18)
  w <- ask("width_min","局部回归半窗，单位为分钟，30–240，5 的倍数。重心不使用平滑",90,lo=30,hi=240)
  if(w%%5)ct_stop("半窗必须是 5 分钟的倍数。")
  cap <- if(is.null(config$mean_cap))30 else config$mean_cap
  if(!safe_num(cap,5,50)||length(cap)!=1||!cap%in%c(5,10,15,20,25,30,40,50))ct_stop("组平均图上限无效。")
  meta <- review_meta(path,q,ld,on,off,from,to,w,ndd,start)
  if(!is.null(review)){
    m <- review$meta
    if(!setequal(names(m),names(meta))||!isTRUE(all.equal(m[names(meta)],meta,check.attributes=FALSE)))
      ct_stop("原始数据、通道名单或分析参数不一致，未应用修改。")
    cat("已核对原始数据，共 ",nrow(events)," 条操作，当前保留 ",nrow(updates)," 处人工标记。\n",sep="")
  }
  limits <- list(rho=.15,twin=.8,jump=240,minimum=4L)
  if(to-from+1<limits$minimum)cat("所选天数不足 4 天，保留相位点，不估算周期。\n")
  if(!any(key$selected))cat("没有通道通过本次筛选。汇总保留 0，网页可切换至原始通道。\n")
  kw <- localkernel(w/5)
  do_plot <- if(is.null(config$plot))TRUE else isTRUE(config$plot)
  folder <- if(!is.null(config$out))config$out else if(is.null(review))file.path(dirname(files[1]),format(Sys.time(),"DD_phase_%Y%m%d_%H%M%S")) else file.path(review$parent,format(Sys.time(),"DD_reviewed_%Y%m%d_%H%M%S"))
  if(file.exists(folder))ct_stop("目标目录已存在，请使用新目录，原结果会保留。")
  if(!dir.create(folder,recursive=TRUE))ct_stop("无法新建结果目录。")
  folder <- normalizePath(folder,winslash="/")
  legacy <- file.path(folder,"Legacy")
  dir.create(legacy)
  if(!is.null(json_path)&&!file.copy(json_path,file.path(legacy,"DD_review.json")))ct_stop("无法备份复核记录。")
  if(!all(file.copy(files,legacy)))ct_stop("原始 TXT 备份失败。")
  if((isQC || isFT) && !file.copy(path,legacy))ct_stop("无法备份筛选名单。")
  if(isFT&&file.exists(file.path(dirname(path),"Individuals.csv")) && !file.copy(file.path(dirname(path),"Individuals.csv"),legacy))ct_stop("无法备份 Fourier 明细。")
  if(!all(tolower(unname(tools::md5sum(file.path(legacy,basename(files)))))==tolower(q$md5)))ct_stop("原始文件校验失败。")
  sets <- average_sets(key,source,isFT)
  mk <- average_key(sets)
  nind <- nrow(key)
  both <- rbind(key,mk)
  if(nrow(events)&&!all(paste(events$file,events$channel)%in%paste(both$file,both$channel)))
    ct_stop("复核记录包含本次数据中不存在的通道或组平均名单。")
  cat("组平均按同一时刻的活动计数计算，再定位 DD 红线。只剩 1 只时显示单只，无入选个体时不估计。\n")
  t <- start+seq_len(1440*nd)-1
  daily <- fits <- bins <- profiles <- autos <- auto_fits <- list()
  for(i in seq_along(xx)){
    cat("计算 ",q$file[i],"\n",sep="")
    a <- xx[[i]]
    idx <- match(t,a$t)
    x <- a$x[idx,,drop=FALSE]
    raw <- a$original[idx,,drop=FALSE]
    unit <- matrix(colSums(matrix(raw,5)),ncol=32)
    issues <- colSums(matrix(!is.finite(x[,1]),5))>0
    for(k in which(both$file==q$file[i])){
      j <- both$channel[k]
      if(j>0){
        series <- x[,j]
        heights <- unit[,j]
      } else {
        # 用同一批个体覆盖全部日期。保留浮点数，先平均活动再计算相位。
        ix <- match(paste(q$file[i],scope_names[-j]),paste(sets$file,sets$scope))
        members <- as.integer(strsplit(sets$members[ix],",",fixed=TRUE)[[1]])
        series <- rowMeans(x[,members,drop=FALSE])
        heights <- rowMeans(unit[,members,drop=FALSE])
      }
      mat <- matrix(series[ld*1440+seq_len(1440*ndd)],1440)
      auto <- track(mat,off,from,to,kw,limits)
      profiles[[k]] <- auto$profile
      change <- updates[updates$file==q$file[i] & updates$channel==j,,drop=FALSE]
      s <- if(nrow(change))track(mat,off,from,to,kw,limits,change) else auto
      autos[[k]] <- auto$days
      auto_fits[[k]] <- auto$fit
      d <- s$days
      d$time <- ct_fmt(start+(ld+d$DD-1)*1440+d$minute)
      d$multi_peak <- !is.na(d$second)&d$second>=limits$twin
      row <- both[rep(k,nrow(d)),c("file","group","channel","selected")]
      daily[[k]] <- cbind(row,d[,c("method","DD","time","minute","delta_min","flag","used","unwrapped_min","segment","R","multi_peak","second","second_E","anchor","total","missing","action","note")])
      fits[[k]] <- cbind(both[rep(k,5),],s$fit)
      bins[[k]] <- list(counts=as.numeric(heights),bad=which(issues)-1L)
    }
  }
  days <- do.call(rbind,daily)
  fit <- do.call(rbind,fits)
  ad <- do.call(rbind,autos)
  af <- do.call(rbind,auto_fits)
  days$auto_minute <- ad$minute
  days$auto_time <- ct_fmt(start+(ld+ad$DD-1)*1440+ad$minute)
  days$auto_flag <- ad$flag
  days$auto_delta_min <- ad$delta_min
  days$auto_used <- ad$used
  days$origin <- ifelse(days$action=="set","manual",ifelse(days$action=="missing","missing",
      ifelse(days$flag!=ad$flag | !((is.na(days$minute)&is.na(ad$minute)) | (!is.na(days$minute)&!is.na(ad$minute)&days$minute==ad$minute)), "retracked","auto")))
  fit$auto_tau_h <- af$tau_h
  fit$auto_drift_min_day <- af$drift_min_day
  fit$auto_state <- af$state
  fit$auto_fit_days <- af$fit_days
  fit$manual_n <- rowSums(matrix(days$action!="",ncol=ndd,byrow=TRUE))
  fit$retracked_n <- rowSums(matrix(days$origin=="retracked",ncol=ndd,byrow=TRUE))
  same <- isFT && from==q$dd_from[1] && to==q$dd_to[1]
  fit$comparable <- same & fit$state=="complete" & is.finite(fit$fourier_h) & fit$boundary==""
  fit$diff_min <- ifelse(fit$comparable,60*(fit$tau_h-fit$fourier_h),NA_real_)
  ia <- nind+seq_len(nrow(mk))
  mean_days <- days[days$channel<0,,drop=FALSE]
  mean_fits <- fit[fit$channel<0,,drop=FALSE]
  averages <- average_tables(mean_fits,mean_days,sets,mk,bins[ia],t,ld)
  days <- days[days$channel>0,,drop=FALSE]
  fit <- fit[fit$channel>0,,drop=FALSE]
  overview <- do.call(rbind,lapply(q$group,function(g)do.call(rbind,lapply(methods_dd,function(m){
    z <- fit[fit$group==g & fit$method==m & fit$selected,]
    data.frame(group=g,method=m,n=nrow(z),complete=sum(z$state=="complete"),partial=sum(z$state=="partial"),
      unstable=sum(z$state=="unstable"),too_short=sum(z$state=="too_short"),
      compared=sum(z$comparable),median_abs_diff_min=stats::median(abs(z$diff_min),na.rm=TRUE))
  }))))
  settings <- data.frame(first_day=ct_fmt(start),on=clock(on),off=clock(on+off),LD=ld,DD=ndd,fit_from=from,fit_to=to,
     source=source,method=methods_dd[method],display=display,font=font,half_window_min=w,
     FT_from=if(isFT)q$dd_from[1] else NA,FT_to=if(isFT)q$dd_to[1] else NA,
     FT_threshold=if(isFT)q$threshold[1] else NA,FT_endpoint=if(isFT&&!is.null(q$endpoint))q$endpoint[1] else NA,
     min_consecutive=limits$minimum,min_R=limits$rho,twin_ratio=limits$twin,max_step_min=limits$jump,
     plot_cap=50,mean_cap=cap,bin_min=5,version="0.3")
  tables <- list(Overview=overview,Fits=fit,Daily=days,Channels=key,Settings=settings,Input=q,Guide=guide())
  tables <- c(tables,averages)
  if(nrow(events)){
    tables$History <- audit_table(events)
    write_excel_csv(tables$History,file.path(folder,"History.csv"))
  }
  if(nrow(updates))tables$Manual <- audit_table(updates)
  for(id in c("Fits","Daily","Channels","Settings","Overview",names(averages)))write_excel_csv(tables[[id]],file.path(folder,paste0(id,".csv")))
  ad$time <- c(days$auto_time,mean_days$auto_time)
  ad$multi_peak <- c(days$multi_peak,mean_days$multi_peak)
  # HTML 共享定位和复核函数，个体统计只读取前 nind 条记录。
  both$scope <- c(rep("",nind),sets$scope[sets$n>0])
  both$n <- c(rep(1L,nind),sets$n[sets$n>0])
  both$members <- c(as.character(key$channel),sets$members[sets$n>0])
  original_ft <- rep(both$fourier_h,each=length(methods_dd))
  same_window <- same & af$state=="complete" & is.finite(original_ft) & rep(both$boundary=="",each=length(methods_dd))
  af$diff_min <- ifelse(same_window,60*(af$tau_h-original_ft),NA_real_)
  render_html(both,bins,ad,af,settings,folder,profiles,events,meta)
  book(tables,folder)
  if(do_plot&&any(key$selected)){
    plots(both[ia,],bins[ia],mean_days,settings,folder,mean_mode=TRUE)
    plots(key,bins,days,settings,folder)
  }
  cat("已保存到 ",folder,"\n先打开 Review.html 切换组平均和单通道。平均结果见 Average 系列表格。Excel 里查看逐日值和拟合天数。\n",sep="")
  invisible(list(folder=folder,overview=overview,fits=fit,daily=days,channels=key,settings=settings,averages=averages))
}

})
