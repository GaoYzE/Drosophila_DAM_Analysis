# ショウジョウバエの活動量測定（DAM）  |  チャンネルの確認 1.1  |  読み込み後に actgraph_auto() を実行。
# 新たに定義するのは actgraph_auto() のみ。
# 従来の actgraph() も引き続き使える。
# Monitor の TXT ファイルか、保存済みの Channel_selection.csv を選ぶ。
# 作図の参考資料　https://rethomics.github.io/ggetho.html および doi:10.1371/journal.pone.0209331
# 確認用の表と旧形式の図には全チャンネルを残し、除外の指定は別ファイルに保存する。
# 全て残す場合は 0、終了する場合は Q を入力。
actgraph_auto <- local({
ct_read <- function(path) {
  # 「23 Nov 26」のような英語の月名を含む日付を、OS の言語設定に依存せずに読み取る。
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
    if (!length(lines)) fail("ファイルが空です。")
    if (any(lengths(strsplit(lines, "\t", fixed = TRUE)) != 42L))
      fail("タブ区切りの42列のデータが必要です。先頭10列が記録情報、残り32列が各チャンネルのデータです。")
    d <- read.delim(text = lines, header = FALSE, quote = "", comment.char = "",
                    colClasses = "character", strip.white = TRUE, na.strings = c("", "NA"))
    # 第4列はモニターの動作状態を表す。
    # 正常に読み取れたことを示すのは 1 のみ（DAMSystem3 マニュアル、6～7ページ）。
    status <- d[[4]]
    status[is.na(status)] <- "(missing)"
    valid <- status=="1"
    if (anyNA(d[, 2:3]) || any(!tolower(d[[8]][valid]) %in% "ct"))
      fail("日付または時刻が抜けているか、有効な記録の中に活動量カウント（Ct）以外のデータがあります。")
    if (any(!grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:00$", d[[3]])))
      fail("時刻は 08:00:00 のように、秒を 00 にしてください。")
    dates <- parse_dates(d[[2]])
    if (anyNA(dates)) fail("日付の形式を認識できません。23 Nov 26 などの形式をお使いください。")
    # 時刻を分単位の整数で扱い、タイムゾーンや夏時間によるずれを防ぐ。
    mins <- as.numeric(dates) * 1440 + 60 * as.numeric(sub(":.*", "", d[[3]])) +
      as.numeric(sub("^[0-9]+:([0-9]+):00$", "\\1", d[[3]]))
    step <- diff(mins)
    if (any(step <= 0)) fail("時刻が重複しているか、順序が逆になっています。元の記録を確認してください。")
    if (!length(step) || !any(step==1)) fail("1分間隔で記録したデータをお使いください。")
    raw <- as.matrix(d[, 11:42])
    x <- matrix(suppressWarnings(as.numeric(raw)), ncol = 32L)
    invalid_count <- !is.finite(x) | x < 0 | x != floor(x)
    bad <- which(valid & invalid_count, arr.ind = TRUE)
    if (nrow(bad)) fail(sprintf("%d 件目の記録で、チャンネル %d のカウント値が欠けているか、無効な値になっています。自動で 0 に置き換えないため、元の記録を確認してください。",
                                bad[1, 1], bad[1, 2]))
    # 旧形式の出力にはモニターの状態にかかわらず元の計数値を使う。
    # 数値として読めない値や不正な値は欠測のままにする。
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
    ct_stop("08:00 のように24時間表記で入力してください。")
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
  if(!length(z)) ct_stop("Monitor ファイルが見つかりません。")
  if(any(!vapply(z,function(d) identical(d$t,z[[1]]$t),logical(1))))
    ct_stop("群によって記録の開始時刻または終了時刻が異なります。全群で同じ期間を選んでください。")
}
ct_days <- function(z,on) {
  ct_check(z)
  t <- z[[1]]$t
  first <- which(t%%1440==ct_clock(on))[1]
  if(is.na(first) || length(t)-first+1<1440) ct_stop("この開始時刻からでは24時間分のデータがそろいません。")
  days <- (length(t)-first+1L)%/%1440L
  i <- first-1L+seq_len(1440L*days)
  # 第10列から実験開始時の LD 日数を推定して初期値とする。実際の照明スケジュールを優先する。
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
     any(grepl("[/\\\\]",q$file))) stop("actgraph_auto() で選択内容を確定して保存した Channel_selection.csv を選んでください。",call.=FALSE)
  for(i in seq_len(nrow(q))) {
    s <- q$exclude[i]
    if(!grepl("^[0-9]+(,[0-9]+)*$",s))stop("保存したリストのチャンネル番号の書式を確認してください。",call.=FALSE)
    drop <- if(s=="0")integer() else as.integer(strsplit(s,",",fixed=TRUE)[[1]])
    if(any(!drop %in% 1:32)||anyDuplicated(drop)||length(drop)>=32L||q$n[i]!=as.character(32-length(drop)))
      stop("保存したリストの除外チャンネル数と個体数が一致しません。チャンネル番号を確認してください。",call.=FALSE)
  }
  here <- dirname(normalizePath(path,winslash="/"))
  for(root in unique(c(here,dirname(here)))) {
    paths <- file.path(root,q$file)
    if(all(file.exists(paths)) && identical(tolower(unname(tools::md5sum(paths))),tolower(q$md5))) {
      cat("元の TXT ファイルとの照合が完了しました。確認済みの期間 ",q$start[1]," ～ ",q$end_inclusive[1],"。解析期間を変更する場合は、チャンネルを再確認してください。\n",sep="")
      print(stats::setNames(q[c("file","group","exclude","n")],c("ファイル","群名","除外チャンネル","個体数")),row.names=FALSE)
      return(list(path=paths,q=q))
    }
  }
  stop("元の TXT ファイルが見つからないか、内容が変わっています。リストは対応する TXT ファイルと同じフォルダーか、その直下のフォルダーに置いてください。",call.=FALSE)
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
sum_bin <- function(x,b) {
  stopifnot(nrow(x)%%b==0)
  matrix(colSums(matrix(x,nrow=b)),nrow=nrow(x)%/%b)
}
review <- function(d,group,threshold) {
  # 異常な記録があれば、ゼロの連続はそこで途切れる。
  # 活動を最後に検出した時刻と、記録末尾の連続したゼロの開始時刻を示す。
  score <- function(i) {
    x <- d$x[,i]
    n <- sum(!is.na(x))
    r <- rle(!is.na(x) & x==0)
    longest <- max(0,r$lengths[r$values])
    tail0 <- if(tail(r$values,1)) tail(r$lengths,1) else 0L
    last <- tail(which(x>0),1)
    flag <- if(!n)"no_data" else if(!length(last)) {
      if(n==length(x)) "all_zero" else "zero_with_gaps"
    } else if(tail0>=60*threshold) "terminal_zero" else if(longest>=60*threshold) "long_zero" else ""
    data.frame(file=d$file,group=group,channel=i,first_minute=ct_fmt(d$t[1]),
      last_minute=ct_fmt(tail(d$t,1)),valid_min=n,missing_min=length(x)-n,
      total_counts=if(n)sum(x,na.rm=TRUE) else NA_real_,
      counts_per_valid_hour=if(n)60*sum(x,na.rm=TRUE)/n else NA_real_,
      last_activity=if(length(last))ct_fmt(d$t[last]) else "",
      terminal_zero_start=if(tail0)ct_fmt(d$t[length(x)-tail0+1L]) else "",
      terminal_zero_min=tail0,longest_zero_min=longest,flag=flag,stringsAsFactors=FALSE)
  }
  tab <- do.call(rbind,lapply(1:32,score))
  v <- tab$counts_per_valid_hour
  pos <- v[is.finite(v)&v>0]
  if(length(pos)>=8 && stats::IQR(pos)>0) {
    cut <- stats::quantile(pos,.75)+3*stats::IQR(pos)
    high <- which(v>cut)
    if(length(high))tab$flag[high] <- ifelse(tab$flag[high]=="","high_rate",paste0(tab$flag[high],"+high_rate"))
  }
  tab
}
old_graph <- function(d,dest) {
  stem <- tools::file_path_sans_ext(d$file)
  # 旧版では5行ごとに計数値を合計する。記録が抜けている場合は、その旨を記録し、架空の値で穴埋めしない。
  if(any(d$status=="gap")){
    writeLines("Missing timestamps. Original actgraph requires continuous minutes. See Status.csv.",
               file.path(dest,paste0(stem,"_gap.txt")))
    return(invisible(FALSE))
  }
  a <- sum_bin(d$original,5L)
  n <- nrow(a); days <- n%/%288L
  grDevices::pdf(file.path(dest,paste0(stem," acto.pdf")),width=8,height=11)
  on.exit(grDevices::dev.off())
  graphics::par(oma=c(0,0,3,0))
  graphics::par(mfcol=c(16,1))
  graphics::par(pin=c(3.5,.5))
  graphics::par(ps=9,las=1,tcl=.2)
  graphics::par(plt=c(.15,.95,.2,.95))
  for(j in 1:32) {
    graphics::plot(seq_len(n),a[,j],type="h",xlab="",ylab="",xaxt="n",ylim=c(0,50),las=1)
    graphics::axis(1,labels=FALSE,xaxp=c(0,288*days,4*days),tcl=-.2)
    graphics::axis(1,labels=FALSE,xaxp=c(0,288*days,days),tcl=-.4)
    graphics::mtext(text=j,side=2,line=3,las=1)
    graphics::mtext(text=sum(a[,j]),adj=1)
    if(j%%16L==0){
      graphics::mtext(text=stem,side=3,line=1,outer=TRUE,cex=1.5)
      graphics::mtext(text=paste("date:",d$date[1]),side=3,line=1,outer=TRUE,adj=.9)
    }
  }
  invisible(TRUE)
}
channel_plot <- function(a,ids,days,ld,light,b,pt,shade=TRUE,totals) {
  one <- length(ids)==1L
  h <- length(ids)
  dur <- 86400*length(days)
  # 表示上の棒の高さだけを制限する。
  # Total には、Channel_review.csv と同じく、有効な記録の計数値を全て合計した値を使う。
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
  # 全ての値がゼロまたは欠測で棒が表示されない場合も、右軸の位置がずれないように軸の範囲を保つ。
  p <- ggplot2::ggplot()+ggplot2::expand_limits(x=c(0,dur),y=c(0,h))
  if(shade)p <- p+ggplot2::geom_rect(data=phase,ggplot2::aes(xmin=left,xmax=right,fill=col),
       ymin=-Inf,ymax=Inf,colour=NA)+ggplot2::scale_fill_identity()
  p <- p+ggplot2::geom_vline(xintercept=day$left,colour="#B6C0C8",linewidth=.24)
  if(ld %in% days && ld<max(days))p <- p+ggplot2::geom_vline(xintercept=86400*sum(days<=ld),colour="#535F70",linewidth=.54)
  if(length(gap))p <- p+ggplot2::geom_vline(xintercept=gap,colour="#D95F40",linewidth=.38)
  if(!one) p <- p+ggplot2::geom_hline(yintercept=0:h,colour="#B3BFC8",linewidth=.24)
  if(nrow(r)){
    # ggetho は座標 (x, y) ごとに z を集計する。ここでは各座標に1区間分の合計値が1つずつ入る。
    # ページごとの最大値による正規化を行わず、全ての行で計数値の目盛りをそろえる。
    layer <- ggetho::stat_bar_tile_etho(geom="rect",data=r,method=sum,inherit.aes=FALSE,
       mapping=ggplot2::aes(x=sec,y=row,z=n,xmin=ggplot2::after_stat(x-30*b),
         xmax=ggplot2::after_stat(x+30*b),ymin=ggplot2::after_stat(y-1),
         ymax=ggplot2::after_stat(y-1+pmin(value,cap)*track/cap)),fill="#113F56",colour=NA)
    # 統計処理で z は既に value に集約されているため、ggplot2 に z を除いてよいことを伝える。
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
  # 横軸の内部値は秒のままにし、目盛りには解析開始からの経過時間を時間単位で表示する。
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
  if(batch&&!is.list(config))ct_stop("config は R のリストで指定してください。")
  if(!interactive()&&!batch){con <- file("stdin",open="r");on.exit(close(con),add=TRUE)}
  ask <- function(k,title,def="") {
    if(batch) return(if(is.null(config[[k]]))as.character(def) else as.character(config[[k]]))
    label <- paste0(title," [",def,"] > ")
    if(interactive()) ans <- readline(label) else {
      cat(label);ans <- readLines(con,n=1L,warn=FALSE)
      if(!length(ans))ct_stop("入力が終了しました。保存済みの結果はそのまま残っています。")
    }
    ans <- trimws(ans)
    if(toupper(ans)=="Q")ct_stop("終了しました。保存済みの結果はそのまま残っています。")
    if(nzchar(ans))ans else as.character(def)
  }
  invalid <- function(t)if(batch)ct_stop(t) else cat(t,"\n")
  number <- function(k,title,def,allow) repeat{
    s <- ask(k,title,def)
    if(length(s)==1L && grepl("^[0-9]+$",s) && as.numeric(s)%in%allow)return(as.integer(s))
    invalid(paste("次の項目の入力内容を確認してください。",title))
  }
  clock <- function(k,title,def) repeat{
    s <- gsub("：",":",ask(k,title,def),fixed=TRUE)
    if(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",s))return(s)
    invalid("時刻は24時間表記で入力してください。")
  }
  cat("\nDAM　チャンネルの確認　　Q で終了　　元の TXT ファイルは変更しません\n")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path))return(invisible(NULL))
  path <- normalizePath(path,winslash="/",mustWork=TRUE)
  old <- NULL
  if(tolower(basename(path))=="channel_selection.csv"){
    old <- qc_selection(path)
    files <- old$path
    old <- old$q
  } else {
    if(!grepl("^monitor[0-9]+.*[.]txt$",tolower(basename(path))))ct_stop("Monitor の TXT ファイルまたは Channel_selection.csv を選んでください。")
    files <- ct_batch(path)
  }
  needs <- c(ggplot2="3.4.0",ggetho="0.3.7")
  miss <- names(needs)[!vapply(names(needs),function(k)requireNamespace(k,quietly=TRUE)&&
    utils::packageVersion(k)>=needs[[k]],logical(1))]
  if(length(miss)){
    cat("作図に必要なパッケージ ",paste(miss,collapse=", "),"。\n",sep="")
    if(!batch&&toupper(ask("install","作図に必要なパッケージを CRAN からインストールしますか？  Y  インストール    N  終了","Y"))=="Y")
      utils::install.packages(miss,repos="https://cloud.r-project.org")
    if(any(!vapply(names(needs),function(k)requireNamespace(k,quietly=TRUE)&&
       utils::packageVersion(k)>=needs[[k]],logical(1)))) ct_stop("ggplot2 と ggetho をインストールし、R を再起動してから、もう一度 Source をクリックしてください。")
  }
  cat("ステップ 1　ファイルと群名の確認\n")
  fingerprint <- unname(tools::md5sum(files))
  # 参照ファイルと内容が一致した場合に限り、群名の初期値を設定する。以前の LD 解析の除外リストは流用しない。
  id <- match(fingerprint,c("71952807485992762fc5f3dde96279bc","9ef28c6d9b636b9bdb2d5bf08a12ec1e",
                            "49552b553303bc455464fa0b18b2ebd9","86eb453f94bec4c67b99460b8e499d72"))
  groups <- tools::file_path_sans_ext(basename(files))
  groups[!is.na(id)] <- c("CS","IRMTK","KENKEN","OOGIMI")[id[!is.na(id)]]
  if(!is.null(old))groups <- old$group
  if(!is.null(config$groups)){
    if(length(config$groups)!=length(files))ct_stop("ファイルの数と群名の数が一致しません。")
    groups <- as.character(config$groups)
  }
  for(j in seq_along(files)) {
   repeat{
    g <- ask(paste0("group",j),basename(files[j]),groups[j])
    if(nzchar(g)&&!grepl("^[=+@-]|[[:cntrl:]]|^[0-9]+([,，、 -][0-9]+)+$",g)&&
        !g%in%c(groups[seq_len(j-1L)],"NA","NaN","Day","Phase","Start","End"))break else invalid("他の群と重複しない群名を入力してください。チャンネル番号は別に指定します。")
   }
   groups[j] <- g
  }
  d <- lapply(files,ct_read)
  cat("ステップ 2　全群で記録がそろっている日と明暗スケジュールの確認\n")
  setting <- function(k,def)if(!is.null(old)&&k%in%names(old))old[[k]][1] else def
  begin <- max(vapply(d,function(m)m$t[1],numeric(1)))
  end <- min(vapply(d,function(m)tail(m$t,1),numeric(1)))
  cat("全群に共通する記録期間 ",ct_fmt(begin)," ～ ",ct_fmt(end),"\n",sep="")
  on <- clock("on","基準となる点灯時刻",setting("on","08:00"))
  off <- clock("off","基準となる消灯時刻",setting("off",sprintf("%02d:%02d",((ct_clock(on)+720)%%1440)%/%60,ct_clock(on)%%60)))
  light <- (ct_clock(off)-ct_clock(on))%%1440
  if(!light)ct_stop("点灯と消灯には異なる時刻を指定してください。")
  start <- begin+(ct_clock(on)-begin)%%1440
  n <- (end-start+1)%/%1440
  if(n<1)ct_stop("この開始時刻では、全群に共通する24時間分の記録がありません。")
  times <- start-1+seq_len(n*1440L)
  z <- lapply(d,frame,t=times)
  span <- ct_days(z,on)
  guess <- if(is.na(span$ld))"" else span$ld
  cat("解析可能な日数 ",n,"日。実験の明暗スケジュールに合わせて LD の日数を指定してください。全期間が DD の場合は 0 を入力します。\n",sep="")
  ld <- number("ld","1日目から何日間が LD ですか？",setting("ld",guess),0:n)
  from <- number("from","解析開始日（番号）",setting("from",1),seq_len(n))
  count <- number("count","何日分を続けて解析しますか？",min(as.numeric(setting("count",n)),n-from+1L),seq_len(n-from+1L))
  days <- from-1L+seq_len(count)
  sel_t <- times[(from-1L)*1440L+seq_len(1440L*count)]
  z <- lapply(z,frame,t=sel_t)
  cat("解析期間 ",ct_fmt(sel_t[1])," ～ ",ct_fmt(tail(sel_t,1)),"。この期間でよいか確認してください。\n",sep="")
  b <- number("bin","メインの図で棒1本にまとめる時間（分）  1、5、10、15、20、30、60",5,c(1,5,10,15,20,30,60))
  threshold <- number("threshold","カウントが何時間連続で 0 になったら、確認の対象にしますか？（自動除外はしません）",setting("threshold",12),1:240)
  cat("縦軸は 0～50 で固定です。Total は選択期間の有効なカウントの合計で、50 を超えた分も含みます。\n")
  pt <- number("pt","基本の文字サイズ（8～18 pt）",12,8:18)
  shade <- number("shade","背景　1  明期と暗期を色分け　2  白",1,1:2)==1L
  layout <- number("layout","出力形式　1  1ページに16チャンネル　2  1チャンネルずつ　3  両方",1,1:3)
  sel <- 1:32
  if(layout!=1L)repeat{
    v <- ask("channels","個別に作図するチャンネル（例 1,3-5、すべて保存する場合は 1-32）","1-32")
    sel <- ct_delete(v)
    if(length(sel)&&!anyNA(sel))break
    invalid("正しいチャンネル番号を入力してください。")
  }
  base <- file.path(dirname(files[1]),paste0("ChannelQC_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  out <- base
  i <- 1L
  while(file.exists(out)){i<-i+1L;out<-paste0(base,"_",i)}
  if(!dir.create(out))ct_stop("結果を保存するフォルダーを作成できませんでした。")
  graph <- file.path(out,"Figures")
  legacy <- file.path(out,"Legacy")
  if(!dir.create(graph)||!dir.create(legacy))ct_stop("図の保存先フォルダーを作成できませんでした。")
  issues <- ct_issues(z)
  if(!is.null(issues)) {
    write_excel_csv(issues,file.path(out,"Status.csv"))
    cat("一部の時刻に無効な記録があります。メインの図では該当する区間を空白にし、オレンジ色の線で示します。詳細は Status.csv をご覧ください。\n")
  }
  tabs <- lapply(seq_along(z),function(j)review(z[[j]],groups[j],threshold))
  scores <- do.call(rbind,tabs)
  write_excel_csv(scores,file.path(out,"Channel_review.csv"))
  txt <- c("通道活动检查 1.1",paste("时段",ct_fmt(sel_t[1]),"至",ct_fmt(tail(sel_t,1))),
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
    "Legacy 按原 actgraph 每 5 分钟求和，每页 16 通道，纵轴 0 到 50，峰值可能超出旧图范围。保留状态异常行的原始计数。",
    "若原始时间戳缺行，跳过受影响的旧图并写出原因，主图保持时间位置。",
    paste("绘图包 ggplot2",utils::packageVersion("ggplot2"),"ggetho",utils::packageVersion("ggetho")),
    "Geissmann et al. 2019. https://doi.org/10.1371/journal.pone.0209331",
    "https://rethomics.github.io/ggetho.html")
  writeLines(enc2utf8(txt),file.path(out,"Readme.txt"),useBytes=TRUE)
  cat("ステップ 3　メインの図と従来形式の図を作成\n")
  for(j in seq_along(z)) {
    cat(basename(files[j]),"\n")
    old_graph(z[[j]],legacy)
    make_plots(z[[j]],days,ld,light,b,pt,shade,layout,sel,graph,tabs[[j]]$total_counts)
  }
  cat("Figures 内の図と Channel_review.csv を確認してください。保存先  ",out,"\n",sep="")
  if(!batch && interactive() && .Platform$OS.type=="windows")try(shell.exec(normalizePath(out)),silent=TRUE)
  cat("\nステップ 4　チャンネルの選別\nカウントが長時間 0 になる原因はさまざまです。チャンネルが自動で除外されることはありません。\n")
  drop <- if(is.null(old))rep("0",length(files)) else old$exclude
  if(!is.null(config$exclude)){
    if(length(config$exclude)!=length(files))ct_stop("ファイルごとに除外するチャンネルを指定してください。")
    drop <- config$exclude
  }
  repeat {
    for(j in seq_along(files)) {
      s <- tabs[[j]]
      cat("\n",groups[j],"  ",basename(files[j]),"\n",sep="")
      if (any(nzchar(s$flag))) {
        view <- s[nzchar(s$flag), c("channel","last_activity","terminal_zero_min","longest_zero_min","flag")]
        flag_names <- stats::setNames(c("有効な記録なし","全期間ゼロ","有効値はすべてゼロ（欠測あり）","末尾でゼロが継続","長時間ゼロ","高い活動量"),
           c("no_data","all_zero","zero_with_gaps","terminal_zero","long_zero","high_rate"))
        for (key in names(flag_names)) view$flag <- gsub(key,flag_names[[key]],view$flag,fixed=TRUE)
        names(view) <- c("番号","最終活動時刻","末尾のゼロ継続時間（分）","最長ゼロ継続時間（分）","確認項目")
        print(view, row.names=FALSE)
      } else cat("確認が必要なチャンネルはありませんでした。\n")
      repeat {
        v <- ask(paste0("delete",j),"除外するチャンネル（例 3,5,8-10、すべて残す場合は 0）",drop[j])
        ids <- if(v=="0")integer() else ct_delete(v)
        if(!anyNA(ids)&&length(ids)<32)break
        invalid("各 Monitor で少なくとも1チャンネルは残してください。未使用の Monitor がある場合は、いったん終了し、該当ファイルを別のフォルダーに移してからやり直してください。")
      }
      drop[j] <- fmt_ids(sort(ids))
    }
    n_keep <- 32L-vapply(drop,function(v)if(v=="0")0L else length(ct_delete(v)),integer(1))
    tab <- data.frame(file=basename(files),group=groups,exclude=drop,n=n_keep,md5=fingerprint,
      start=ct_fmt(sel_t[1]),end_inclusive=ct_fmt(tail(sel_t,1)),on=on,off=off,from=from,count=count,
      ld=ld,threshold=threshold,confirmed="yes",row.names=NULL)
    print(stats::setNames(tab[,1:4],c("ファイル","群名","除外チャンネル","個体数")),row.names=FALSE)
    ans <- if(batch)if(isTRUE(config$confirm))"Y" else "S" else toupper(ask("confirm","Y  選択内容を確定して保存　N  修正　S  図と確認用の表だけを保存","S"))
    if(ans=="Y"){
      if(!identical(fingerprint,unname(tools::md5sum(files))))ct_stop("確認中に元のファイルが変更されました。最初からやり直してください。")
      write_excel_csv(tab,file.path(out,"Channel_selection.csv"))
      cat("Channel_selection.csv を保存しました。元のファイルと全チャンネルの図はそのまま残しています。\n")
      break
    }
    if(ans=="S"){tab<-NULL;cat("除外リストは保存せず、図と確認用のデータだけを残しました。\n");break}
  }
  invisible(list(folder=out,review=scores,selection=tab))
}

})
