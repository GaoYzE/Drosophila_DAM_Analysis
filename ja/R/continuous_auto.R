# 1.8 では、actgraph_auto() で確定した Channel_selection.csv を選ぶと、
# 群名と除外チャンネルの指定を引き継げる。
# 再作図には Continuous_activity.csv、Continuous_sleep.csv、
# Continuous_info.csv、Continuous_settings.csv の4点を同じフォルダーに置く。
# 図を描き直す場合や Excel ブックを再作成する場合は Continuous_activity.csv を選ぶ。
# DAM 1.8  |  LD・DD 条件下の活動量と睡眠時間の連続記録  |  UTF-8  |  R 4.1 以降
# RStudio でこのファイルを開き、Source をクリックしてからコンソールで continuous_auto() を実行する。
# 他のスクリプトの読み込みは不要。
# 同じ実験の Monitor ファイル（TXT）を1つ選ぶ。出力は 1 が組み図、2 が個別の図、3 が両方。
# 元データは読み取り専用。
# 作業環境に追加するのは continuous_auto() のみで、補助関数は内部の環境にまとめる。

local({
  target <- parent.env(environment())

  # 複数日にわたる活動量と睡眠時間の推移
  ct <- local({
ct_example_exclusions <- c("3,5,19,23,28,32","3-8,12,17,26-27",
                           "12,14-16,21,23-24,29","1-24,32")
ct_colours <- c("#0072B2","#D55E00","#009E73","#B95C95","#222222","#E69F00","#56B4E9")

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
    if (!length(step) || any(step != 1)) fail("1分間隔の連続した記録が必要です。元のデータに抜けがないか確認してください。")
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
ct_show_issues <- function(report) {
  if(is.null(report)) return(invisible(NULL))
  cat("第4列で異常が示された記録は ",nrow(report),"件、該当する時間は計 ",length(unique(report$time)),"分です。\n",sep="")
  for(i in seq_len(min(nrow(report),6))) {
    d <- report[i,]
    cat("  ",d$file,"  行番号 ",d$line,"  ",d$time,"  ステータス ",d$status,
        if(!is.null(d$bin_start)) paste0("  対象区間 ",d$bin_start," ～ ",d$bin_end),"\n",sep="")
  }
  if(nrow(report)>6) cat("先頭の6件のみ表示しています。\n")
  if("50" %in% report$status) cat("ステータス 50 は電源インターフェースとの接続が切れたことを示します。該当する1分間のデータは無効です。\n")
}
ct_quiet <- function(x) {
  which(colSums(!is.na(x))>0 & colSums(x,na.rm=TRUE)==0)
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
# LD 解析の DAMrestcalc と同じく、区間の初期状態を休息（R）とする。
# 末尾に補うゼロは判定にのみ使う。
# 全区間を通して判定し、30分ごとの区切り、日付の変わり目、
# LD から DD への移行時にも直前の状態を引き継ぐ。
ct_rest <- function(x) {
  # 欠測した時間帯を全て活動ありとした場合と、全て活動なしとした場合の2通りで判定する。
  # 実測値があり、両方の判定が一致した時点だけを採用する。
  # 2通りの仮定を置くのは、欠測の前後で静止が5分以上続いたかを確かめるため。仮の計数値は出力しない。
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
# 旧形式の表では最初の1分を単独で出力し、2分目から区間ごとに集計する。
# 全チャンネルの集計後、除外指定を反映して群平均を求める。
ct_old <- function(x,b,keep=seq_len(ncol(x))) {
  tailNA <- x
  for(j in seq_len(ncol(x))) {
    last <- max(c(0,which(is.na(x[,j]) | x[,j]!=0)))
    if(last<nrow(x)) tailNA[(last+1L):nrow(x),j] <- NA_real_
  }
  # 末尾に追加の1行がなければ、記録がそろった区間だけを出力する。
  # 睡眠の判定と末尾に連続するゼロの検出には、最後の1分まで全ての記録を使う。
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
    ct_stop("実験の明暗スケジュールを確認し、記録開始から何日間が LD だったかを入力してください。")
  if(!start_day %in% seq_len(span$days) || !end_day %in% start_day:span$days)
    ct_stop("選択した期間が、丸1日分の記録がある最終日を超えています。")
  if(!bin_min %in% c(1,5,10,15,20,30,60,120)) ct_stop("集計間隔は 1、5、10、15、20、30、60、120 分から選んでください。")
  if(length(groups)!=length(z) || anyNA(groups) || anyDuplicated(groups) ||
     any(!nzchar(trimws(groups))) || length(exclude)!=length(z)) ct_stop("TXT ファイルごとに異なる群名を付け、除外するチャンネルを指定してください。")
  light <- (ct_clock(off)-ct_clock(on))%%1440L
  if(ld_days>0 && !light) ct_stop("点灯と消灯には異なる時刻を指定してください。")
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
    if(anyNA(drop) || !length(keep)) ct_stop(groups[j],"の除外チャンネルの指定に誤りがあります。")
    x <- z[[j]]$x[rows,keep,drop=FALSE]
    info$n[j] <- length(keep)
    info$kept[j] <- paste(keep,collapse=",")
    info$zero_channels[j] <- paste(keep[ct_quiet(x)],collapse=",")
    if(nzchar(info$zero_channels[j])) warning(sprintf("%s のチャンネル %s は、有効な記録がすべて 0 です。確認してください。",groups[j],info$zero_channels[j]))
    a <- ct_sum(x,bin_min)
    s <- ct_sum(ct_rest(x),bin_min)
    if(!any(complete.cases(a)) || !any(complete.cases(s)))
      ct_stop(z[[j]]$file,"では、選択期間内に完全な集計区間が足りません。元の記録を確認するか、日付を選び直してください。")
    dat[[j]] <- data.frame(group=groups[j],n=length(keep),hour=(m+bin_min/2)/60,
                           activity=rowMeans(a),activity_sem=ct_sem(a),
                           sleep=rowMeans(s),sleep_sem=ct_sem(s))
    one <- ct_old(z[[j]]$original[r,,drop=FALSE],bin_min,keep)
    for(nm in names(old)) old[[nm]][[j+2L]] <- one[[nm]]
    meta <- z[[j]]$metadata[idx,,drop=FALSE]
    detail[[j]] <- list(Active=cbind(meta,one$all_activity),sleep=cbind(meta,one$all_sleep))
  }
  for(nm in names(old)) names(old[[nm]])[seq_along(groups)+2L] <- groups
  # 横持ちの表では1行が1区間に対応する。時刻はタイムゾーンを変換せず、モニターの記録どおりに扱う。
  wide <- function(name) {
    d <- data.frame(start=ct_time(stamp))
    for(j in seq_along(dat)) d[[j+1]] <- dat[[j]][[name]]
    for(j in seq_along(dat)) d[[length(dat)+j+1]] <- dat[[j]][[paste0(name,"_sem")]]
    names(d) <- c("Start",groups,paste0(groups," SEM"))
    if(anyDuplicated(c(names(d),"Day","Phase","End"))) ct_stop("群名が他の群名や列名と重複しています。")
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


# Revel ら（2025）の図3（doi:10.1098/rsos.250764）および ggetho::stat_ld_annotations を参照。
# DD 中は常に暗い。
# 背景色は直前の明暗周期を24時間ごとに繰り返して示す目安であり、概日時間（CT）、睡眠、周期の算出には使わない。
# 背景色は、元の明暗周期からみて昼に当たる時間帯、夜に当たる時間帯の順に指定する。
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

# 初回の作図と再作図で同じレイアウト設定を使う。表示を変えても計数値や時刻は変わらない。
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
    msg <- sprintf("%1$s　%2$g～%3$g の%4$sを入力してください。",label,lo,hi,if(whole)"整数" else "数値")
    if(!is.null(config))stop(msg,call.=FALSE)
    cat(msg,"\n")
  }
}
curve_options <- function(ask,config=NULL,ct=FALSE,dd=FALSE,replot=FALSE){
  getnum <- function(...)curve_number(ask,config,...)
  layout <- getnum("layout","出力形式　1  1枚にまとめる　2  項目ごとに作図　3  両方",1,1,3,TRUE)
  preset <- getnum("preset","表示設定　1  標準　2  大きめ　3  文字サイズ・線の太さ・SEM の帯の濃さを指定",1,1,3,TRUE)
  look <- curve_default(ct,preset==2L)
  adjust <- function(k,label,lo=6,hi=20){
    if(preset==3L || !is.null(config[[k]]))look[[k]] <<- getnum(k,label,look[[k]],lo,hi)
  }
  adjust("x_pt","横軸の目盛りの文字サイズ（6～20 pt）")
  adjust("y_pt","縦軸の目盛りの文字サイズ（6～20 pt）")
  adjust("title_pt","軸ラベルと単位の文字サイズ（6～20 pt）")
  adjust("legend_pt","群名と個体数の文字サイズ（6～20 pt）")
  if(ct)adjust("day_pt","図の上部に表示する LD・DD の日付ラベルの文字サイズ（6～20 pt）")
  adjust("line_pct","線の太さ（50～250%、標準は 100）",50,250)
  adjust("band_pct","SEM の帯の濃さ（0～300%、0 で非表示、標準は 100）",0,300)
  if(replot){
    label <- paste0("背景　1  すべて　2  淡い黄色とグレー　3  白黒の帯",if(dd)"  4  DD を濃淡で表示　5  DD をグレーと黒の帯で表示" else "")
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
  stop("元の結果フォルダー内に新しいフォルダーを作成できません。書き込み権限を確認してください。",call.=FALSE)
}
curve_done <- function(dest){
  cat("\n図を描き直しました。元の図と表はそのまま残しています。\n新しい保存先  ",dest,"\n",sep="")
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
  if(length(colours)<n) ct_stop("各群に1色ずつ指定してください。")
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
  # 両パネルで時間軸と群ごとの色をそろえる。
  draw <- function(name,top) {
    a <- d
    a$value <- a[[name]]
    se <- a[[paste0(name,"_sem")]]
    a$lo <- a$value-se
    a$hi <- a$value+se
    # 値が上限や下限に近くても平均値 ± SEM の範囲をそのまま描く。個体が1匹しかいない群では帯を描かない。
    ybreak <- if(top) pretty(c(0,max(1,a$value,a$hi,na.rm=TRUE)),n=5) else
      seq(0,fit$b,length.out=if(fit$b%%6==0) 7 else 6)
    # 明暗を示す帯と日付のラベルは縦軸の範囲を決める際に含めない。軸線は最上部の目盛りまでとする。
    peak <- max(0,a$value,a$hi,na.rm=TRUE)
    if(peak>max(ybreak)+1e-7) ybreak <- pretty(c(0,peak),n=5)
    has_cap <- "cap" %in% names(formals(ggplot2::guide_axis))
    axis_guide <- if(has_cap)ggplot2::guide_axis(cap="upper") else "axis"
    ymax <- max(ybreak,a$hi,na.rm=TRUE)
    if(ymax<=0) ymax <- 1
    ymax <- ymax*1.04
    ylab <- if(top) sprintf("Activity (counts / %d min)",fit$b) else sprintf("Sleep time (min / %d min)",fit$b)
    # 欠測区間をまたがないように、平均値の折れ線と SEM の帯をともに途切れさせる。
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
  if (length(layout)!=1L || !layout %in% 1:3) stop("出力形式は 1、2、3 のいずれかを選んでください。", call.=FALSE)
  types <- c(if(layout!=2L)"combined", if(layout!=1L)c("activity","sleep"))
  styles <- c("paper","reference",if(ct_has_dd(fit)) c("DD_bar","DD"))
  if(look$background!=1L){
    choice <- c("all","reference","paper","DD","DD_bar")[look$background]
    if(!choice %in% styles)ct_stop("この期間には、選択した DD の背景を使用できません。")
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
    if(preview && v==tail(styles,1L))tryCatch(print(fig),error=function(e) message("保存先の PNG ファイルを開くと、図全体を確認できます。"))
  }
  invisible(fig)
}

# 今回保存した背景の明るい図を優先する。個別の図しかない場合は、上に活動量、下に睡眠時間の図を配置する。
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
  # Excel の既定の行の高さは 15 pt。上下の図の間を2行空ける。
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
      label <- if(split)c("活動量","睡眠")[i] else "全体"
      msg <- paste0(label,"のプレビューを表示できません。数値は活動量と睡眠の各シートで確認してください。")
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
# 図の再作成とブックの再出力で、CSV の読み込みと内容の確認を共通化する。
ct_read_saved <- function(path) {
  out <- dirname(normalizePath(path,winslash="/",mustWork=TRUE))
  csv_path <- function(key)file.path(out,paste0("Continuous_",key,".csv"))
  read_tab <- function(key) {
    f <- csv_path(key)
    if(!file.exists(f))ct_stop("再描画や Excel ファイルの再作成には、同じ解析で出力した activity、sleep、info、settings の4つの CSV を同じフォルダーに置いてください。見つからないファイル ",basename(f),"。")
    z <- utils::read.csv(f,check.names=FALSE,colClasses="character",na.strings=character(),
                         fileEncoding="UTF-8-BOM",comment.char="",fill=FALSE)
    if(!nrow(z) || anyDuplicated(names(z)))ct_stop(basename(f),"が空か、列名が重複しています。")
    z
  }
  info <- read_tab("info")
  settings <- read_tab("settings")
  if(!all(c("group","file","n","kept") %in% names(info)) ||
     !all(c("Item","Value") %in% names(settings)) || anyDuplicated(info$group))
    ct_stop("チャンネル表または設定表の形式が正しくありません。同じ連続記録の解析で出力した元の CSV をお使いください。")
  info$n <- suppressWarnings(as.integer(info$n))
  b <- as.numeric(settings$Value[settings$Item=="Bin (min)"])
  if(!all(info$n %in% 1:32) || length(b)!=1L || !b %in% c(1,5,10,15,20,30,60,120))
    ct_stop("チャンネル数または集計間隔が正しくありません。元の解析結果を確認してください。")
  expected <- c("Start",info$group,paste0(info$group," SEM"),"Day","Phase","End")
  read_curve <- function(key) {
    z <- read_tab(key)
    if(!identical(names(z),expected))ct_stop(basename(csv_path(key)),"の群名または群の並び順がチャンネル表と一致しません。")
    for(k in c("Start","End")){
      z[[k]] <- as.POSIXct(z[[k]],format="%Y-%m-%d %H:%M",tz="UTC")
      if(anyNA(z[[k]]))ct_stop("日付の形式を認識できません。スクリプトが出力した元の CSV をお使いください。")
    }
    for(j in seq.int(2L,ncol(z)-3L)){
      x <- z[[j]]
      x[x %in% c("NA","NaN")] <- ""
      y <- suppressWarnings(as.numeric(x))
      if(any(!is.finite(y) & nzchar(x)))ct_stop("無効な値があります。 ",basename(csv_path(key)),"の ",names(z)[j],"列を確認してください。")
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
    ct_stop("活動量、睡眠、設定の各表で対象期間が一致しません。同じ解析で出力した CSV かどうか確認してください。")
  fit <- list(activity=a,sleep=s,info=info,settings=settings,b=b,tags=tags)
  if(file.exists(csv_path("status"))){
    fit$issues <- read_tab("status")
    if("line" %in% names(fit$issues))fit$issues$line <- as.integer(fit$issues$line)
  } else if("Invalid monitor status" %in% settings$Item){
    message("前回の解析で記録の異常が見つかりましたが、Continuous_status.csv がありません。欠測値は引き続き空欄にします。")
  }
  fit
}
# 群平均、SEM、記録時刻から作図用データを復元する。元の日番号と、区間幅の半分に相当する時間のずれを保つ。
ct_restore_plot <- function(fit){
  a <- fit$activity
  s <- fit$sleep
  b <- fit$b
  tags <- fit$tags
  settings <- fit$settings
  setting <- function(k){
    v <- settings$Value[settings$Item==k]
    if(length(v)!=1L || !nzchar(v))ct_stop("Continuous_settings.csv で次の設定が抜けているか重複しています。 ",k,"。")
    v
  }
  on <- ct_clock(setting("Reference onset"))
  off <- ct_clock(setting("Lights off (LD)"))
  light <- (off-on)%%1440
  if(ct_clock(format(a$Start[1],"%H:%M",tz="UTC"))!=on)
    ct_stop("曲線の開始時刻と設定表の基準点灯時刻が一致しません。元の出力ファイルを確認してください。")
  whole_ld <- suppressWarnings(as.numeric(setting("LD days in full file")))
  dr <- suppressWarnings(as.numeric(strsplit(setting("Day range"),"-",fixed=TRUE)[[1]]))
  if(!is.finite(whole_ld) || whole_ld<0 || whole_ld!=floor(whole_ld) ||
     length(dr)!=2 || any(!is.finite(dr)) || any(dr<1 | dr!=floor(dr)) || diff(dr)+1!=length(tags))
    ct_stop("Continuous_settings.csv で対象期間と LD の日数を確認してください。")
  days <- dr[1]+seq_along(tags)-1
  expected <- ifelse(days<=whole_ld,paste0("LD ",days),paste0("DD ",days-whole_ld))
  if(!identical(tags,expected) || !identical(a$Day,rep(tags,each=1440/b)))
    ct_stop("曲線の LD・DD の日付が設定表と一致しません。同じ解析で出力したファイルをお使いください。")
  fit$ld <- sum(days<=whole_ld)
  fit$light <- light/60
  mins <- (seq_len(nrow(a))-1L)*b
  local_min <- mins%%1440
  phase <- ifelse(mins>=1440*fit$ld,"DD",
                  ifelse(local_min>=light,"D",ifelse(local_min+b<=light,"L","L/D")))
  if(!identical(a$Phase,phase))ct_stop("明期・暗期の区分が設定表と一致しません。曲線データと設定表が同じ解析のものか確認してください。")
  ng <- nrow(fit$info)
  fit$data <- do.call(rbind,lapply(seq_len(ng),function(j){
    n <- fit$info$n[j]
    g <- fit$info$group[j]
    keep <- suppressWarnings(as.integer(strsplit(fit$info$kept[j],",",fixed=TRUE)[[1]]))
    if(!nzchar(g) || length(keep)!=n || anyDuplicated(keep) || any(!keep %in% 1:32))
      ct_stop("チャンネルの一覧と個体数が一致しません。Continuous_info.csv を確認してください。")
    d <- data.frame(group=g,n=n,hour=(mins+b/2)/60,activity=a[[1+j]],activity_sem=a[[1+ng+j]],
                    sleep=s[[1+j]],sleep_sem=s[[1+ng+j]],stringsAsFactors=FALSE)
    if(any(d$activity<0 | d$sleep<0 | d$sleep>b+1e-7 | d$sleep_sem<0 | d$activity_sem<0,na.rm=TRUE))
      ct_stop(g,"に範囲外の値があります。活動量と睡眠の表を確認してください。")
    for(k in c("activity","sleep")){
      se <- d[[paste0(k,"_sem")]]
      if(any(is.na(se)!=(is.na(d[[k]]) | n==1L)))ct_stop(g,"で群平均と SEM の欠測箇所が一致しません。")
    }
    d
  }))
  fit
}
ct_saved <- function(path,ask,config=NULL){
  act <- curve_number(ask,config,"action","保存済みの結果　1  図のみ再作成　2  図を再作成して新しい Excel ファイルにも保存　3  Excel ファイルのみ再作成",1,1,3,TRUE)
  ct_packages(act!=1L)
  if(act==3L)return(invisible(ct_repair_excel(path)))
  fit <- ct_restore_plot(ct_read_saved(path))
  cat("\n保存済みの群平均、個体数、SEM を使って、連続記録のグラフを描き直します。\n",
      fit$tags[1]," ～ ",tail(fit$tags,1),"、1点あたり ",fit$b,"分。\n",sep="")
  print(stats::setNames(fit$info[c("group","n")],c("群名","個体数")),row.names=FALSE)
  if(anyNA(fit$data$activity)||anyNA(fit$data$sleep))cat("欠測区間では曲線をつなぎません。\n")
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
  cat("\n保存済みの CSV から Excel ファイルを再作成しました。数値の再計算は行っていません。\n",dest,"\n",sep="")
  if(.Platform$OS.type=="windows" && interactive())try(shell.exec(normalizePath(out)),silent=TRUE)
  invisible(dest)
}

ct_legacy <- function(fit,out) {
  sub <- file.path(out,"Legacy")
  if(!dir.create(sub)) ct_stop("Legacy フォルダーを作成できませんでした。")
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
    cat("Legacy ではステータス異常の行も元のカウント値を残します。これらの行の 0 は静止を示すとは限りません。詳しくは Legacy_status.csv をご覧ください。\n")
  }
  if(isTRUE(fit$legacy_short)) cat("記録末尾に追加の1行がないため、Legacy には最初の1分と全データがそろった集計区間だけを保存します。\n")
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
  if (length(layout)!=1L || !layout %in% 1:3) stop("出力形式は 1、2、3 のいずれかを選んでください。", call.=FALSE)
  if(dir.exists(out) && length(list.files(out,all.files=TRUE,no..=TRUE)))
    ct_stop("保存先にファイルがあります。上書きを避けるため、新しいフォルダーを指定してください。")
  if(!dir.exists(out) && !dir.create(out,recursive=TRUE)) ct_stop("結果を保存するフォルダーを作成できませんでした。")
  for(k in c("activity","sleep","info","settings")) {
    d <- fit[[k]]
    for(j in c("Start","End")) if(j %in% names(d))
      d[[j]] <- format(d[[j]],"%Y-%m-%d %H:%M",tz="UTC")
    write.csv(d,file.path(out,paste0("Continuous_",k,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
  }
  if(!is.null(fit$issues)) {
    write.csv(fit$issues,file.path(out,"Continuous_status.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
    cat("選択期間の記録の異常は Continuous_status.csv をご覧ください。欠測箇所は時刻を残し、数値を空欄にしています。\n")
    for(g in fit$info$group) {
      x <- fit$data[fit$data$group==g,]
      cat(g,"  欠測点数　活動量 ",sum(is.na(x$activity)),"点、睡眠 ",sum(is.na(x$sleep)),"点。\n",sep="")
    }
  }
  ct_legacy(fit,out)
  ct_figures(fit,out,preview,colours,layout,look)
  if(excel) ct_excel(fit,out,layout=layout,look=look)
  cat("\n解析が完了しました。保存先 ",normalizePath(out,winslash="/"),"\n",
      nrow(fit$activity)," 点、1点あたり ",fit$b,"分。各群の活動量と睡眠には同じチャンネルを使用しています。\n",
      "Continuous_reference は淡い黄色とグレーの背景、Continuous_paper は白黒の帯で明暗を示します。どちらも PNG と PDF で保存しました。\n",
      if(ct_has_dd(fit)) "Continuous_DD は背景の濃淡、Continuous_DD_bar はグレーと黒の帯で、直前の LD の時刻を24時間ごとに示します。DD 中は実際には点灯していません。\n" else "",
      if(layout!=1L)"個別の図のファイル名には、末尾に _activity または _sleep が付きます。\n" else "",
      if(excel) "Continuous.xlsx と各表の CSV を保存しました。\n" else "各表を CSV で保存しました。\n",
      "Legacy に AverageSleep.csv、AverageActive.csv と従来形式のチャンネル別データを保存しました。集計区間の開始時刻はメインの図と異なります。\n",sep="")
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
    cat("インストールまたは更新が必要なパッケージ ",paste(need,collapse=", "),"\n",sep="")
    if(toupper(trimws(readline("CRAN からインストールしますか？ 続ける場合は Y を入力して Enter キーを押してください > ")))=="Y")
      utils::install.packages(need,repos="https://cloud.r-project.org")
  }
  if(length(missing())) ct_stop("次のパッケージをインストールまたは更新してください。 ",paste(missing(),collapse=", "),"。その後、R を再起動してやり直してください。")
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
# 将来のユーザーインターフェースから直接呼び出せるよう、対話入力なしで処理する。1ファイルを1群として扱う。
continuous_run <- function(files,groups=tools::file_path_sans_ext(basename(files)),
                  exclude=rep("",length(files)),bin_min=30,ld_days=NULL,
                  on="08:00",off="20:00",start_day=1,end_day=NULL,out=ct_folder(files[1]),
                  preview=interactive(),excel=TRUE,colours=NULL,layout=1L) {
  ct_packages(excel)
  z <- lapply(files,ct_read)
  fit <- ct_compute(z,groups,exclude,bin_min,ld_days,on,off,start_day,end_day)
  ct_save(fit,out,preview,excel,colours,layout)
}


# モニター番号より後ろの文字列が同じファイルだけを選び、
# 同じフォルダーにある LD のみの記録が混ざるのを防ぐ。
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
        if(startsWith(label,"保存済みの結果"))return("3")
        if(nzchar(as.character(def)))return(as.character(def))
        ct_stop("入力が終了しました。")
      }
    }
    a <- trimws(a)
    if(toupper(a)=="Q") ct_stop("終了しました。")
    if(nzchar(a)) a else as.character(def)
  }
  number <- function(label,def,values) repeat {
    a <- ask(label,def)
    if(grepl("^[0-9]+$",a) && as.numeric(a) %in% values) return(as.integer(a))
    cat("整数で入力してください。範囲 ",min(values)," ～ ",max(values),"。\n",sep="")
  }
  clock <- function(label,def) repeat {
    a <- gsub("：",":",ask(label,def),fixed=TRUE)
    if(grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$",a)) return(a)
    cat("08:00 のように24時間表記で入力してください。\n")
  }
  cat("\n活動量と睡眠時間の連続記録（従来形式の表も出力）\nEnter キーで [ ] 内の値を採用します。終了するには Q を入力してください。\n")
  cat("\nステップ 1　新しく解析する場合は Monitor の TXT ファイル、図や Excel ファイルを作り直す場合は前回の Continuous_activity.csv を選んでください。\n",
      "Continuous_sleep.csv、Continuous_info.csv、Continuous_settings.csv は Continuous_activity.csv と同じフォルダーに置いてください。\n",sep="")
  cat("前回のチャンネル選択を使う場合は Channel_selection.csv を選んでください。\n")
  if(is.null(path))path <- tryCatch(file.choose(),error=function(e)NULL)
  if(!length(path) || is.na(path) || !nzchar(path))return(invisible(NULL))
  if(!file.exists(path)||dir.exists(path))ct_stop("Monitor の TXT ファイルか、連続記録の解析で出力した CSV ファイルを選んでください。")
  chosen_qc <- NULL
  if(length(path)==1L&&tolower(basename(path))=="channel_selection.csv"){
    chosen_qc <- qc_selection(path)
    path <- chosen_qc$path[1]
  }
  if(grepl("^Continuous_(activity|sleep|info|settings|status)[.]csv$",basename(path),ignore.case=TRUE))
    return(invisible(ct_saved(path,ask,config)))
  if(!grepl("[.]txt$",path,ignore.case=TRUE))
    ct_stop("図を描き直す場合は Continuous_activity.csv、新しく解析する場合は Monitor の TXT ファイルを選んでください。")
  ct_packages(TRUE)
  files <- if(is.null(chosen_qc))ct_batch(path) else chosen_qc$path
  print(basename(files))
  z <- lapply(files,ct_read)
  ct_check(z)
  t <- z[[1]]$t
  cat("記録期間 ",ct_fmt(t[1])," ～ ",ct_fmt(tail(t,1)),"（1分につき1行）\n",sep="")
  all_issues <- ct_issues(z)
  ct_show_issues(all_issues)
  # ファイルの内容が一致した場合だけ、以前の LD 解析で除外したチャンネルを初期値として示す。
  # その他のファイルでは全チャンネルを残す。
  ids <- match(unname(tools::md5sum(files)),c("71952807485992762fc5f3dde96279bc",
           "9ef28c6d9b636b9bdb2d5bf08a12ec1e","49552b553303bc455464fa0b18b2ebd9",
           "86eb453f94bec4c67b99460b8e499d72"))
  cat("\nステップ 2　明暗スケジュールの確認\nLD から DD に移行する実験のほか、全期間が LD または DD の実験にも対応しています。\n")
  first_on <- which(z[[1]]$light=="1" & z[[1]]$status=="1")[1]
  if(!is.na(first_on) && first_on>1L) cat("先頭ファイルの第10列で、最初に点灯を確認できる時刻は ",
       ct_fmt(t[first_on]),"です。点灯時刻は実験の設定に合わせて入力してください。\n",sep="")
  default_on <- if(t[1]%%1440==0 && !is.na(first_on) && first_on>1L) "" else substr(ct_fmt(t[1]),12,16)
  on <- clock("1日の起点とする点灯時刻（例 08:00）",default_on)
  span <- ct_days(z,on)
  cat("開始時刻 ",ct_fmt(t[span$start]),"、解析可能な日数 ",span$days,"日。第10列から推定した値は入力の目安です。実験の明暗スケジュールと照らし合わせてください。\n",sep="")
  ld <- number("記録がそろった最初の1日を起点に、何日間が LD ですか？ 全期間が DD の場合は 0",
               if(is.na(span$ld)) "" else span$ld,0:span$days)
  mins <- (ct_clock(on)+720)%%1440
  off <- sprintf("%02d:%02d",mins%/%60,mins%%60)
  if(ld>0) repeat {
    off <- clock("LD 期間の消灯時刻",off)
    if(ct_clock(off)!=ct_clock(on)) break
    cat("消灯時刻には点灯時刻と異なる時刻を指定してください。\n")
  }
  if(ld==0) {
    cat("全期間が DD の場合は、直前の LD の時刻を主観的昼夜の目安にできます。1日の起点が以前の点灯時刻になっているか確認してください。\n")
    if(toupper(ask("直前の LD の時刻に合わせて背景を塗り分けますか？（Y/N）","N"))=="Y") {
      repeat {
        off <- clock("直前の LD の消灯時刻",off)
        if(ct_clock(off)!=ct_clock(on)) break
        cat("基準となる消灯時刻と点灯時刻には異なる時刻を指定してください。\n")
      }
    } else off <- on  # 照明条件の指定がないため、背景は灰色、明暗を示す帯は全て黒とする。
  }
  cat("\nステップ 3　解析期間の指定\n開始日と日数をどちらも Enter キーで確定すると、丸1日分の記録がある日をすべて使います。\n")
  cat("以前の結果と比較する場合は、同じ日付とチャンネルを選んでください。先に記録を切り詰めると、末尾の活動量や睡眠判定に影響します。\n")
  repeat {
    from <- number("解析開始日（番号）",1,seq_len(span$days))
    count <- number("何日分を続けて解析しますか？",span$days-from+1,seq_len(span$days-from+1))
    to <- from+count-1L
    b <- number("1点あたりの集計時間（分）  1、5、10、15、20、30、60、120",30,c(1,5,10,15,20,30,60,120))
    rows <- span$start-1L+(from-1L)*1440L+seq_len(count*1440L)
    problems <- ct_issues(z,rows,b)
    if(is.null(problems)) {
      if(!is.null(all_issues)) cat("無効な記録はすべて選択期間外です。そのまま解析を進めます。\n")
      break
    }
    cat("選択期間内の記録状況\n")
    ct_show_issues(problems)
    cat("メインの図と Continuous の表では、時刻を残し、欠測箇所や判定できない箇所を空白にします。\n",
        "比較用の Legacy には、ステータス異常の行も含めて元のカウント値を残します。\n",sep="")
    repeat {
      decision <- toupper(ask("Enter  欠測のまま続行　R  期間を選び直す　Q  終了","Y"))
      if(decision %in% c("Y","R")) break
    }
    if(decision=="Y") break
  }
  if (!is.null(chosen_qc)) cat("\nステップ 4　Channel_selection.csv の群名と除外チャンネルを使います。\n") else cat("\nステップ 4　群ごとに除外するチャンネルを指定してください。例 2,5,10-12。全角の読点も使えます。すべて残す場合は 0 を入力します。\n")
  if(is.null(chosen_qc)&&any(!is.na(ids))) cat("以前の LD・DD の記録と一致しました。[ ] 内は最初の LD 3日分を確認したときの除外リストです。記録全体を見て、今回も同じ選択でよいか確認してください。\n")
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
      if(length(quiet)) cat("有効な記録がすべて 0 のチャンネル  ",paste(quiet,collapse=", "),"\n")
      tail0 <- setdiff(tail0,quiet)
      if(length(tail0)) cat("最後の12時間の有効な記録がすべて 0 のチャンネル（要確認）  ",paste(tail0,collapse=", "),"\n")
      g <- if(nzchar(groups[j])) groups[j] else if(is.na(id)) tools::file_path_sans_ext(basename(files[j])) else
            c("CS","IRMTK","KENKEN","OOGIMI")[id]
      repeat {
        g <- ask("凡例に表示する群名",g)
        if(!g %in% c(groups[seq_len(j-1L)],"Day","Phase","Start","End")) break
        cat("他の群名または列名と重複しています。別の群名を入力してください。\n")
      }
      groups[j] <- g
      default <- if(nzchar(exclude[j])) exclude[j] else if(is.na(id)) "0" else ct_example_exclusions[id]
      repeat {
        value <- ask(paste0(g,"で除外するチャンネル"),default)
        drop <- if(value=="0") integer() else ct_delete(value)
        if(!anyNA(drop) && length(drop)<32) break
        cat("チャンネル番号は 1～32 で指定し、少なくとも1チャンネルは残してください。すべて残す場合は 0 を入力します。\n")
      }
      exclude[j] <- value
      cat("残すチャンネル数 ",32-length(drop),"チャンネル。\n",sep="")
      j <- j+1L
    }
    cat("\nステップ 5　設定を確認し、図と Excel ファイルを保存します\n",
        ct_fmt(t[rows[1]])," ～ ",ct_fmt(t[tail(rows,1)]+1),"（終了時刻は含みません）\n",
        "LD ",sum(from:to<=ld),"日間、DD ",sum(from:to>ld),"日間、計 ",length(rows)/b,"点。\n",sep="")
    if(to>ld && ct_clock(off)!=ct_clock(on)) cat(
      "DD 中の昼の目安 ",on," ～ ",off,"（24時間ごとに繰り返し）。DD 中は実際には点灯していません。\n",sep="")
    print(stats::setNames(data.frame(file=basename(files),group=groups,exclude=exclude),c("ファイル","群名","除外チャンネル")),row.names=FALSE)
    if(toupper(ask("Enter  作図して保存　N  群とチャンネルを確認し直す","Y"))=="Y") break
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

  # 既知のリリースかどうかを R のトークン列で照合する。ファイルの場所、字下げ、改行は比較に含めない。
  # 同じセッションで旧版を更新できるようにし、ユーザーが独自に定義した同名の関数は残す。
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
  # このスクリプトに列挙した名前だけを、現在の作業環境と照合する。
  # 引数、関数本体、定数の値を比較する。読み込み元のパスやバイトコンパイルの有無は問わない。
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
      message("ワークスペースに別のバージョンがあるため、次の関数は置き換えませんでした。 ", entry,
              "。このファイルを使うには、新しい R セッションで再度 Source をクリックしてください。")
      return(invisible(FALSE))
    }
    helpers <- setdiff(ls(envir=private, all.names=TRUE), entry)
    candidates <- intersect(helpers, ls(envir=target, all.names=TRUE))
    # 作業環境で該当する版を確認できた場合に限り、内容が一致する補助関数と既定値の重複を解消する。
    matched <- if (existing) candidates[vapply(candidates, same, logical(1))] else character()
    kept <- setdiff(candidates, matched)
    assign(entry, item(private, entry), envir=target)
    if (length(matched)) rm(list=matched, envir=target, inherits=FALSE)
    if (length(kept)) {
      message("ワークスペースにある次の同名オブジェクトはそのまま残しました。  ", paste(kept, collapse=", "),
              "。このスクリプトでは内蔵のものを使います。")
    }
    message("読み込み完了　", entry, "()", if(entry=="continuous_auto") " 1.8（図や Excel ファイルを作り直す場合は Continuous_activity.csv を選択）" else " 1.6（図を描き直す場合は LD_bins.csv を選択）",
            if (length(matched)) paste0("    整理した旧バージョンの補助オブジェクト ", length(matched), "個") else "")
    invisible(TRUE)
  }
  install(ct, "continuous_auto")
  invisible(NULL)
})
