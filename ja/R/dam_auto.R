# 1.8 では、actgraph_auto() で確定した Channel_selection.csv を選ぶと、
# 群名と除外チャンネルの指定を引き継げる。
# DAM 行動指標の解析 1.8  |  R 4.1 以降  |  UTF-8
# 独立した2群の比較では、指標ごと、時間帯ごとに等分散性の F 検定を行う。
# 既定では p < 0.05 なら Welch の t 検定、それ以外は Student の t 検定を用いる。
# RStudio で Source をクリックし、コンソールで dam_auto() を実行する。
# 元ファイルや他のモジュールには変更を加えない。
# 終日記録した Monitor ファイルのほか、明期と暗期に分割済みの lightMonitor、
# darkMonitor の各 TXT ファイルも読み込める。
# 再作図するには、以前出力した Individuals.csv を選ぶ。
# 旧形式の resultMonitor*.csv も読み込める。
# 文字サイズはポイント単位、棒の幅は自動設定時の幅に対する百分率で指定する。
# レイアウトの変更は統計結果に影響しない。
# バッチ処理で図を描き直す例。以下のパスを実際のファイルのパスに置き換える。
# dam_auto("D:/result/Data/Individuals.csv", config = list(ids=4, layout=2,
#   x_pt=10, y_pt=10, title_pt=12, star_pt=16, width_pct=100))
# 作図には ggplot2、ggprism、patchwork の公開 API を、
# 統計検定には R の stats パッケージを使う。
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
  if(anyNA(d) || length(d)>=32)ct_stop("除外するチャンネルは 1～32 の番号で指定し、少なくとも1チャンネルは残してください。")
  setdiff(1:32,d)
}
as_settings <- function(x) data.frame(item=names(x),value=unname(as.character(x)))

# 研究室の分割スクリプトが付けるファイル名から、分割済みかどうかを判別する。
# 通常の Monitor ファイルでは従来どおり記録の連続性を確認する。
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
    phase <- input_phase(path)
    if(phase=="full"){
      if(!length(step) || any(step!=1))
        fail("1分間隔の連続したデータが必要です。明期・暗期ごとに分けた12時間のファイルは、ファイル名の先頭に lightMonitor または darkMonitor を残してください。")
    } else {
      # 各区間は連続する720分の記録で構成され、次の区間は1,440分後の同時刻に始まる。
      # 暗期は日付をまたいでもよい。
      i <- seq_along(mins)-1L
      expected <- mins[1] + (i %/% 720L)*1440L + i %% 720L
      wrong <- which(mins!=expected)
      if(length(wrong)){
        j <- wrong[1L]
        fail(sprintf("%d 行目の時刻が一致しません。予定は %s、実際は %s です。分割済みファイルで12時間の空きが許容されるのは、720分の区間の直後だけです。行の抜けを確認するか、元の Monitor の TXT ファイルをお使いください。",
                     line_no[j],ct_fmt(expected[j]),ct_fmt(mins[j])))
      }
      if(length(mins) %% 720L != 0L)
        fail(sprintf("最後の12時間の区間には %d 行しかありません。各区間に1分間隔の記録が720行ずつあるか確認してください。",length(mins) %% 720L))
    }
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

# 連続した記録ごとに状態を一度だけ判定する。1日分は1,440分、半日分は720分として扱う。
# legacy モードでは LDseparate_aquibin と DAMrestcalcHd の手順に従い、
# 各日の明期どうし、暗期どうしをつないでから睡眠を判定する。
# split モードでは、終日記録から分ごとに判定した状態を保ち、明暗の切り替わりで活動・休息の区間を分ける。
# 除外日を挟む記録は必ず別々に扱う。
calc12 <- function(x, blocks, half, method) {
  width <- if(half==0L) 1440L else 720L
  presplit <- identical(method,"presplit")
  if(presplit && half==0L)ct_stop("24時間の指標を求めるには、分割前の記録が必要です。")
  nday <- sum(lengths(blocks))/(if(presplit)720L else 1440L)
  stopifnot(nday>0,nday==floor(nday))
  parts <- list()
  for(ii in blocks){
    a <- x[ii,,drop=FALSE]
    if(any(!is.finite(a)))ct_stop("読み取れないカウント値があります。全群の記録がそろっている日を選んでください。")
    if(half==0L || presplit){
      # 明期と暗期に分割済みの記録は再分割せず、そのまま DAMrestcalcHd の手順で計算する。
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
    ct_stop("選択した期間または LD の日数が、完全な記録のある日数を超えています。")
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

# 旧形式の result*.csv を読み込む前に、12項目の並び順とチャンネルの列構成を照合する。
read_legacy <- function(f) {
  d <- csv_in(f)
  norm <- function(x)tolower(gsub("[^a-zA-Z0-9]","",gsub("activeity","activity",x,ignore.case=TRUE)))
  if(nrow(d)!=12L || ncol(d)!=33L || !identical(norm(d[[1]]),norm(metrics$legacy)))
    ct_stop(basename(f),"は従来の DAMrestcalc または DAMrestcalcHd の出力形式（12行 × 32チャンネル）と一致しません。")
  raw <- as.matrix(d[,-1,drop=FALSE])
  x <- matrix(suppressWarnings(as.numeric(raw)),12L,32L)
  if(any(is.na(x)&!is.na(raw)) || any(is.infinite(x)))ct_stop("従来形式の表に数値以外の値または無限大が含まれています。")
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
# 1ファイルを1群として、まず32チャンネル全ての指標を求める。
# 群ごとの解析に進む前に、ファイルごとに指定されたチャンネルを除く。
derive <- function(files,source,sets,groups,exclude) {
  if(length(groups)!=length(files)||length(exclude)!=length(files)||anyNA(groups)||
     anyDuplicated(groups)||any(!nzchar(trimws(groups))))ct_stop("各ファイルに異なる群名を付け、除外するチャンネルを指定してください。群名は空欄にできません。")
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
# 再作図では、保存済みの個体別の値を読み込んで統計解析をやり直し、新しいフォルダーに結果を保存する。
read_individual <- function(path){
  x <- csv_in(path)
  if(!identical(names(x),c("section","group","file","channel","days",metrics$key)) ||
     !nrow(x) || anyNA(x[,1:4]) || anyDuplicated(x[,1:4]))ct_stop("dam_auto() が出力した Individuals.csv を選んでください。")
  for(k in names(x)[4:ncol(x)]){
    v <- suppressWarnings(as.numeric(x[[k]]))
    if(any(!is.finite(v)&!is.na(x[[k]])))ct_stop("個体別データの表に数値以外の値があります。")
    x[[k]] <- v
  }
  if(!all(x$channel %in% 1:32)||anyDuplicated(x[c("section","group","channel")])||
     !all(grepl("^[A-Za-z0-9_]+$",x$section)))ct_stop("個体別データのチャンネル番号と対象期間を確認してください。")
  groups <- unique(x$group)
  if(any(vapply(unique(x$section),function(sec)!setequal(groups,x$group[x$section==sec]),logical(1))))
    ct_stop("時間帯によって群の構成が異なります。")
  first <- x[x$section==x$section[1],]
  info <- bind(lapply(groups,function(g) {
    k<-first[first$group==g,]
    data.frame(group=g,file=k$file[1],n=nrow(k),excluded=paste(setdiff(1:32,k$channel),collapse=","),
                kept=paste(k$channel,collapse=","))
  }))
  list(individual=x,channels=info,detail=list())
}

# 独立した2群の両側検定を、指標と時間帯の組み合わせごとに1回ずつ行う。
# 既定では、研究室で使用している Excel の F.TEST、T.TEST の手順に従う。
# 対応のあるデータや反復測定データには、実験計画に合った別のモデルが必要。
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
    # Excel の F.TEST と同様に、どちらか一方の群の分散がゼロの場合は等分散性の検定を行えない。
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
  # 平均値の差と t 値の符号は従来どおり B − A の向きにそろえる。
  # F 値は A 群の分散を B 群の分散で割った値とする。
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

# 1チャンネルを1個体として扱い、時間帯ごとに各指標を個別に検定する。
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
    # Overall では従来の statistic 列と df1 列を使う。
    # 照合しやすいように、Comparisons には t 値と自由度を t 列と df 列に記載する。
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
      # 群名に含まれるハイフンと Tukey の比較名の区切りを混同しないよう、群に番号を振る。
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

# 有意差の表示には計算済みの比較表を使い、作図時には再検定しない。
# https://csdaw.github.io/ggprism/reference/add_pvalue.html
designs <- c("Bar + points","Points","Bar","Box + points","Violin + points")
# 指標名と単位は縦軸に、解析した時間帯はファイル名に記載する。図中にはタイトルや検定名を表示しない。
metric_axis <- function(j,s) {
  unit <- metrics$unit[j]
  if(j %in% c(1,2,4,7))unit <- paste0(unit,if(grepl("24h",s))" / day" else " / 12 h")
  # 組み図で軸ラベルが切れないように、長いラベルは単位の前で改行する。
  paste0(metrics$title[j], if(j %in% c(6L,9L))"\n(" else " (", unit, ")")
}
palette_for <- function(k,colours=NULL) {
  basic <- c("#0072B2","#D55E00","#009376","#B94E8D","#6754A5","#B97E09","#283C4D","#419EA9")
  if(!is.null(colours)){
    if(length(colours)<k)ct_stop("群の数に対して色数が足りません。")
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
  # 重ならない比較の括弧は同じ高さにそろえ、より多くの群をまたぐ括弧はその上に置く。
  a$level <- integer(nrow(a))
  heights <- integer(nrow(fit$channels))
  for(i in seq_len(nrow(a))){
    span <- a$group1[i]:a$group2[i]
    a$level[i] <- max(heights[span])+1L
    heights[span] <- a$level[i]
  }
  a
}
# 文字サイズはポイント単位で指定する。
# ggprism::add_pvalue() の label.size に渡すときにミリメートルに換算する。
figure_options <- function(opt){
  standard <- list(x_pt=9,y_pt=9,title_pt=10.5,star_pt=12,p_pt=8.5,width_pct=100)
  for(key in names(standard))if(is.null(opt[[key]]))opt[[key]] <- standard[[key]]
  opt
}
# 見本の図では、棒1本の幅はパネル幅の 0.61 / 4.12 に相当する。4群未満でもこの比率を保つ。
# 2群のときは棒を少し中央に寄せる。5群以上では群の間隔に合わせて棒の幅を調整する。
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
# 縦軸の範囲は指標の性質、個体ごとの値、誤差棒から決める。比較を示す括弧のために軸の上に余白を確保する。
metric_ticks <- function(j,s,vals,style){
  cap <- if(j %in% c(3L,5L))100 else time_cap(j,s)
  lo <- min(vals)
  hi <- max(vals)
  if(!is.null(cap)){
    if(lo>=-1e-7 && hi<=cap+1e-7)
      return(if(cap==100)seq(0,100,20) else seq(0,cap,length.out=7L))
    warning(s," / ",metrics$key[j],"に想定範囲を超える値があるため、元の値を保ったまま縦軸を広げました。元の表を確認してください。",call.=FALSE)
  }
  # 活動量、活動指数、1回あたりの持続時間など、
  # 上限が一定でない指標では、最大値をカバーする目盛りまで切り上げる。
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
  # 乱数シードを固定するのは横方向の点のずらし方だけ。縦方向には実測値をそのまま使う。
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
    # 縦軸の範囲を変えずに、最上部の目盛りより上にも括弧を描けるようにする。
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
  # 縦軸ラベルの中央を、実際に描画される軸線の中央に合わせる。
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
  # ggplot2 3.4 の guide_axis() には cap 引数がないため、
  # 必要な場合だけ同じ長さの縦軸を手動で描く。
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

# 実行ごとに新しいフォルダーを作成し、元の TXT ファイルと過去の解析結果を残す。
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
  if(!dir.create(out,recursive=TRUE))ct_stop("図の保存先フォルダーを作成できませんでした。")
  first <- TRUE
  for(s in unique(fit$individual$section)){
    which_ids <- opt$ids
    size <- if(nrow(fit$channels)>5L)4L else 6L
    batches <- split(which_ids,ceiling(seq_along(which_ids)/size))
    # 組み図の最終ページが1項目だけなら、そのページを個別の図として使い、重複して保存しない。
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
      if(g$w>48 || g$h>48)ct_stop("群名や比較の表示が図に収まりません。群名を短くするか、表示する比較を減らしてください。統計表は保存済みです。")
      fp <- file.path(out,stem)
      for(ext in c("png","pdf")){
        dev <- if(ext=="png") grDevices::png else if(capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
        tryCatch(ggplot2::ggsave(paste0(fp,".",ext),plot=g$plot,device=dev,width=g$w,height=g$h,
                         units="in",bg="white",dpi=400),
                 error=function(e)ct_stop("次のファイルを出力できませんでした。 ",stem,".",ext," 。統計表は保存済みです。",conditionMessage(e)))
      }
      if(first && preview)tryCatch(print(g$plot),error=function(e)message("Figures フォルダーに保存された図をご覧ください。"))
      first <- FALSE
    }
  }
  invisible(NULL)
}
save_analysis <- function(fit,dir,opt,preview=interactive()){
  if(file.exists(dir) || !dir.create(dir,recursive=TRUE))ct_stop("以前の結果を上書きしないよう、新しい保存先を指定してください。")
  output <- normalizePath(dir,winslash="/")
  cat("\n保存先 ",output,"\n",sep="")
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
  if(nskip)cat("記述統計のみの項目数 ",nskip,"件。理由は Overall の note 列をご覧ください。\n",sep="")
  draw_files(fit,file.path(output,"Figures"),opt,preview)
  cat("解析が完了しました。結果は DAM_metrics.xlsx と Figures にあります。図の形式を変えるには、もう一度 dam_auto() を実行し、Data/Individuals.csv を選んでください。\n")
  if(.Platform$OS.type=="windows" && interactive() && preview)try(shell.exec(normalizePath(output)),silent=TRUE)
  fit$folder <- output
  invisible(fit)
}

# ここでは入力の受け付けと確認だけを行う。指標の計算、統計検定、作図はそれぞれ別の関数が担当する。
# 一括処理では、ファイルパスのベクトルを files に入れ、
# dam_auto(path = files, config = list(...)) を呼び出す。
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

function(path=NULL, config=NULL) {
  scripted <- !is.null(config)
  cfg <- function(k,default=NULL)if(is.null(config[[k]]))default else config[[k]]
  if(!interactive() && !scripted) {
    con <- file("stdin",open="r")
    on.exit(close(con),add=TRUE)
    read <- function(prompt) {
      cat(prompt)
      x <- readLines(con,n=1,warn=FALSE)
      if(!length(x))ct_stop("入力が終了しました。")
      x
    }
  } else read <- base::readline
  ask <- function(title,def=""){
    if(scripted)return(as.character(def))
    txt <- trimws(read(paste0(title,if(nzchar(as.character(def)))paste0(" [",def,"]")," > ")))
    if(toupper(txt)=="Q")ct_stop("終了しました。")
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
      invalid(paste("次の選択肢から選んでください。",paste(choices,collapse=", ")))
    }
  }
  num <- function(title,def,lo,hi){
    repeat{
      x<-ask(title,def)
      if(grepl("^[0-9]+$",x) && as.numeric(x)>=lo && as.numeric(x)<=hi)return(as.integer(x))
      invalid(sprintf("%d～%d の整数を入力してください。",lo,hi))
    }
  }
  size_value <- function(label,def,lo,hi){
    repeat{
      x <- suppressWarnings(as.numeric(ask(label,def)))
      if(length(x)==1L && is.finite(x) && x>=lo && x<=hi)return(x)
      invalid(sprintf("%g～%g の数値を入力してください。小数も使えます。",lo,hi))
    }
  }
  cat("\nDAM 行動解析　24時間・明期・暗期の12指標\n",
      "Enter キーで [ ] 内の値を採用します。終了するには Q を入力してください。Monitor ごとに別の群として扱います。\n",sep="")
  cat("\nステップ 1　Channel_selection.csv、Monitor・lightMonitor・darkMonitor の TXT ファイル、従来の resultMonitor の CSV ファイル、Individuals.csv のいずれかを選んでください。\n")
  if(is.null(path))path <- file.choose()
  if(!length(path)||!all(file.exists(path)) || any(dir.exists(path)))ct_stop("データファイルを選んでください。")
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
    ct_stop("全群で同じ種類の TXT ファイルを使ってください。24時間、明期、暗期のファイルを混在させることはできません。")
  if(anyDuplicated(basename(files)))ct_stop("ファイル名が重複しています。群分けを確認してください。")
  if(!again && !scripted && length(files)>1L){
    cat("検出したファイル（Monitor 番号順）\n")
    for(j in seq_along(files))cat(sprintf("  %d   %s\n",j,basename(files[j])))
    repeat{
      text <- ask("対象から外すファイルの番号（上の一覧の番号を指定。チャンネル番号とは異なります）。すべて解析する場合は 0","0")
      a <- if(text=="0")integer() else clean_ids(text,length(files))
      if(!anyNA(a)&&length(a)<length(files)){
        files <- files[setdiff(seq_along(files),a)]
        break
      }
      invalid("2,4 のようにファイル番号を入力し、少なくとも1ファイルは残してください。")
    }
  }
  for(f in files)cat("  ",basename(f),"\n",sep="")
  needs <- function() names(options_needed)[!vapply(names(options_needed),function(p)
    requireNamespace(p,quietly=TRUE)&&utils::packageVersion(p)>=options_needed[[p]],logical(1))]
  needed <- needs()
  if(length(needed)){
    cat("インストールまたは更新が必要なパッケージ  ",paste(needed,collapse=", "),"\n")
    if(!scripted && choose("これらのパッケージを CRAN からインストールしますか？　Y  インストール　N  終了","Y",c("Y","N"))=="Y")
      utils::install.packages(needed,repos="https://cloud.r-project.org")
    if(length(needs()))ct_stop("表示されたパッケージをインストールまたは更新してから、もう一度 Source をクリックしてください。")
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
    cat("元の個体、チャンネル、解析期間を引き継ぎ、統計解析と作図だけをやり直します。\n")
    print(stats::setNames(fit$channels[,1:3],c("群名","ファイル","個体数")),row.names=FALSE)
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
        cat("ステップ 2　分割済みの",title,"のファイルを検出しました。",span$days,"区間、各720分。",
            on," ～ ",substr(ct_fmt(tt[720]),12,16),"。\n",
            "選択した",title,"のみを対象に、従来の DAMrestcalcHd と同じ方法で区間をつなぎます。区間の間にある12時間の空きは欠測として扱いません。\n",
            "睡眠を連続して判定する場合、LD と DD を分ける場合、または明期と暗期を同時に解析する場合は、元の Monitor の TXT ファイルをお使いください。\n",sep="")
        if(scripted && (cfg("half",1)!=1 || !cfg("part",h+3L) %in% c(1L,h+3L) || cfg("ld_days",ld)!=ld))
          ct_stop("分割済みの TXT で使えるのは、LD の明期か暗期のどちらか一方を対象とする DAMrestcalcHd のみです。他の解析には分割前の記録をお使いください。")
      } else {
        cat("ステップ 2　丸1日分の記録がある日を選びます。記録期間 ",ct_fmt(tt[1])," ～ ",ct_fmt(tail(tt,1)),"。\n",sep="")
        cat("1分につき1行のデータを使い、明期と暗期を各12時間に分けます。DD 中は以前の点灯時刻を区切りの目安としますが、実際には点灯していません。\n")
        repeat{
          on <- gsub("：",":",ask("点灯時刻または基準となる開始時刻",cfg("on","08:00")),fixed=TRUE)
          span <- tryCatch(ct_days(z,on),error=function(e){invalid(conditionMessage(e));NULL})
          if(!is.null(span))break
        }
        off <- (ct_clock(on)+720L)%%1440L
        cat("開始 ",ct_fmt(tt[span$start]),"、消灯時刻または基準の区切り時刻 ",sprintf("%02d:%02d",off%/%60,off%%60),
            "。解析可能な日数 ",span$days,"日。実験計画に合わせて LD の日数を確認してください。\n",sep="")
        ld <- num("記録の開始から何日間が LD ですか？ 全期間が DD の場合は 0",cfg("ld_days",if(is.na(span$ld))"" else span$ld),0L,span$days)
      }
      repeat{
        start <- num(if(pre)"解析を始める区間の番号" else "解析開始日（番号）",cfg("start",1),1,span$days)
        count <- num(if(pre)"続けて解析する区間数（1日につき1区間）" else "何日分を続けて解析しますか？",cfg("days",span$days-start+1L),1,span$days-start+1L)
        days <- seq.int(start,length.out=count)
        policy <- "complete"
        plan <- plan_days(z,on,ld,days,policy)
        if(!is.null(plan$issues)){
          ct_show_issues(plan$issues)
          bad <- plan$dates$day[plan$dates$abnormal]
          cat(if(pre)"異常のある区間の番号　" else "異常のある日の番号　",paste(bad,collapse="、"),"\n",
              if(pre)"C  異常のある12時間の区間を全群から除外し、欠測の前後で睡眠を別々に判定\n" else "C  異常のある日を全群から除外し、欠測の前後で睡眠を別々に判定\n",
              "L  異常のある行も元のカウント値を使い、従来の解析を再現。異常時の 0 だけでは睡眠と判断できません\n",
              "R  期間を選び直す\n",sep="")
          allowed <- if(length(bad)==length(days))c("L","R") else c("C","L","R")
          decision <- choose("異常のある記録をどう扱いますか？",cfg("status",if("C" %in% allowed)"C" else "R"),allowed)
          if(decision=="R"){
            if(scripted)ct_stop("全群で記録がそろっている日がありません。日付を選び直すか、従来の解析を再現する場合は status='L' を明示的に指定してください。")
            next
          }
          if(decision=="L"){
            policy <- "raw"
            plan <- plan_days(z,on,ld,days,policy)
          }
        }
        if(!length(plan$plans))ct_stop("選択期間内に解析に使える完全な記録がありません。")
        day_view <- plan$dates
        day_view$abnormal <- ifelse(day_view$abnormal, "あり", "なし")
        day_view$included <- ifelse(day_view$included, "含める", "除外")
        if (pre) day_view$phase <- ifelse(day_view$phase=="light", "明期", "暗期")
        names(day_view) <- c("日","開始時刻","明暗条件","記録の異常","解析対象",if(pre)c("時間帯","最終記録"))
        print(day_view, row.names=FALSE)
        break
      }
      if(pre){
        sets <- make_tasks(plan,h,"presplit")
        cat(title,"の記録を ",length(plan$rows)%/%720L," 区間分、各12時間ずつ集計します。\n",sep="")
        meta <- c(source="Pre-separated Monitor TXT",sample="1 minute, 32 channels, 720 minutes per half-day",
          onset=on,day_numbers=paste(plan$dates$day[plan$dates$included],collapse=","),
          phase=paste(z[[1]]$phase,"only, based on file prefix and 12 h timestamps"),
          status_policy=if(policy=="raw")"Legacy raw counts including abnormal status. Inspect Status." else "Shared complete half-days only.",
          half_rule="DAMrestcalcHd. Join consecutive selected half-days of the same phase. No second split.",
          sleep="5 min. Initial state rest. Zero lookahead at end. Restart across dropped days.")
      } else {
        part <- choose("集計する時間帯　1  すべて　2  24時間　3  明期と暗期を別々に集計　4  明期のみ　5  暗期のみ",cfg("part",1),1:5)
        phases <- list(0:2,0L,1:2,1L,2L)[[part]]
        method <- "legacy"
        if(any(phases>0)){
          cat("1  従来法。各日の同じ時間帯をつないでから睡眠を判定します。つなぎ目で別々の活動バウトや睡眠バウトが1つになることがあります。\n",
              "2  連続した記録で睡眠を判定し、明暗の切り替わりでバウトを分けます。明期と暗期の睡眠時間の合計が24時間の睡眠時間と一致します。\n",sep="")
          method <- c("legacy","split")[choose("明期・暗期の解析方法",cfg("half",1),1:2)]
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
        ct_stop("元のカウント値に空欄または無効な値があります。全群で記録のそろった日を選んでください。")
      defaults <- tools::file_path_sans_ext(basename(files))
      if(pre)defaults <- sub("^(light|dark)","",defaults,ignore.case=TRUE)
      default_drop <- rep("0",length(files))
      # 3日分のサンプルファイルと内容がバイト単位で一致した場合に限り、以前確定した設定を初期値として使う。
      ref <- c("1999894d349aa44d7e521215a5699eea","891ea35c7ec4fd54a12377d7accda6e7","041328b1e990e17e52aba17a45883eb7","90b86e70fe127a0460313e4901996d73")
      idx <- match(unname(tools::md5sum(files)),ref)
      ok <- !is.na(idx)
      if(is.null(chosen_qc)&&any(ok)){
        defaults[ok] <- c("CS-H","IR-MTK","KENKEN","OOGIMI")[idx[ok]]
        default_drop[ok] <- c("3,5,19,23,28,32","3-8,12,17,26-27","12,14-16,21,23-24,29","1-24,32")[idx[ok]]
        cat("以前の3日間の LD データと一致したため、当時の除外リストを初期値にしました。内容を確認してください。\n")
      }
    } else {
      z <- lapply(files,read_legacy)
      prefix <- tolower(basename(files[1]))
      def <- if(grepl("^resultlight",prefix))2L else if(grepl("^resultdark",prefix))3L else 1L
      part <- choose("従来の表の対象期間　1  24時間　2  明期　3  暗期　4  その他の12時間",cfg("old_phase",def),1:4)
      day_n <- num("元の表は何日分のデータから作成しましたか？ 不明の場合は 0",cfg("days",0),0,9999)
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
    if(length(groups)!=length(files)||length(exclude)!=length(files))ct_stop("各群の名前と除外するチャンネルを指定してください。")
    repeat{
      if (!is.null(chosen_qc)) cat("\nステップ 3　Channel_selection.csv の群名と除外チャンネルを使います。\n") else cat("\nステップ 3　ファイルごとに除外するチャンネルを指定してください。例 2,5,10-12。すべて残す場合は 0 を入力します。\n")
      if(is.null(chosen_qc))for(j in seq_along(files)){
        cat("\n[",j,"/",length(files),"]  ",basename(files[j]),"\n",sep="")
        if(!from_csv){
          sample <- z[[j]]$x[plan$rows,,drop=FALSE]
          quiet <- ct_quiet(sample)
          ending <- setdiff(ct_quiet(tail(sample,720)),quiet)
          if(length(quiet))cat("有効な記録がすべて 0 のチャンネル（要確認）  ",paste(quiet,collapse=","),"\n")
          if(length(ending))cat("最後の12時間の有効な記録がすべて 0 のチャンネル（要確認）  ",paste(ending,collapse=","),"\n")
        }
        repeat{
          g <- ask("凡例に表示する群名",groups[j])
          if(nzchar(g)&&!g %in% c(groups[seq_len(j-1L)],"NA","NaN")&&!grepl("^[0-9]+([,，、 -][0-9]+)+$",g))break
          invalid("他の群と重複しない群名を入力してください。除外するチャンネルは次の項目で指定します。")
        }
        groups[j]<-g
        repeat{
          s <- ask(paste0(g,"で除外するチャンネル"),exclude[j])
          drop <- clean_ids(s)
          if(!anyNA(drop)&&length(drop)<32L)break
          invalid("1～32 のチャンネル番号または範囲を入力し、少なくとも1チャンネルは残してください。")
        }
        exclude[j] <- s
        cat("残すチャンネル数 ",32-length(drop),"チャンネル\n",sep="")
      }
      print(stats::setNames(data.frame(file=basename(files),group=groups,excluded=exclude,n=lengths(lapply(exclude,keep_ids))),c("ファイル","群名","除外チャンネル","個体数")),row.names=FALSE)
      if(choose("この群分けでよろしいですか？ N で修正","Y",c("Y","N"))=="Y")break
      chosen_qc <- NULL
    }
    fit <- derive(files,z,sets,groups,exclude)
    fit$meta <- meta
    if(!from_csv){fit$dates<-plan$dates;fit$issues<-plan$issues}
  }
  cat("\nステップ 4　時間帯ごとに12項目を集計します。標本数は測定日数にかかわらず、解析に含めた個体数です。\n")
  k <- length(groups)
  t_mode <- "auto"
  if(k==2L){
    cat("独立した2群を両側 t 検定で比較します。指標と時間帯ごとに検定を行います。\n",
        "1  自動選択。両側 F 検定で p < 0.05 なら Welch、p ≥ 0.05 なら Student\n",
        "2  常に Welch の t 検定を使用（等分散を仮定しない）\n",
        "3  常に Student の t 検定を使用（等分散を仮定）\n",sep="")
    modes <- c("auto","welch","student")
    default <- tolower(as.character(cfg("ttest","auto")))
    if(default %in% modes) default <- match(default,modes)
    selected <- choose("検定方法",default,1:3)
    t_mode <- modes[selected]
    if(scripted && is.numeric(config$ttest))
      message("バージョン 1.2 以降の選択肢は 1 自動、2 Welch、3 Student です。今回の設定 ",t_mode,"。")
  }
  if(k>=3L)cat("一元配置分散分析の後、Tukey の HSD 検定ですべての群の組み合わせを比較します。図には調整済みの p 値を使います。\n")
  if(k==1L)cat("1群のみのため、記述統計だけを出力します。\n")
  fit <- summarise_all(fit,t_mode)
  if(k==2L){
    cat("検定方法別の件数（全指標・全時間帯の合計）\n")
    methods <- table(fit$test$method)
    names(methods) <- vapply(names(methods), function(x)
      switch(x, "Not tested"="検定なし", "Student t"="Student の t 検定", "Welch t"="Welch の t 検定", x), character(1))
    print(methods)
    cat("有意差の表示には Comparisons の p 列の値（両側 t 検定）を使います。\n")
    if(t_mode=="auto")cat("F_p は検定方法の選択に使います。F 検定ができない場合は記述統計だけを出力します。詳細は note 列をご覧ください。\n")
  }
  print(stats::setNames(data.frame(id=metrics$id, name=c("総活動量","覚醒時間","覚醒時間の割合","睡眠時間","睡眠時間の割合","覚醒時活動指数","活動バウト数","活動バウトの平均持続時間","活動バウトあたりの平均活動量","最長活動バウトの持続時間","睡眠バウトの平均持続時間","最長睡眠バウトの持続時間"), key=metrics$key),c("番号","指標名","キー")),row.names=FALSE)
  repeat{
    pick <- toupper(ask("作図する指標　A  すべて　T  従来の7項目　0  表のみ　番号指定も可（例 1,4,7-9）",
                       paste(cfg("ids","A"),collapse=",")))
    ids <- if(pick=="A")1:12 else if(pick=="T")old7 else clean_ids(pick,12)
    if(!anyNA(ids))break
    invalid("A、T、0 または 1～12 の指標番号を入力してください。")
  }
  opt <- list(ids=ids,style=1L,sig=4L,numbers=FALSE,scope=1L,layout=1L,ttest=t_mode,colours=config$colours)
  if(length(ids)){
    cat("\nステップ 5　グラフの種類を選択\n",
      "1  棒グラフ＋個体別データ　2  散布図　3  棒グラフ（いずれも平均値 ± SEM を表示）\n",
      "4  箱ひげ図＋個体別データ　5  バイオリンプロット＋箱ひげ図＋個体別データ（中央値と四分位数を表示）\n",sep="")
    opt$style <- choose("グラフの番号",cfg("style",1),1:5)
    if(k>=2L){
      cat("有意差の記号　*** p < 0.001　** p < 0.01　* p < 0.05　. p < 0.1　それ以外は ns\n")
      opt$sig <- choose("1  ns を含めて表示　2  ns のみ非表示（点は残す）　3  p < 0.05 のみ表示　4  表示なし",cfg("sig",2),1:4)
      if(opt$sig!=4L){
        opt$numbers <- choose("表示形式　1  記号　2  p 値",cfg("label",1),1:2)==2L
        if(k>2L)opt$scope <- choose("図に示す比較　1  すべての組み合わせ　2  最初の群との比較のみ",cfg("scope",if(k>5)2 else 1),1:2)
      }
    }
    opt$layout <- choose("出力形式　1  1枚にまとめる　2  項目ごとに作図　3  両方",cfg("layout",1),1:3)
    cat("\nステップ 6　文字サイズと棒の幅を設定（選択した図に共通）\n",
        "文字サイズの単位は pt です。2群または3群の場合は、棒の幅、エラーバーの横幅、個体別データの横方向の広がりを自動で狭めます。\n",
        "縦軸の上限を自動で表示します。覚醒・睡眠時間は12時間または24時間、割合は100%を上限とし、他の指標はデータに合わせます。\n",sep="")
    preset <- choose("表示設定　1  標準　2  大きめ　3  文字サイズと棒の幅を指定",cfg("preset",1),1:3)
    opt <- figure_options(opt)
    if(preset==2L){
      opt$x_pt <- 12; opt$y_pt <- 12; opt$title_pt <- 14
      opt$star_pt <- 18; opt$p_pt <- 11
    }
    adjust <- function(key,label,lo=6,hi=22){
      if(preset==3L || !is.null(config[[key]])) opt[[key]] <<- size_value(label,cfg(key,opt[[key]]),lo,hi)
    }
    adjust("x_pt","横軸の群名と個体数の文字サイズ（6～22 pt）")
    adjust("y_pt","縦軸の目盛りの文字サイズ（6～22 pt）")
    adjust("title_pt","縦軸の指標名と単位の文字サイズ（6～22 pt）")
    if(opt$sig!=4L){
      if(opt$numbers)adjust("p_pt","p 値の文字サイズ（6～22 pt）")
      else adjust("star_pt","有意差の記号（星印、点、ns）の文字サイズ（6～30 pt）",6,30)
    }
    adjust("width_pct","自動設定を基準とした棒の幅（60～130%、100 で自動設定と同じ幅）",60,130)
    cat(sprintf("群名 %g pt、目盛り %g pt、縦軸ラベル %g pt、棒の幅 %g%%。",opt$x_pt,opt$y_pt,opt$title_pt,opt$width_pct))
    if(opt$sig!=4L)cat(sprintf("有意差の表示は %g pt です。",if(opt$numbers)opt$p_pt else opt$star_pt))
    cat("\n")
  }
  parent <- if(again && basename(dirname(files[1]))=="Data") dirname(dirname(files[1])) else dirname(files[1])
  folder <- cfg("out",new_dir(parent))
  save_analysis(fit,folder,opt,preview=cfg("preview",interactive() && !scripted))
}
})
message("dam_auto() 1.8 を読み込みました。すべての図に縦軸の上限を表示します。解析を始めるには dam_auto() を実行してください。")
