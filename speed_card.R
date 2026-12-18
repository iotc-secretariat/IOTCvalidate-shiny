# Adapt only the legacy speed paragraph. Leave the embedded workbook data untouched.
speed_card <- function(path) {
  con <- file(path, "r+b")
  on.exit(close(con))
  offset <- max(0, file.size(path) - 65536)
  seek(con, offset, rw="read")
  bytes <- readBin(con, "raw", 65536)
  start <- grepRaw('<p id="speed-link">', bytes, fixed=TRUE)
  if (!length(start)) return(invisible(FALSE))
  tail <- rawToChar(bytes[start[1]:length(bytes)])
  pattern <- '^<p id="speed-link"><a href="speed.html"><strong>Vessel speed</strong> [|] ([0-9]+) legs [|] ([0-9]+ over [0-9.]+ knots) [|] ([0-9]+ time conflicts) [|] Open report &rarr;</a></p>'
  parts <- regmatches(tail,regexec(pattern,tail,useBytes=TRUE))[[1]]
  if (!length(parts)) return(invisible(FALSE))
  card <- paste0(
    '<a id="speed-link" class="overview-card evidence-report-link" href="speed.html">',
    '<span>Vessel speed</span><strong>',format(as.numeric(parts[2]),big.mark=",",scientific=FALSE),
    if(parts[2]=="1") ' leg' else ' legs','</strong>',
    '<small class="overview-action"><span>Open report</span><span aria-hidden="true">&rarr;</span></small>',
    '<small>',parts[3],' &middot; ',parts[4],'</small></a>')
  tail <- sub(parts[1],card,tail,fixed=TRUE,useBytes=TRUE)
  tail <- sub("document.querySelector('#report-overview')?.append(speed)",
              "(document.querySelector('#report-overview .evidence-report-links') || document.querySelector('#report-overview'))?.append(speed)",
              tail,fixed=TRUE,useBytes=TRUE)
  seek(con,offset+start[1]-1,rw="write")
  writeBin(charToRaw(tail),con)
  invisible(TRUE)
}
