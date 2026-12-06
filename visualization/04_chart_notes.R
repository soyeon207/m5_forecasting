# Preserve the original editorial text in a document paired with the images.
esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}
stopifnot(length(figure_index) > 0L, identical(names(figure_index), names(figure_drawers)))
toc <- vapply(figure_index, function(m) paste0(
  '<tr><td><a href="#', m$id, '">', m$id, '.png</a></td><td>', esc(m$title), '</td></tr>'), character(1))
cards <- vapply(figure_index, function(m) {
  panels <- m$panel_titles[nzchar(m$panel_titles)]
  paste0('<article id="', m$id, '"><h2>', m$id, '.png</h2>',
    '<a href="figures/', m$id, '.png"><img src="figures/', m$id, '.png" alt="', m$id, ' — 제목 없는 차트"></a>',
    '<dl><dt>제목·핵심 메시지</dt><dd>', esc(m$title), '</dd>',
    '<dt>설명·대상·기간</dt><dd>', esc(m$subtitle), '</dd>',
    '<dt>한계·주석·문구</dt><dd>', esc(m$footnote), '</dd>',
    if (length(panels)) paste0('<dt>패널 제목</dt><dd>', paste(esc(panels), collapse = '<br>'), '</dd>') else '',
    '<dt>근거 파일</dt><dd>', esc(m$sources), '</dd></dl></article>')
}, character(1))
style <- 'body{margin:0;background:#f3f5f7;color:#182a3b;font-family:"Apple SD Gothic Neo","Malgun Gothic",sans-serif;line-height:1.65}main{max-width:1080px;margin:auto;padding:32px 24px 60px}h1{font-size:28px}h2{font-size:20px;overflow-wrap:anywhere}a{color:#2864a7}header,article{padding:24px 30px;background:white;border:1px solid #dce3e9;border-radius:12px;margin-bottom:24px}article img{display:block;width:100%;height:auto}table{border-collapse:collapse;width:100%;font-size:14px}th,td{padding:10px;text-align:left;border-bottom:1px solid #dce3e9}td:first-child{white-space:nowrap}dt{font-weight:700;color:#2864a7;margin-top:15px}dd{margin:3px 0 0;overflow-wrap:anywhere}.scroll{overflow:auto}.small{font-size:14px;color:#647383}@media print{body{background:white}main{padding:0}article{break-before:page;border:0;padding:0}article img{max-height:58vh;object-fit:contain}}'
document <- paste0('<!doctype html><html lang="ko"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>차트별 제목·설명·한계 문구</title><style>',style,'</style></head><body><main><header>',
  '<h1>차트별 제목·설명·한계 문구</h1>',
  '<p>원본 이미지와 R 시연 화면에는 그래프만 표시합니다. 이미지의 제목·설명·한계 문구를 파일명별로 대응시켰으며, 기존 차트에서 분리한 문구도 그대로 보존했습니다.</p>',
  '<p>축 이름·단위·수치·상품명·범례는 그래프를 읽는 데 필요한 표시로 유지했습니다. 평균, 목표 95%, 발주·입고·품절 표시는 범례로 확인할 수 있습니다. 기존 패널의 지표명은 축 이름으로 표시합니다.</p>',
  '<p class="small">분석 결과: ',esc(SOURCE),' · 문서 작성: ',format(Sys.time(), "%Y-%m-%d", tz = "Asia/Seoul"),'</p>',
  '<div class="scroll"><table><thead><tr><th>이미지 파일</th><th>제목·핵심 메시지</th></tr></thead><tbody>',
  paste(toc,collapse=''),'</tbody></table></div></header>',paste(cards,collapse=''),'</main></body></html>')
writeLines(document, file.path(OUT, "chart_notes.html"), useBytes = TRUE)
message("이미지별 문구 대응 문서 생성: ", file.path(OUT, "chart_notes.html"))
