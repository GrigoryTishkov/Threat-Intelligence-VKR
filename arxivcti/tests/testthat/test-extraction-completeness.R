testthat::test_that("standalone code, list items and equations are preserved without duplicating paragraphs", {
 html <- '<article class="ltx_document"><h1 class="ltx_title_document">Title</h1><section><h2 class="ltx_title_section">1 Method</h2><p class="ltx_p">Existing paragraph.</p><ul><li class="ltx_item"><p class="ltx_p">Wrapped list paragraph.</p></li><li class="ltx_item">Standalone list entry.</li></ul><span class="ltx_inline-item">Inline list entry.</span><div class="ltx_listing"><div class="ltx_listingline">call_one();</div><div class="ltx_listingline">call_two();</div></div><div class="ltx_equationgroup"><div class="ltx_equation"><math alttext="x = y + 1"></math></div></div></section></article>'
 f <- tempfile(fileext=".html"); writeLines(html,f); on.exit(unlink(f))
 fr <- parse_arxiv_html(f)$fragments
 testthat::expect_equal(sum(fr$text=="Wrapped list paragraph."),1L)
 testthat::expect_true(all(c("Standalone list entry.","Inline list entry.") %in% fr$text))
 testthat::expect_equal(fr$text[fr$kind=="code"], "call_one();\ncall_two();")
 testthat::expect_equal(fr$text[fr$kind=="equation"], "x = y + 1")
})
testthat::test_that("annotation links refer to the exact version and escape article text", {
 fr <- data.frame(position=7L, section="Method", kind="paragraph", text="<script>bad()</script>")
 h <- as.character(ann_text_ui(fr,list(arxiv_id="2603.10056",version=1L)))
 testthat::expect_match(h,"https://arxiv.org/html/2603.10056v1",fixed=TRUE)
 testthat::expect_match(h,"https://arxiv.org/pdf/2603.10056v1",fixed=TRUE)
 testthat::expect_match(h,"&lt;script&gt;",fixed=TRUE)
 testthat::expect_match(h,'data-pos="7"',fixed=TRUE)
})
