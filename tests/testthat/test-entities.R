test_parsed_text <- function(input, output, index = 2, ...) {
  parsed <- marquee_parse(input, ...)
  expect_equal(parsed$text[index], output)
}

test_that("HTML entities work", {
  # test some commonly used symbols
  test_parsed_text("&gt;", ">")
  test_parsed_text("&lt;", "<")
  test_parsed_text("&amp;", "&")
  test_parsed_text("&copy;", "©")
  test_parsed_text("&trade;", "™")
  test_parsed_text("&nbsp;", "\u00A0")

  # test symbols outside the 16-bit Unicode code points
  test_parsed_text("&afr;", "\uD835\uDD1E")
  test_parsed_text("&bfr;", "\uD835\uDD1F")
  test_parsed_text("&cfr;", "\uD835\uDD20")
  
  # test entity at beginning of longer string
  test_parsed_text("&gt; abcd efgh", "> abcd efgh")
  # test entity at end of longer string
  test_parsed_text("abcd efgh &gt;", "abcd efgh >")
  
  # entities get parsed regardless of whether html is ignored or not
  test_parsed_text("&gt;<br>", ">", ignore_html = TRUE)
  test_parsed_text("&gt;<br>", "><br>", ignore_html = FALSE)
})

test_that("numeric HTML entities work", {
  # decimal entities (ASCII, leading zeros, BMP, astral plane)
  test_parsed_text("&#65;", "A")
  test_parsed_text("&#0000065;", "A")
  test_parsed_text("&#169;", "©")
  test_parsed_text("&#8364;", "€")
  test_parsed_text("&#120094;", "\U0001D51E")
  test_parsed_text("&#1114111;", "\U0010FFFF")

  # hexadecimal entities (lowercase/uppercase x and hex digits, astral plane)
  test_parsed_text("&#x41;", "A")
  test_parsed_text("&#X41;", "A")
  test_parsed_text("&#x000041;", "A")
  test_parsed_text("&#xa9;", "©")
  test_parsed_text("&#X20AC;", "€")
  test_parsed_text("&#x1d51e;", "\U0001D51E")
  test_parsed_text("&#x10FFFF;", "\U0010FFFF")

  # invalid Unicode scalar values map to U+FFFD per CommonMark
  test_parsed_text("&#0;", "\uFFFD")
  test_parsed_text("&#x0;", "\uFFFD")
  test_parsed_text("&#55296;", "\uFFFD")
  test_parsed_text("&#xDFFF;", "\uFFFD")
  test_parsed_text("&#1114112;", "\uFFFD")
  test_parsed_text("&#9999999;", "\uFFFD")
  test_parsed_text("&#xFFFFFF;", "\uFFFD")

  # overlong digit sequences are not CommonMark numeric entities (stay literal)
  test_parsed_text("&#99999999999;", "&#99999999999;")
  test_parsed_text("&#x1234567;", "&#x1234567;")

  # combined in text and in marquee_grob()
  test_parsed_text("&#65; &#x42; &#X43;", "A B C")
  expect_identical(
    marquee_grob("&#65; &#x42; &#X43;", name = "test"),
    marquee_grob("A B C", name = "test")
  )
})
