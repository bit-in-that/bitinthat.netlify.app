# Player jumper badges built from the 18 club shield SVGs in assets/badges/ plus
# shared SVG digit glyphs (0-9). Every page that shows badges calls badge_defs()
# once, then renders each player badge with badge_html() or badge_tag().

BADGE_COLOURS <- c(
  CD_T10   = "#f2a900",
  CD_T20   = "#fdbe57",
  CD_T30   = "#ffffff",
  CD_T40   = "#ffffff",
  CD_T50   = "#cc2031",
  CD_T60   = "#ffffff",
  CD_T70   = "#1c3c63",
  CD_T80   = "#fbbf15",
  CD_T90   = "#cc2031",
  CD_T100  = "#ffffff",
  CD_T110  = "#ffffff",
  CD_T120  = "#fed102",
  CD_T130  = "#ffffff",
  CD_T140  = "#ffffff",
  CD_T150  = "#f2a900",
  CD_T160  = "#ffffff",
  CD_T1000 = "#ffe600",
  CD_T1010 = "#1f272e"
)

# Each club's line on a chart of several players (assets/bf-ticker.js): its main colour, and
# the one the dark theme draws instead when the main is too dark to see there (the club's
# other colour, or a lighter shade of its main where the other is white or another club's main).
CLUB_LINES <- list(
  CD_T10   = c("#002b5c", "#e21937"), # Adelaide
  CD_T20   = c("#a30046", "#fdbe57"), # Brisbane
  CD_T30   = c("#0e1e2d", "#7fa3d9"), # Carlton
  CD_T40   = c("#000000", "#ffffff"), # Collingwood
  CD_T50   = c("#cc2031", "#000000"), # Essendon
  CD_T60   = c("#2a1a54", "#9b7fe0"), # Fremantle
  CD_T70   = c("#1c3c63", "#ffffff"), # Geelong
  CD_T80   = c("#4d2004", "#fbbf15"), # Hawthorn
  CD_T90   = c("#0f1131", "#8a97e6"), # Melbourne
  CD_T100  = c("#013b9f", "#4f86f7"), # North Melbourne
  CD_T110  = c("#008aab", "#000000"), # Port Adelaide
  CD_T120  = c("#000000", "#fed102"), # Richmond
  CD_T130  = c("#ed0f05", "#000000"), # St Kilda
  CD_T140  = c("#014896", "#c70136"), # Western Bulldogs
  CD_T150  = c("#002654", "#f2a900"), # West Coast
  CD_T160  = c("#ed171f", "#ffffff"), # Sydney
  CD_T1000 = c("#c8102e", "#ffe600"), # Gold Coast
  CD_T1010 = c("#f15c22", "#384752")  # GWS
)

# Digit glyph outlines and font metrics from BIT's jumper badges, drawn in a
# 658.43 x 920.64 shield viewBox at scale (0.36826, -0.44191) centred at (315.887, 510.954).
BADGE_DIGITS <- list(
  "0" = list(min_x = 16,  max_x = 746, min_y = -12, max_y = 712, adv = 762,
             d = "M381 -12C592 -12 746 141 746 350C746 559 592 712 381 712C170 712 16 559 16 350C16 141 170 -12 381 -12ZM381 298C346 298 320 325 320 360C320 395 346 422 381 422C416 422 442 395 442 360C442 325 416 298 381 298Z"),
  "1" = list(min_x = 28,  max_x = 334, min_y = 0,   max_y = 728, adv = 362,
             d = "M28 0H334V728L28 595Z"),
  "2" = list(min_x = 2,   max_x = 628, min_y = 0,   max_y = 712, adv = 660,
             d = "M41 249V0H628V256H459C569 293 630 375 628 481C625 621 512 712 329 712C175 712 63 645 2 520L164 432C181 451 203 462 224 462C253 462 271 442 271 411C271 339 175 273 41 249Z"),
  "3" = list(min_x = -1,  max_x = 636, min_y = -12, max_y = 700, adv = 649,
             d = "M311 -12C506 -12 634 89 634 243C634 348 575 425 476 453L636 700H85V480H255L171 374C222 378 256 355 256 318C256 287 233 265 201 265C184 265 165 271 143 285L-1 142C66 42 175 -12 311 -12Z"),
  "4" = list(min_x = 22,  max_x = 684, min_y = 0,   max_y = 700, adv = 704,
             d = "M312 0H608V121H684V357H608V700H297L22 367V121H312ZM214 348 312 470V350Z"),
  "5" = list(min_x = -7,  max_x = 628, min_y = -12, max_y = 700, adv = 642,
             d = "M313 -12C504 -12 628 87 628 237C628 380 509 469 325 469L331 495H578V700H117L82 395C184 391 248 362 248 320C248 296 227 277 199 277C183 277 166 283 149 295L-7 142C72 38 178 -12 313 -12Z"),
  "6" = list(min_x = 8,   max_x = 734, min_y = -12, max_y = 700, adv = 742,
             d = "M377 -12C586 -12 734 106 734 280C734 433 614 538 452 531L565 700H220L72 489C28 425 8 357 8 291C8 115 160 -12 377 -12ZM366 239C332 239 306 264 306 297C306 330 332 355 366 355C400 355 426 330 426 297C426 264 400 239 366 239Z"),
  "7" = list(min_x = 22,  max_x = 642, min_y = 0,   max_y = 700, adv = 664,
             d = "M22 0H352L642 700H30V458H229Z"),
  "8" = list(min_x = 18,  max_x = 707, min_y = -12, max_y = 712, adv = 725,
             d = "M366 -12C574 -12 707 71 707 202C707 270 676 322 614 354C656 383 678 428 678 489C678 618 550 712 363 712C176 712 48 617 48 488C48 428 69 383 108 354C48 323 18 273 18 206C18 73 153 -12 366 -12ZM363 166C330 166 306 190 306 223C306 256 330 280 363 280C396 280 420 256 420 223C420 190 396 166 363 166ZM362 419C331 419 309 441 309 472C309 503 331 525 362 525C393 525 415 503 415 472C415 441 393 419 362 419Z"),
  "9" = list(min_x = 9,   max_x = 735, min_y = 0,   max_y = 712, adv = 744,
             d = "M366 712C157 712 9 594 9 420C9 267 129 162 291 169L178 0H523L671 211C715 275 735 343 735 409C735 585 583 712 366 712ZM377 461C411 461 437 436 437 403C437 370 411 345 377 345C343 345 317 370 317 403C317 436 343 461 377 461Z")
)

badge_defs <- function() {
  paths <- vapply(names(BADGE_DIGITS), function(d) {
    sprintf('<path id="bf-d-%s" d="%s"/>', d, BADGE_DIGITS[[d]]$d)
  }, character(1))
  htmltools::HTML(paste0(
    '<svg class="bf-badge-defs" xmlns="http://www.w3.org/2000/svg" aria-hidden="true" focusable="false"><defs>',
    paste(paths, collapse = ""),
    '</defs></svg>'
  ))
}

badge_number_svg <- function(num_str, fill) {
  chars <- strsplit(as.character(as.integer(num_str)), "", fixed = TRUE)[[1]]
  x_off <- 0
  min_x <- Inf
  max_x <- -Inf
  min_y <- Inf
  max_y <- -Inf
  uses <- character(length(chars))
  for (i in seq_along(chars)) {
    g <- BADGE_DIGITS[[chars[i]]]
    min_x <- min(min_x, x_off + g$min_x)
    max_x <- max(max_x, x_off + g$max_x)
    min_y <- min(min_y, g$min_y)
    max_y <- max(max_y, g$max_y)
    uses[i] <- if (x_off == 0) {
      sprintf('<use href="#bf-d-%s"/>', chars[i])
    } else {
      sprintf('<use href="#bf-d-%s" x="%g"/>', chars[i], x_off)
    }
    x_off <- x_off + g$adv
  }
  tx <- 315.887 - 0.36826 * (min_x + max_x) / 2
  ty <- 510.954 + 0.44191 * (min_y + max_y) / 2
  sprintf(
    '<svg class="bf-badge-num" viewBox="0 0 658.43 920.64" fill="%s" aria-hidden="true"><g transform="matrix(0.36826 0 0 -0.44191 %.3f %.3f)">%s</g></svg>',
    fill, tx, ty, paste(uses, collapse = "")
  )
}

badge_html_one <- function(key, lazy = FALSE, prefix = "../assets/badges") {
  club <- sub("_[^_]+$", "", key)
  suffix <- sub("^.*_", "", key)
  fill <- unname(BADGE_COLOURS[club])
  if (is.na(fill)) stop("Unknown badge club: ", club)
  lazy_attr <- if (isTRUE(lazy)) ' loading="lazy"' else ""
  img_html <- sprintf('<img src="%s/%s.svg" alt=""%s width="20" height="28">', prefix, club, lazy_attr)
  num_html <- if (suffix == "blank") "" else badge_number_svg(suffix, fill)
  sprintf('<span class="bf-badge">%s%s</span>', img_html, num_html)
}

badge_html <- function(key, lazy = FALSE, prefix = "../assets/badges") {
  vapply(key, badge_html_one, character(1), lazy = lazy, prefix = prefix, USE.NAMES = FALSE)
}

badge_tag <- function(key, lazy = FALSE, prefix = "../assets/badges") {
  htmltools::HTML(badge_html(key, lazy = lazy, prefix = prefix))
}
