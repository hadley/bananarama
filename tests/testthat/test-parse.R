test_that("parse_defaults handles missing defaults", {
  result <- parse_defaults(NULL)
  expect_equal(result$model, "gemini-3.1-flash-image-preview")
  expect_null(result$style)
  expect_equal(result$`aspect-ratio`, "16:9")
  expect_equal(result$resolution, "1K")
})

test_that("parse_defaults extracts values from named list", {
  defaults <- list(
    style = "chunky gouache",
    `aspect-ratio` = "16:9",
    resolution = "2K",
    model = "gemini-3-pro-image"
  )
  result <- parse_defaults(defaults)
  expect_equal(result$model, "gemini-3-pro-image")
  expect_equal(result$style, "chunky gouache")
  expect_equal(result$`aspect-ratio`, "16:9")
  expect_equal(result$resolution, "2K")
})

test_that("parse_image errors on missing name", {
  expect_error(parse_image(list(description = "A picture"), list()), "name")
})

test_that("parse_image errors on missing description", {
  defaults <- parse_defaults(NULL)
  expect_error(parse_image(list(name = "test"), defaults), "description")
})

test_that("parse_image uses description from defaults", {
  defaults <- parse_defaults(list(description = "default desc"))
  result <- parse_image(list(name = "test", style = "watercolor"), defaults)
  expect_equal(result$description, "default desc")

  result <- parse_image(
    list(name = "test", description = "custom desc"),
    defaults
  )
  expect_equal(result$description, "custom desc")
})

test_that("parse_image merges defaults with overrides", {
  defaults <- list(
    model = "gemini-3.1-flash-lite-image",
    style = "default style",
    `aspect-ratio` = "16:9",
    resolution = "1K",
    n = 1L
  )

  result <- parse_image(list(name = "img1", description = "desc1"), defaults)
  expect_equal(result$model, "gemini-3.1-flash-lite-image")
  expect_equal(result$style, "default style")
  expect_equal(result$`aspect-ratio`, "16:9")

  result <- parse_image(
    list(name = "img2", description = "desc2", `aspect-ratio` = "1:1"),
    defaults
  )
  expect_equal(result$style, "default style")
  expect_equal(result$`aspect-ratio`, "1:1")

  result <- parse_image(
    list(
      name = "img3",
      description = "desc3",
      model = "gemini-3-pro-image"
    ),
    defaults
  )
  expect_equal(result$model, "gemini-3-pro-image")
})

test_that("parse_image errors on unsupported model", {
  defaults <- parse_defaults(NULL)
  img <- list(name = "test", description = "desc", model = "dall-e-3")
  expect_error(parse_image(img, defaults), "unsupported")
})

test_that("parse_image looks up provider from model", {
  defaults <- parse_defaults(NULL)
  result <- parse_image(list(name = "test", description = "desc"), defaults)
  expect_equal(result$provider, "gemini")

  result <- parse_image(
    list(name = "test", description = "desc", model = "gpt-image-2.5-flare"),
    defaults
  )
  expect_equal(result$provider, "openai")
})

test_that("parse_image warns and drops seed for OpenAI models", {
  defaults <- parse_defaults(NULL)
  img <- list(
    name = "test",
    description = "desc",
    model = "gpt-image-2.5-flare",
    seed = 42
  )
  expect_warning(result <- parse_image(img, defaults), "seed")
  expect_null(result$seed)
})

test_that("parse_image uses force from defaults and overrides", {
  defaults <- parse_defaults(NULL)
  result <- parse_image(list(name = "test", description = "desc"), defaults)
  expect_false(result$force)

  defaults <- parse_defaults(list(force = TRUE))
  result <- parse_image(list(name = "test", description = "desc"), defaults)
  expect_true(result$force)

  result <- parse_image(
    list(name = "test", description = "desc", force = FALSE),
    defaults
  )
  expect_false(result$force)
})

test_that("parse_image uses seed from defaults and overrides", {
  defaults <- parse_defaults(NULL)
  result <- parse_image(list(name = "test", description = "desc"), defaults)
  expect_null(result$seed)

  defaults <- parse_defaults(list(seed = 42))
  result <- parse_image(list(name = "test", description = "desc"), defaults)
  expect_equal(result$seed, 42)

  result <- parse_image(
    list(name = "test", description = "desc", seed = 99),
    defaults
  )
  expect_equal(result$seed, 99)
})

test_that("parse_image errors on invalid aspect-ratio", {
  defaults <- parse_defaults(NULL)
  img <- list(name = "test", description = "desc", `aspect-ratio` = "5:3")
  expect_snapshot(parse_image(img, defaults), error = TRUE)
})

test_that("parse_image errors on invalid resolution", {
  defaults <- parse_defaults(NULL)
  img <- list(name = "test", description = "desc", resolution = "3K")
  expect_snapshot(parse_image(img, defaults), error = TRUE)
})

test_that("parse_image only allows 8K with gemini-nano-banana-3", {
  defaults <- parse_defaults(NULL)

  img <- list(name = "test", description = "desc", resolution = "8K")
  expect_snapshot(parse_image(img, defaults), error = TRUE)

  img$model <- "gemini-nano-banana-3"
  result <- parse_image(img, defaults)
  expect_equal(result$resolution, "8K")
  expect_equal(result$provider, "gemini")
})

test_that("parse_image parses a simple sequence", {
  defaults <- parse_defaults(NULL)
  img <- list(
    name = "seq",
    sequence = list(
      list(name = "base", description = "A scene"),
      list(
        name = "night",
        description = "Make it night",
        `aspect-ratio` = "3:2"
      )
    )
  )

  result <- parse_image(img, defaults)

  expect_null(result$description)
  expect_equal(result$n, 1L)
  expect_length(result$sequence, 2)

  step1 <- result$sequence[[1]]
  expect_equal(step1$full_name, "seq-base")
  expect_equal(step1$description, "A scene")
  expect_equal(step1$`aspect-ratio`, "16:9")
  expect_null(step1$sequence)

  step2 <- result$sequence[[2]]
  expect_equal(step2$full_name, "seq-night")
  expect_equal(step2$`aspect-ratio`, "3:2")
})

test_that("parse_image parses nested sequences with cascading overrides", {
  defaults <- parse_defaults(list(style = "gouache"))
  img <- list(
    name = "seq",
    sequence = list(
      list(
        name = "base",
        description = "A scene",
        sequence = list(
          list(name = "day", description = "Make it day"),
          list(
            name = "night",
            sequence = list(
              list(name = "stars", description = "Add stars")
            )
          )
        )
      )
    )
  )

  result <- parse_image(img, defaults)
  base <- result$sequence[[1]]

  expect_equal(base$style, "gouache")
  expect_length(base$sequence, 2)

  night <- base$sequence[[2]]
  expect_null(night$description)
  expect_equal(night$full_name, "seq-base-night")
  expect_equal(night$sequence[[1]]$full_name, "seq-base-night-stars")
})

test_that("parse_image parses nested images and sequence on the same step", {
  defaults <- parse_defaults(NULL)
  img <- list(
    name = "seq",
    sequence = list(
      list(
        name = "base",
        description = "A scene",
        images = list(
          list(name = "day", description = "Make it day"),
          list(name = "night", description = "Make it night")
        ),
        sequence = list(
          list(name = "zoom", description = "Zoom in")
        )
      )
    )
  )

  result <- parse_image(img, defaults)
  base <- result$sequence[[1]]

  expect_length(base$images, 2)
  expect_equal(base$images[[1]]$full_name, "seq-base-day")
  expect_length(base$sequence, 1)
  expect_equal(base$sequence[[1]]$full_name, "seq-base-zoom")
})

test_that("parse_image accepts a top-level image with description and images", {
  defaults <- parse_defaults(NULL)
  img <- list(
    name = "img",
    description = "A scene",
    images = list(list(name = "alt", description = "A variation"))
  )

  result <- parse_image(img, defaults)
  expect_equal(result$description, "A scene")
  expect_equal(result$images[[1]]$full_name, "img-alt")
})

test_that("parse_image errors on step without description, sequence, or images", {
  defaults <- parse_defaults(NULL)
  img <- list(name = "seq", sequence = list(list(name = "base")))
  expect_error(parse_image(img, defaults), "description.*sequence.*images")
})

test_that("parse_image errors on duplicate sibling step names", {
  defaults <- parse_defaults(NULL)
  img <- list(
    name = "seq",
    sequence = list(
      list(name = "base", description = "a"),
      list(name = "base", description = "b")
    )
  )
  expect_error(parse_image(img, defaults), "duplicate")
})

test_that("parse_image errors on per-step resolution and n", {
  defaults <- parse_defaults(NULL)
  img <- list(
    name = "seq",
    sequence = list(list(name = "base", description = "a", resolution = "2K"))
  )
  expect_error(parse_image(img, defaults), "resolution")

  img <- list(
    name = "seq",
    sequence = list(list(name = "base", description = "a", n = 2))
  )
  expect_error(parse_image(img, defaults), "n")
})

test_that("parse_image errors on unnamed sequence steps", {
  defaults <- parse_defaults(NULL)
  img <- list(name = "seq", sequence = list(list(description = "a")))
  expect_error(parse_image(img, defaults), "name")
})

test_that("resolve_placeholders returns unchanged text without placeholders", {
  result <- resolve_placeholders("A simple description", tempdir())
  expect_equal(result$text, "A simple description")
  expect_equal(result$images, character())
})

test_that("resolve_placeholders replaces placeholders with hybrid references", {
  # Create temp images
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "hadley.jpg"))
  file.create(file.path(tmp, "robot.png"))

  result <- resolve_placeholders("Draw [hadley] with [robot] in a garden", tmp)

  expect_equal(
    result$text,
    "Draw hadley (shown in image 1) with robot (shown in image 2) in a garden"
  )
  expect_equal(
    result$images,
    c(file.path(tmp, "hadley.jpg"), file.path(tmp, "robot.png"))
  )
})

test_that("resolve_placeholders handles repeated placeholders", {
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "robot.png"))

  result <- resolve_placeholders("A [robot] meets another [robot]", tmp)

  expect_equal(
    result$text,
    "A robot (shown in image 1) meets another robot (shown in image 2)"
  )
  expect_length(result$images, 2)
})

test_that("find_image_file finds png files", {
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "test.png"))

  result <- find_image_file("test", tmp)
  expect_equal(result, file.path(tmp, "test.png"))
})

test_that("find_image_file finds jpg files", {
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "test.jpg"))

  result <- find_image_file("test", tmp)
  expect_equal(result, file.path(tmp, "test.jpg"))
})

test_that("parse_image_config uses top-level output-dir", {
  tmp <- withr::local_tempdir()
  yaml12::write_yaml(
    list(
      `output-dir` = "imgs",
      images = list(list(name = "test", description = "desc"))
    ),
    file.path(tmp, "bananarama.yaml")
  )

  result <- parse_image_config(file.path(tmp, "bananarama.yaml"))
  expect_equal(result$output_dir, "imgs")
})

test_that("parse_image_config returns NULL output_dir when not specified", {
  tmp <- withr::local_tempdir()
  yaml12::write_yaml(
    list(images = list(list(name = "test", description = "desc"))),
    file.path(tmp, "bananarama.yaml")
  )

  result <- parse_image_config(file.path(tmp, "bananarama.yaml"))
  expect_null(result$output_dir)
})

test_that("find_image_file errors on missing file", {
  tmp <- withr::local_tempdir()
  expect_error(
    find_image_file("nonexistent", tmp),
    "Cannot find reference image"
  )
})

test_that("parse_image defaults format to png", {
  defaults <- parse_defaults(NULL)
  img <- list(name = "test", description = "desc")
  expect_equal(parse_image(img, defaults)$format, "png")
})

test_that("parse_image accepts svg with gemini-nano-banana-3", {
  defaults <- parse_defaults(list(model = "gemini-nano-banana-3"))
  img <- list(name = "test", description = "desc", format = "svg")
  expect_equal(parse_image(img, defaults)$format, "svg")
})

test_that("parse_image validates svg format", {
  defaults <- parse_defaults(NULL)
  nb3 <- parse_defaults(list(model = "gemini-nano-banana-3"))

  img <- list(name = "test", description = "desc", format = "jpg")
  expect_snapshot(parse_image(img, defaults), error = TRUE)

  img <- list(name = "test", description = "desc", format = "svg")
  expect_snapshot(parse_image(img, defaults), error = TRUE)

  img <- list(
    name = "test",
    description = "desc",
    format = "svg",
    resolution = "4K"
  )
  expect_snapshot(parse_image(img, nb3), error = TRUE)

  img <- list(
    name = "seq",
    description = "base",
    sequence = list(list(name = "a", description = "a", format = "svg"))
  )
  expect_snapshot(parse_image(img, nb3), error = TRUE)
})
