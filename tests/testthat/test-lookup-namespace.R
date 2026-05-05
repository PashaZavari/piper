test_that("lookup_namespace allows bare purrr::map in blocks with isolated pipe bag", {
    skip_if_not_installed("purrr")

    piper.new(.env = .GlobalEnv)

    pipe <- get("..", envir = .GlobalEnv)
    bag <- new.env(parent = emptyenv())
    pipe$set_env(bag)
    pipe$set_lookup_namespace("purrr")

    ...push(
        .this = {
            id = "q_ns_lookup"
            description = "bare map resolves via lookup_namespace"
            depends = {}
            export = list("out")
            onError = {}
        },
        {
            out <- map(1L:3L, function(x) x + 1L)
        }
    )

    suppressMessages(...pipe("q_ns_lookup", .debug = FALSE))

    out <- get("out", envir = pipe$get_env())
    expect_identical(out, list(2L, 3L, 4L))

    piper.purge(.env = .GlobalEnv)
})

test_that("without lookup_namespace bare map fails when pipe bag parent is empty", {
    skip_if_not_installed("purrr")

    piper.new(.env = .GlobalEnv)

    pipe <- get("..", envir = .GlobalEnv)
    pipe$set_env(new.env(parent = emptyenv()))
    pipe$set_lookup_namespace(NULL)

    ...push(
        .this = {
            id = "q_ns_lookup_negative"
            description = "negative control"
            depends = {}
            export = list("out")
            onError = {}
        },
        {
            out <- map(1L:3L, function(x) x + 1L)
        }
    )

    expect_error(
        suppressMessages(...pipe("q_ns_lookup_negative", .debug = FALSE)),
        regexp = "map|could not find function|not found"
    )

    piper.purge(.env = .GlobalEnv)
})

test_that("piper.load sets lookup_namespace on instance", {
    piper.new(.env = .GlobalEnv)
    pipe <- get("..", envir = .GlobalEnv)

    td <- tempfile()
    dir.create(td)
    on.exit(unlink(td, recursive = TRUE), add = TRUE)
    root <- file.path(td, "R++", "modules", "dummy", "v1.0")
    dir.create(root, recursive = TRUE)
    writeLines("", file.path(root, "main.r"))

    piper.load(
        module = "dummy",
        from = td,
        .env = .GlobalEnv,
        lookup_namespace = "stats",
        src = "R++",
        pipe = "modules",
        version = "v1.0"
    )

    expect_identical(pipe$lookup_namespace, "stats")

    piper.purge(.env = .GlobalEnv)
})
