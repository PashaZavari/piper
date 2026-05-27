# Tests for pin(): immutable name -> value bindings that are authoritative in
# every block's execution environment for the whole pipeline run.

test_that("pinned values are visible to a block without imports", {
    piper.new(.env = .GlobalEnv)
    ..$pin(list(rate = 0.5))

    ...push(
        .this = {
            id = "reader"
            description = "reads a pinned value it never imported"
            depends = {}
            onError = {}
        },
        {
            seen <- rate * 2
        }
    )

    suppressMessages(...pipe("reader"))
    expect_equal(get("seen", envir = ...env()), 1.0)

    piper.purge(.env = .GlobalEnv)
})

test_that("a block cannot reassign a pinned value; reads in the SAME block win", {
    piper.new(.env = .GlobalEnv)
    ..$pin(list(x = 10))

    ...push(
        .this = {
            id = "clobberer"
            description = "tries to overwrite a pinned var, then derives from it"
            depends = {}
            export = list("x", "y")
            onError = {}
        },
        {
            x <- 999 # ignored: x is pinned
            y <- x + 1 # must use the pinned 10, not 999
        }
    )

    suppressMessages(...pipe("clobberer"))
    expect_equal(get("x", envir = ...env()), 10)
    expect_equal(get("y", envir = ...env()), 11)

    piper.purge(.env = .GlobalEnv)
})

test_that("pin survives a later block recomputing and exporting the same name", {
    piper.new(.env = .GlobalEnv)
    ..$pin(list(alpha = 8))

    # produces `alpha` (would be 3 without the pin) and exports it
    ...push(
        .this = {
            id = "producer"
            description = "recomputes a pinned export"
            depends = {}
            export = list("alpha")
            onError = {}
        },
        {
            alpha <- 3
        }
    )
    # downstream consumer reads it
    ...push(
        .this = {
            id = "consumer"
            description = "consumes the pinned value"
            depends = list("producer")
            imports = list(producer = list("alpha"))
            export = list("beta")
            onError = {}
        },
        {
            beta <- alpha * 2
        }
    )

    suppressMessages({
        ...pipe("producer")
        ...pipe("consumer")
    })
    expect_equal(get("alpha", envir = ...env()), 8)
    expect_equal(get("beta", envir = ...env()), 16)

    piper.purge(.env = .GlobalEnv)
})

test_that("no pins => behavior is unchanged", {
    piper.new(.env = .GlobalEnv)

    ...push(
        .this = {
            id = "plain"
            description = "no pins active"
            depends = {}
            export = list("v")
            onError = {}
        },
        {
            v <- 7
            v <- v + 1
        }
    )

    suppressMessages(...pipe("plain"))
    expect_equal(get("v", envir = ...env()), 8)
    expect_length(..$get_pinned(), 0)

    piper.purge(.env = .GlobalEnv)
})
