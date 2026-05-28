test_that("onError custom messages are included in error output", {
    piper.new(.env = .GlobalEnv)

    ...push(
        .this = {
            id = "error_test_module"
            description = "Test error handling"
            depends = {}
            onError = list(
                message = "Custom error message",
                action = "stop"
            )
        },
        {
            # This will cause an error - using undefined variable
            result <- undefined_variable + 1
        }
    )

    # Execute and check error contains onError message
    expect_error(
        suppressMessages({
            ...pipe("error_test_module")
        }),
        "Custom error message"
    )

    piper.purge(.env = .GlobalEnv)
})

test_that("onError with multiple fields formats correctly", {
    piper.new(.env = .GlobalEnv)

    ...push(
        .this = {
            id = "multi_error_test"
            description = "Test multiple onError fields"
            depends = {}
            onError = list(
                message = "Error occurred",
                action = "stop",
                context = "test context"
            )
        },
        {
            # Cause an error
            x <- non_existent_var
        }
    )

    # Error should include all onError fields
    error_msg <- tryCatch(
        {
            suppressMessages({
                ...pipe("multi_error_test")
            })
            NULL
        },
        error = function(e) e$message
    )

    expect_true(grepl("Error occurred", error_msg))
    expect_true(grepl("action: stop", error_msg))
    expect_true(grepl("context: test context", error_msg))

    piper.purge(.env = .GlobalEnv)
})

test_that("onError with empty list still works", {
    piper.new(.env = .GlobalEnv)

    ...push(
        .this = {
            id = "empty_error_test"
            description = "Test empty onError"
            depends = {}
            onError = list()
        },
        {
            # Cause an error
            y <- missing_var
        }
    )

    # Should still error, just without custom onError content
    expect_error(
        suppressMessages({
            ...pipe("empty_error_test")
        })
    )

    piper.purge(.env = .GlobalEnv)
})

test_that("duplicate module IDs trigger warning", {
    piper.new(.env = .GlobalEnv)

    # Push first module
    ...push(
        .this = {
            id = "duplicate_test"
            description = "First module"
            depends = {}
            onError = {}
        },
        {
            x <- 1
        }
    )

    # Push module with same ID - should warn
    expect_warning(
        ...push(
            .this = {
                id = "duplicate_test"
                description = "Second module (duplicate)"
                depends = {}
                onError = {}
            },
            {
                y <- 2
            }
        ),
        "Multiple imports found"
    )

    # Verify the module was replaced (should only have one)
    pipe <- get("..", envir = .GlobalEnv)
    expect_true("duplicate_test" %in% names(pipe$imports))
    # Should only appear once
    expect_equal(sum(names(pipe$imports) == "duplicate_test"), 1)

    piper.purge(.env = .GlobalEnv)
})

test_that("auto-load failure surfaces the dependency's root cause (empty stack)", {
    piper.new(.env = .GlobalEnv)

    # A dependency that errors with a distinctive root-cause message.
    ...push(
        .this = {
            id = "failing_dep"
            description = "Always errors"
            depends = {}
            onError = {}
        },
        {
            stop("ROOT CAUSE: balance sheet needs rows")
        }
    )

    # A terminal block that depends on it. Computing the terminal triggers a
    # lazy auto-load of failing_dep, which fails. On a fresh pipe the stack is
    # empty, so this exercises the `length(stack) == 0` branch of error_guard.
    ...push(
        .this = {
            id = "consumer"
            description = "Depends on failing_dep"
            depends = list("failing_dep")
            onError = {}
        },
        {
            done <- TRUE
        }
    )

    error_msg <- tryCatch(
        {
            suppressMessages(...pipe("consumer"))
            NULL
        },
        error = function(e) conditionMessage(e)
    )

    # Keeps the locus of the failed auto-load...
    expect_true(grepl("Auto-load failed for requested block import: failing_dep", error_msg))
    # ...and now surfaces the dependency's real error instead of masking it.
    expect_true(grepl("ROOT CAUSE: balance sheet needs rows", error_msg))

    piper.purge(.env = .GlobalEnv)
})

test_that("auto-load failure surfaces the root cause when stack is non-empty", {
    piper.new(.env = .GlobalEnv)

    # A block that succeeds and lands on the stack first.
    ...push(
        .this = {
            id = "ok_dep"
            description = "Succeeds"
            depends = {}
            onError = {}
        },
        {
            ok_value <- 1
        }
    )

    ...push(
        .this = {
            id = "failing_dep2"
            description = "Always errors"
            depends = {}
            onError = {}
        },
        {
            stop("ROOT CAUSE: missing financials")
        }
    )

    # Depends on the already-stacked ok_dep plus the failing one, so when this
    # runs the stack is non-empty -> exercises the `length(stack) > 0` branch.
    ...push(
        .this = {
            id = "consumer2"
            description = "Depends on ok_dep and failing_dep2"
            depends = list("ok_dep", "failing_dep2")
            onError = {}
        },
        {
            done <- TRUE
        }
    )

    suppressMessages(...pipe("ok_dep")) # put ok_dep on the stack first

    error_msg <- tryCatch(
        {
            suppressMessages(...pipe("consumer2"))
            NULL
        },
        error = function(e) conditionMessage(e)
    )

    expect_true(grepl("Auto-load failed for requested block import: failing_dep2", error_msg))
    expect_true(grepl("ROOT CAUSE: missing financials", error_msg))

    piper.purge(.env = .GlobalEnv)
})

test_that("duplicate module ID replaces previous module", {
    piper.new(.env = .GlobalEnv)

    # Push first module
    ...push(
        .this = {
            id = "replace_test"
            description = "Original"
            depends = {}
            onError = {}
        },
        {
            original_value <- 100
        }
    )

    # Replace with new module
    suppressWarnings({
        ...push(
            .this = {
                id = "replace_test"
                description = "Replacement"
                depends = {}
                onError = {}
            },
            {
                replacement_value <- 200
            }
        )
    })

    # Execute and verify replacement module runs
    suppressMessages({
        ...pipe("replace_test")
    })

    env <- ...env()
    # Should have replacement value, not original
    expect_true(exists("replacement_value", envir = env))
    expect_false(exists("original_value", envir = env))
    expect_equal(get("replacement_value", envir = env), 200)

    piper.purge(.env = .GlobalEnv)
})
