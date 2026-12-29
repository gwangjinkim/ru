# Runs a file one expression at a time, in both engines, and reports each on its own. An error
# ends only its expression.
local({
    args <- commandArgs(TRUE)
    code <- parse(args[1L])
    mark <- "\001"
    # Random examples have to be repeatable to be judged.
    set.seed(20)
    for (i in seq_along(code)) {
        cat(mark, i, "\n", sep = "")
        tryCatch(withCallingHandlers({
            result <- withVisible(eval(code[[i]], globalenv()))
            if (result$visible) print(result$value)
        }, warning = function(w) {
            cat("Warning in ", deparse(conditionCall(w))[1L], ": ", conditionMessage(w), "\n", sep = "")
            tryInvokeRestart("muffleWarning")
        }, message = function(m) {
            cat("Message: ", conditionMessage(m), sep = "")
            tryInvokeRestart("muffleMessage")
        }), error = function(e) cat("Error in ", deparse(conditionCall(e))[1L], ": ", conditionMessage(e), "\n", sep = ""))
    }
    cat(mark, "end\n", sep = "")
})
