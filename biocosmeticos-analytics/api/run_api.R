plumber::pr("api/plumber.R") |> plumber::pr_run(host = "0.0.0.0", port = as.integer(Sys.getenv("PORT", "8000")))
