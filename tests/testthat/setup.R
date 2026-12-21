# Messages in English, whatever the locale, for the snapshots.
withr::local_envvar(LANGUAGE = "en", .local_envir = teardown_env())
withr::local_options(cli.num_colors = 1, .local_envir = teardown_env())
