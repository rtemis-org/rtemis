# ▄▄▄▄  ▄▄▄▄▄▄▄▄ .• ▌ ▄ ·. ▪  .▄▄ ·
# ▀▄  █·•██  ▀▄.▀··██ ▐███▪██ ▐█ ▀.
# ▐▀▀▀▄  ▐█.▪▐▀▀▪▄▐█ ▌▐▌▐█·▐█·▄▀▀▀█▄
# ▐█•  █ ▐█▌·▐█▄▄▌██ ██▌▐█▌▐█▌▐█▄▪▐█
# .▀  ▀  ▀▀▀  ▀▀▀ ▀▀  █▪▀▀▀▀▀▀ ▀▀▀▀

# zzz.R
# ::rtemis::
# 2016- EDG rtemis.org

# rtemis internal environment
live <- new.env()
live[["parallelized_learners"]] <- c(
  "BART",
  "LightGBM",
  "LightRF",
  "LightRuleFit",
  "LINADForest",
  "MLP",
  "Ranger",
  "TabNet",
  "XGBoost"
)

# vars
rtemis_version <- utils::packageVersion("rtemis")

# `self` is injected by `torch::nn_module()` into the `initialize` and `forward`
# it builds a module from, so static analysis sees it as a free variable.
utils::globalVariables("self")

# `.Generic` is defined by S3 dispatch in the frame of a group method, such as
# `Ops.survival_outcome()`, so static analysis sees it as a free variable.
utils::globalVariables(".Generic")

# References
# Unicode emojis: https://www.unicode.org/emoji/charts/full-emoji-list.html

.onLoad <- function(libname, pkgname) {
  .schema_catalog_cache[["ready"]] <- TRUE
  # S7
  if ("S7_on_load" %in% getNamespaceExports("S7")) {
    getExportedValue("S7", "S7_on_load")()
  } else {
    S7::methods_register()
  }
}

.onAttach <- function(libname, pkgname) {
  if (interactive()) {
    ncores <- default_n_workers(omit = 0L)
    vline <- paste0(
      "\n  .:",
      bold(pkgname),
      " v.",
      rtemis_version,
      " \Ub7 ",
      utils::sessionInfo()[["platform"]],
      " (",
      ncores,
      ngettext(ncores, " core", " cores"),
      " available)\n  "
    )
    packageStartupMessage(paste0(
      pkglogo(),
      vline,
      fmt_gradient(
        paste0(rep("\u2500", nchar(vline) - 15L), collapse = ""),
        colors = c(
          rtemis_colors[["red"]],
          rtemis_colors[["orange"]],
          rtemis_colors[["red"]]
        )
      ),
      bold("\n  Resources"),
      "\n  \u2502    ",
      gray("Docs:"),
      " https://docs.rtemis.org/r/ml",
      "\n  \u2502 ",
      gray("Learn R:"),
      " https://pdsr.rtemis.org",
      "\n  \u2514    ",
      gray("Cite: "),
      rtcitation,
      "\n\n  ",
      fmt("PSA:", col = rtemis_colors[["red"]], bold = TRUE),
      " Do not throw data at algorithms. Compute responsibly!"
    ))
  } else {
    packageStartupMessage(
      paste0(
        "  .:",
        pkgname,
        " ",
        rtemis_version,
        " \Ub7",
        " ",
        utils::sessionInfo()[["platform"]]
      )
    )
  }
}

.onUnload <- function(libpath) {
  if ("S7_on_unload" %in% getNamespaceExports("S7")) {
    getExportedValue("S7", "S7_on_unload")()
  }
}
