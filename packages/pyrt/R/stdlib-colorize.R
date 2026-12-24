# The `_colorize` module of CPython, which `argparse` imports: terminal colors
# and the color theme of help pages.

ansi_colors <- function() {
  names <- c("BLACK", "RED", "GREEN", "YELLOW", "BLUE", "MAGENTA", "CYAN", "WHITE")
  codes <- function(prefix, format, offset) {
    stats::setNames(sprintf(format, seq_along(names) - 1L + offset), paste0(prefix, names))
  }
  c(
    RESET = "\033[0m", GREY = "\033[90m", BOLD = "\033[1m",
    codes("", "\033[%dm", 30L),
    codes("BOLD_", "\033[1;%dm", 30L),
    codes("INTENSE_", "\033[%dm", 90L),
    codes("BACKGROUND_", "\033[%dm", 40L),
    codes("INTENSE_BACKGROUND_", "\033[%dm", 100L)
  )
}

argparse_theme_colors <- c(
  usage = "BOLD_BLUE", prog = "BOLD_MAGENTA", prog_extra = "MAGENTA", heading = "BOLD_BLUE",
  summary_long_option = "CYAN", summary_short_option = "GREEN", summary_label = "YELLOW",
  summary_action = "GREEN", long_option = "BOLD_CYAN", short_option = "BOLD_GREEN",
  label = "BOLD_YELLOW", action = "BOLD_GREEN", reset = "RESET"
)

# The environment variables that decide about colors, in the order of CPython.
# On Windows, R cannot tell whether the console understands color codes.
can_colorize <- function(file = NULL) {
  python_colors <- Sys.getenv("PYTHON_COLORS")
  if (python_colors %in% c("0", "1")) return(python_colors == "1")
  if (nzchar(Sys.getenv("NO_COLOR"))) return(FALSE)
  if (nzchar(Sys.getenv("FORCE_COLOR"))) return(TRUE)
  if (Sys.getenv("TERM") == "dumb" || .Platform$OS.type == "windows" || !is.null(file)) return(FALSE)
  isatty(stdout())
}

build_colorize_module <- function() {
  colors <- ansi_colors()
  section <- py_class("Argparse", list(shared_abc_types()$Mapping), c(
    as.list(stats::setNames(colors[argparse_theme_colors], names(argparse_theme_colors))),
    list(
      `__getitem__` = function(self, key) {
        if (!key %in% names(argparse_theme_colors)) py_raise("KeyError", key)
        py_getattr(self, key)
      },
      `__iter__` = function(self) py_iter(py_list(as.list(names(argparse_theme_colors)))),
      `__len__` = function(self) length(argparse_theme_colors)
    )
  ))
  blank <- function(cls, names) {
    object <- cls()
    for (name in names) py_setattr(object, name, "")
    object
  }
  color_class <- py_class("ANSIColors", dict = as.list(colors))
  theme <- py_class("Theme", dict = list(
    `__init__` = function(self, argparse) {
      py_setattr(self, "argparse", argparse)
      py_none()
    }
  ))
  with_color <- theme(section())
  without_color <- theme(blank(section, names(argparse_theme_colors)))
  no_colors <- blank(color_class, names(colors))

  make_mod_env(
    ANSIColors = color_class,
    NoColors = no_colors,
    can_colorize = function(file = NULL) can_colorize(file),
    decolor = function(text) {
      for (code in unique(colors)) text <- gsub(code, "", text, fixed = TRUE)
      text
    },
    get_colors = function(colorize = FALSE, file = NULL) {
      if (py_bool(colorize) || can_colorize(file)) color_class() else no_colors
    },
    get_theme = function(tty_file = NULL, force_color = FALSE, force_no_color = FALSE) {
      if (py_bool(force_color) || (!py_bool(force_no_color) && can_colorize(tty_file))) with_color else without_color
    }
  )
}
