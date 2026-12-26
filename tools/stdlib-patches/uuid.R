# Without the hardware address, which CPython reads by running programs such as
# `ifconfig`. CPython also uses a random number where it finds no address.
function(source) {
  source <- replace_between(
    source, "# The recognized platforms - known behaviors", "RESERVED_NCS, RFC_4122"
  )
  source <- replace_between(source, "def _get_command_stdout(", "def _random_getnode():")
  source <- replace_between(source, "# _OS_GETTERS, when known", "_node = None", "_GETTERS = []\n_generate_time_safe = None\n\n")
  source <- replace_between(source, "def main():", "# The following standard UUIDs")
  replace_once(source, "if __name__ == \"__main__\":\n    main()", "")
}
