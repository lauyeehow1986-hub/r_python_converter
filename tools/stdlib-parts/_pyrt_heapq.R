# The generator `merge` of `heapq`. The rest of the module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "heapq.py"), encoding = "UTF-8")
  paste0(
    "from heapq import heapify, heappop, heapreplace, heapify_max, heappop_max, heapreplace_max\n",
    "_heapify_max, _heappop_max, _heapreplace_max = heapify_max, heappop_max, heapreplace_max\n\n",
    take_definition(source, "merge"), "\n"
  )
}
