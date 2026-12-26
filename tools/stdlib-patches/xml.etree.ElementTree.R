# There is no `_elementtree`, which CPython writes in C and uses in place of the classes of this
# module. They are the same, apart from `keys()` and `items()`, which give lists.
function(source) {
  source <- replace_once(source, "return self.attrib.keys()", "return list(self.attrib.keys())")
  source <- replace_once(source, "return self.attrib.items()", "return list(self.attrib.items())")
  sub("\ntry:\n    # Element is going to be shadowed.*$", "\n_Element_Py = Element", source)
}
