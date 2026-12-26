project = "Grizzly"
author = "Sam Harrison"
copyright = "2026, Sam Harrison"

extensions = ["myst_parser", "sphinx_copybutton", "sphinx_fortran_domain"]
exclude_patterns = ["_build"]
highlight_language = "fortran"

# Reference pages made from the comments in the source. Only list the files that are used,
# as every one is parsed
fortran_sources = ["../src/csv_mod.f90"]
# The default, "regex", takes a comment after the start of a procedure to be about its first
# argument
fortran_lexer = "ford"
fortran_doc_chars = ["!"]

myst_enable_extensions = ["colon_fence"]
myst_heading_anchors = 3

html_theme = "pydata_sphinx_theme"
html_title = "Grizzly"
html_theme_options = {
    "github_url": "https://github.com/samharrison7/grizzly",
    "show_toc_level": 2,
}
html_sidebars = {"index": [], "getting-started": []}
