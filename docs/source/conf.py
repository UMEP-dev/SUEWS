# -*- coding: utf-8 -*-
#
# Configuration file for the Sphinx documentation builder.
#
# This file does only contain a selection of the most common options. For a
# full list see the documentation:
# http://www.sphinx-doc.org/en/stable/config

# -- Path setup --------------------------------------------------------------

import os
import platform

# If extensions (or modules to document with autodoc) are in another directory,
# add these directories to sys.path here. If the directory is relative to the
# documentation root, use os.path.abspath to make it absolute, like shown here.
#
# import os
# import sys
# sys.path.insert(0, os.path.abspath('.'))
import subprocess
import sys
from datetime import datetime
from pathlib import Path
from time import strptime

import pandas as pd
import sphinxcontrib.bibtex
from pybtex.plugin import register_plugin
from pybtex.style.formatting import BaseStyle, toplevel
from pybtex.style.formatting.unsrt import Style as UnsrtStyle
from pybtex.style.formatting.unsrt import Text, date, pages
from pybtex.style.sorting.author_year_title import SortingStyle as Sorter
from pybtex.style.template import (
    field,
    first_of,
    href,
    join,
    names,
    optional,
    optional_field,
    sentence,
    tag,
    words,
)

import supy
from sphinx_gallery.sorting import FileNameSortKey

# -- Git version information --------------------------------------------------------

# Import get_ver_git module
sys.path.insert(0, str(Path(__file__).parent.parent.parent))
try:
    from get_ver_git import get_version_from_git, get_commit_info

    docs_version_ref = os.environ.get("SUEWS_DOCS_VERSION_REF")
    docs_commit_ref = os.environ.get("SUEWS_DOCS_COMMIT_REF") or docs_version_ref
    docs_revision = os.environ.get("SUEWS_DOCS_REVISION", "").strip()
    git_version_string = get_version_from_git(docs_version_ref)
    is_dev_version = ".dev" in git_version_string
    git_commit_short, git_commit_full = get_commit_info(docs_commit_ref)

    # Debug output
    print(f"DEBUG: docs_version_ref = {docs_version_ref or 'HEAD'}")
    print(f"DEBUG: docs_commit_ref = {docs_commit_ref or 'HEAD'}")
    print(f"DEBUG: docs_revision = {docs_revision or '(none)'}")
    print(f"DEBUG: git_version_string = {git_version_string}")
    print(f"DEBUG: is_dev_version = {is_dev_version}")

except ImportError as e:
    # Fallback if functions not available
    print(f"WARNING: Failed to import get_ver_git: {e}")
    docs_revision = os.environ.get("SUEWS_DOCS_REVISION", "").strip()
    git_version_string = "unknown"
    is_dev_version = False
    git_commit_short = "unknown"
    git_commit_full = "unknown"
except Exception as e:
    # Catch any other errors
    print(f"ERROR: Failed to get version info: {e}")
    docs_revision = os.environ.get("SUEWS_DOCS_REVISION", "").strip()
    git_version_string = "unknown"
    is_dev_version = False
    git_commit_short = "unknown"
    git_commit_full = "unknown"

docs_display_version = (
    f"{git_version_string} (docs {docs_revision})"
    if docs_revision
    else git_version_string
)

# Use short version for display
git_commit = git_commit_short

print(f"Building docs for version: {git_version_string} (commit: {git_commit})")
print(f"Development version: {is_dev_version}")

# -- processing code --------------------------------------------------------


# If extensions (or modules to document with autodoc) are in another directory,
# add these directories to sys.path here. If the directory is relative to the
# documentation root, use os.path.abspath to make it absolute, like shown here.
sys.path.insert(0, os.path.abspath("."))
sys.path.insert(0, os.path.abspath("_ext"))

print(r"this build is made by:", "\n", sys.version)
# determine if in RTD environment
read_the_docs_build = os.environ.get("READTHEDOCS", None) == "True"
rtd_version = os.environ.get("READTHEDOCS_VERSION", "unknown")
rtd_version_type = os.environ.get("READTHEDOCS_VERSION_TYPE", "unknown")

if read_the_docs_build:
    print(f"DEBUG: RTD Version = {rtd_version}")
    print(f"DEBUG: RTD Version Type = {rtd_version_type}")
    print(f"DEBUG: git_version_string = {git_version_string}")
    print(f"DEBUG: is_dev_version = {is_dev_version}")

    # Only show dev banner if version actually indicates development
    # The version detection should work correctly on RTD
    # We rely on the git version string to determine if this is a dev build

if read_the_docs_build:
    # update `today`
    dt_today = datetime.today()
    pass
else:
    dt_today = datetime.today()
    print(r"this build is for:", "\n")
    supy.show_version()


def subprocess_cmd(command):
    process = subprocess.Popen(command, stdout=subprocess.PIPE, shell=True)
    proc_stdout = process.communicate()[0].strip()
    print(proc_stdout.decode())


# run script to generate rst files for df_{group}
# subprocess_cmd('cd supy/proc_var_info; python3 gen_rst.py')


# Keep `version` as the software release version and surface any optional
# post-release docs revision in `release` (used on the PDF cover and footer).
version = git_version_string
release = docs_display_version

# There are two options for replacing |today|: either, you set today to some
# non-false value, then it is used:
# today = ''
# Else, today_fmt is used as the format for a strftime call.
today_fmt = r"%Y-%m-%d"

html_last_updated_fmt = today_fmt

# determine if in RTD environment
read_the_docs_build = os.environ.get("READTHEDOCS", None) == "True"

# Define path to source directory
path_source = Path(__file__).parent
dt_today = datetime.today()


# -- Project information ----------------------------------------------------
project = "SUEWS"
doc_name = "SUEWS Documentation"
copyright = f"2018 \u2013 {dt_today.year}"
author = "SUEWS dev team led by Prof Sue Grimmond"

# -- General configuration ---------------------------------------------------

# If your documentation needs a minimal Sphinx version, state it here.
#
# needs_sphinx = '1.0'

# Python 3.13 compatibility: imghdr module was removed in Python 3.13
# This affects Sphinx < 6.0 which tries to import imghdr for image handling
# Both local dev (uv with Python 3.13) and ReadTheDocs (conda with Python 3.13) need this
import sys

if sys.version_info >= (3, 13):
    # Create a more complete dummy imghdr module for Python 3.13+
    import types

    imghdr_module = types.ModuleType("imghdr")
    # Add the 'tests' attribute that Sphinx expects
    imghdr_module.tests = []
    # Add what_file function that returns None
    imghdr_module.what = lambda file, h=None: None
    sys.modules["imghdr"] = imghdr_module

# Add any Sphinx extension module names here, as strings. They can be
# extensions coming with Sphinx (named 'sphinx.ext.*') or your custom
# ones.
extensions = [
    "doc_source",
    "sphinx.ext.mathjax",
    "sphinx.ext.ifconfig",
    "sphinx.ext.viewcode",
    # 'rinoh.frontend.sphinx',
    "sphinx.ext.autosectionlabel",
    # 'sphinxfortran.fortran_autodoc',
    # 'sphinxfortran.fortran_domain',
    "sphinxcontrib.bibtex",
    # "sphinxcontrib.email",
    "sphinx.ext.githubpages",
    "sphinx.ext.autodoc",
    "sphinx.ext.autosummary",
    "sphinx.ext.intersphinx",
    "sphinx.ext.extlinks",
    "input_domain",  # Custom domain for input configuration options
    "output_domain",  # Custom domain for output variables
    "publications_topic_annotate",  # Tags bibliography <li>s with keyword classes for the client-side topic filter

    "sphinx_design",  # For collapsible sections, tabs, and dropdowns in YAML config reference
    "sphinx_last_updated_by_git",
    "sphinx_click.ext",
    # 'exhale'
    "sphinx.ext.napoleon",
    # 'suews_config_editor',  # Our custom extension
    # 'sphinx-jsonschema', # to genenrate docs based JSON Schema from SUEWSConfig
    "sphinx_gallery.gen_gallery",  # Gallery examples from Python scripts (GH-1029)
]

# This declaration owns tool-output provenance, overriding any copied fields.
# Keep it literal for scripts/lint/check_doc_sources.py to read without Sphinx.
# A trailing slash declares a directory; other keys name one exact source file.
doc_source_tool_outputs = {
    "auto_examples/": "sphinx_gallery.gen_gallery",
    "api/_autosummary/": "sphinx.ext.autosummary",
    "sg_execution_times.rst": "sphinx_gallery.gen_gallery",
}

# email_automode = True

# sphinx_last_updated_by_git options
git_last_updated_metatags = True

# extlinks: GitHub issue/PR shorthand
# Usage: :issue:`123` -> #123 (links to issue), :pr:`123` -> #123 (links to PR)
extlinks = {
    "issue": ("https://github.com/UMEP-dev/SUEWS/issues/%s", "#%s"),
    "pr": ("https://github.com/UMEP-dev/SUEWS/pull/%s", "#%s"),
    "gh": ("https://github.com/UMEP-dev/SUEWS/issues/%s", "GH-%s"),
}

# sphinx-gallery configuration (GH-1029)
# Converts percent-format Python scripts to gallery pages with executable examples
sphinx_gallery_conf = {
    # Source and output directories (relative to conf.py)
    "examples_dirs": ["tutorials"],  # Source directory with .py files
    "gallery_dirs": ["auto_examples"],  # Generated output directory
    # File patterns
    "filename_pattern": r"/tutorial_",  # Execute files starting with tutorial_
    "ignore_pattern": r"__init__\.py",
    # Order by filename (numeric prefixes ensure pedagogical order)
    # tutorial_01_quick_start < tutorial_02_setup < tutorial_03_impact < tutorial_04_external
    "within_subsection_order": FileNameSortKey,
    # Execution settings
    "plot_gallery": "True",
    "abort_on_example_error": os.environ.get("SPHINX_GALLERY_ABORT", "false").lower() == "true",
    "remove_config_comments": True,
    # Download options
    "download_all_examples": True,
    "notebook_images": True,  # Embed images in generated notebooks
    # Image handling
    "image_scrapers": ("matplotlib",),
    # Memory management
    "reset_modules": ("matplotlib", "seaborn"),
    # Capture output
    "capture_repr": ("_repr_html_", "__repr__"),
}

# The suffix(es) of source filenames.
source_suffix = [".rst"]

# fortran source code for `fortran_autodoc` and `fortran_domain`
fortran_src = [
    os.path.abspath("../fortran-src"),
]
fortran_ext = ["f90", "F90", "f95", "F95"]

# Add any paths that contain templates here, relative to this directory.
templates_path = ["_templates"]

# The master toctree document.
master_doc = "index"

# The language for content autogenerated by Sphinx. Refer to documentation
# for a list of supported languages.
#
# This is also used if you do content translation via gettext catalogs.
# Usually you set "language" from the command line for these cases.
language = "en"

# List of patterns, relative to source directory, that match files and
# directories to ignore when looking for source files.
# This pattern also affects html_static_path and html_extra_path .

exclude_patterns = [
    "_build",
    "**.ipynb_checkpoints",
    "build",
    # Sphinx-Gallery header input copied into auto_examples/index.rst during
    # builder-inited (read directly from disk, unaffected by exclude_patterns).
    "tutorials/README.rst",
]

# tags.add('html')
# if tags.has('html'):
#     exclude_patterns = ['references.rst']

# The name of the Pygments (syntax highlighting) style to use.
pygments_style = "sphinx"

# default interpretation of `role` markups
default_role = "any"

# some text replacement defintions and version info
# Note: Development banner is now handled via html_theme_options["announcement"]
# instead of rst_prolog to ensure proper display with sphinx_book_theme

rst_prolog = rf"""
.. |git_version| replace:: {git_version_string}
.. |git_commit| replace:: {git_commit}

.. |km^-1| replace:: km\ :sup:`-1`
.. |mm^-1| replace:: mm\ :sup:`-1`
.. |m^-1| replace:: m\ :sup:`-1`
.. |m^-2| replace:: m\ :sup:`-2`
.. |m^-3| replace:: m\ :sup:`-3`
.. |m^2| replace:: m\ :sup:`2`
.. |m^3| replace:: m\ :sup:`3`
.. |s^-1| replace:: s\ :sup:`-1`
.. |kg^-1| replace:: kg\ :sup:`-1`
.. |g^-1| replace:: g\ :sup:`-1`
.. |K^-1| replace:: K\ :sup:`-1`
.. |J^-1| replace:: J\ :sup:`-1`
.. |W^-1| replace:: W\ :sup:`-1`
.. |h^-1| replace:: h\ :sup:`-1`
.. |day^-1| replace:: day\ :sup:`-1`
.. |cap^-1| replace:: cap\ :sup:`-1`
.. |ha^-1| replace:: ha\ :sup:`-1`
.. |QF| replace:: Q\\ :sub:`F`
.. |Qstar| replace:: Q\\ :sup:`*`
.. |d^-1| replace:: d\ :sup:`-1`
.. |d^-2| replace:: d\\ :sup:`-2`
.. |)^-1| replace:: )\\ :sup:`-1`
.. |Recmd| replace:: **Recommended in this version.**
.. |EXP| replace:: **Experimental in this version.**
.. |NotRecmd| replace:: **Not recommended in this version.**
.. |NotAvail| replace:: **Not available in this version.**
.. |NotUsed| replace:: **Not used in this version.**

.. _Zenodo page: https://doi.org/10.5281/zenodo.5723970

.. only:: html

    .. tip::

      1. Need help? Please let us know in the `SUEWS Community`_.
      2. Please report issues with the manual on `GitHub Issues`_ (or use `Report Issue for This Page`_ for page-specific feedback).
         Opening issues is limited to existing contributors, so if GitHub says you cannot open one, post the report in the `SUEWS Community`_ instead: a maintainer will turn it into an issue and can add you as a contributor.
      3. Please cite SUEWS with proper information from our `Zenodo page`_.

.. _SUEWS Community: https://community.suews.io
.. _GitHub Issues: https://github.com/UMEP-dev/SUEWS/issues
.. _SUEWS download page: https://forms.office.com/r/4qGfYu8LaR

"""

# Version info will be added to HTML footer below

# -- Options for HTML output -------------------------------------------------
# The theme to use for HTML and HTML Help pages.  See the documentation for
# a list of builtin themes.
#
# html_theme = "sphinx_rtd_theme"
html_theme = "sphinx_book_theme"

# Search configuration
html_search_language = "en"
html_search_options = {
    "type": "default",
    "includehidden": True,
}
# html_theme_path = ["_themes"]
html_context = {
    "repository_url": "https://github.com/{your-docs-url}",
    "display_github": True,  # Integrate GitHub
    "github_user": "UMEP-dev",  # Username
    "github_repo": "SUEWS",  # Repo name
    "github_version": "master",  # Version
    "conf_py_path": "/source/",  # Path in the checkout to the docs root
    "git_version": git_version_string,  # Add version info
    "git_commit": git_commit,  # Add commit hash
    "is_dev_version": is_dev_version,  # Add dev flag
}

# check every link in this project is working
nitpicky = True


# There are two options for replacing |today|: either, you set today to some
# non-false value, then it is used:
# today = ''
# Else, today_fmt is used as the format for a strftime call.
today_fmt = r"%Y-%m-%d"

html_last_updated_fmt = today_fmt

# Theme options are theme-specific and customize the look and feel of a theme
# further.  For a list of options available for each theme, see the
# documentation.
#
# Create html_theme_options with announcement if in development mode
html_theme_options = dict(
    # analytics_id=''  this is configured in rtfd.io
    # canonical_url="",
    repository_url="https://github.com/UMEP-dev/SUEWS",
    repository_branch="master",
    path_to_docs="docs/source",
    use_edit_page_button=True,
    use_repository_button=True,
    use_issues_button=True,
    home_page_in_toc=False,
    extra_footer=f"""<p>Version: {docs_display_version} |
    Commit: <a href="https://github.com/UMEP-dev/SUEWS/commit/{git_commit_full}">{git_commit_short}</a> |
    <a href="https://suews.io/brand/">Brand</a></p>""",
    # Keep the PyData top navbar empty, as sphinx_book_theme intends. When this
    # key is absent, pydata-sphinx-theme 0.20 adds a search field to it, which
    # renders a hidden navbar carrying its own sidebar toggles; the theme JS
    # then binds to those hidden buttons and the visible toggles stop opening
    # the sidebars on mobile. Fixed upstream in
    # executablebooks/sphinx-book-theme#987 (unreleased as of 1.4.0); drop this
    # once a release carrying that fix is pinned.
    navbar_persistent=[],
    # twitter_url="https://twitter.com/xarray_devs",
)

# Optional multi-version switcher and staged base URL (used by GitHub Pages
# builds; left unset on local builds unless explicitly configured).
docs_base_url = os.environ.get("SUEWS_DOCS_BASE_URL", "").strip().rstrip("/")
switcher_json_url = os.environ.get("SUEWS_DOCS_SWITCHER_URL", "").strip() or (
    f"{docs_base_url}/switcher.json" if docs_base_url else ""
)
docs_pdf_filename = os.environ.get("SUEWS_DOCS_PDF_FILENAME", "").strip()
if docs_pdf_filename:
    html_context["suews_docs_pdf_filename"] = docs_pdf_filename
if switcher_json_url:
    version_match = os.environ.get("SUEWS_DOCS_VERSION_MATCH", "").strip() or (
        "latest" if is_dev_version else git_version_string
    )
    html_theme_options["switcher"] = {
        "json_url": switcher_json_url,
        "version_match": version_match,
    }
    html_theme_options["check_switcher"] = False
    html_theme_options["show_version_warning_banner"] = True
    sidebar_end = ["version-switcher"]
    if docs_pdf_filename:
        sidebar_end.append("pdf-download")
    html_theme_options["primary_sidebar_end"] = sidebar_end
elif docs_pdf_filename:
    html_theme_options["primary_sidebar_end"] = ["pdf-download"]

stable_docs_url = (
    f"{docs_base_url}/stable/" if docs_base_url else "https://docs.suews.io/stable/"
)
docs_page_version = os.environ.get("SUEWS_DOCS_VERSION_MATCH", "").strip().strip(
    "/"
) or ("latest" if is_dev_version else "stable")
docs_page_base_url = f"{docs_base_url or 'https://docs.suews.io'}/{docs_page_version}"

# Add announcement banner for development versions only when PyData's native
# multi-version warning banner is not active (avoids stacking two banners).
if is_dev_version and not switcher_json_url:
    print(f"DEBUG: Adding announcement banner for dev version: {git_version_string}")
    html_theme_options["announcement"] = f"""
    <div style="background-color: #f0ad4e; border: 1px solid #eea236; border-radius: 4px; padding: 10px; margin: 10px 0;">
        <strong>\u26a0\ufe0f Development Version:</strong> This documentation was built from a development version
        ({git_version_string}, commit: <a href="https://github.com/UMEP-dev/SUEWS/commit/{git_commit_full}" style="color: #31708f;">{git_commit_short}</a>).
        Features described here may be unstable or subject to change. For stable documentation, please visit the
        <a href="{stable_docs_url}" style="color: #31708f;">latest release</a>.
    </div>
    """
else:
    print(
        f"DEBUG: Not adding announcement banner, is_dev_version={is_dev_version}, version={git_version_string}"
    )

# Add any paths that contain custom static files (such as style sheets) here,
# relative to this directory. They are copied after the builtin static files,
# so a file named "default.css" will overwrite the builtin "default.css".
#
html_static_path = ["_static"]
# html_context = {
#     'css_files': [
#         '_static/theme_overrides.css',  # override wide tables in RTD theme
#         ],
#      }

# Chip-based topic filter for related_publications / community_publications.
# Paired with the `publications_topic_annotate` extension, which stamps each
# bibliography <li> with pub-entry + pub-kw-<slug> classes the JS reads.
# `search-enhance.js` is loaded without `defer` so `window.Scorer` is defined
# before Sphinx's `searchtools.js` runs on `search.html`.
html_css_files = [
    "https://fonts.googleapis.com/css2?family=Instrument+Sans:wght@400;500;600;700&family=JetBrains+Mono:wght@400;500&display=swap",
    "publications-filter.css",
    "search-enhance.css",
]
html_js_files = [
    ("publications-filter.js", {"defer": "defer"}),
    ("table-sort.js", {"defer": "defer"}),
    ("badge-popover.js", {"defer": "defer"}),
    "search-enhance.js",
]

# Custom sidebar templates, must be a dictionary that maps document names
# to template names.
#
# The default sidebars (for documents that don't match any pattern) are
# defined by theme itself.  Builtin themes are using these templates by
# default: ``['localtoc.html', 'relations.html', 'sourcelink.html',
# 'searchbox.html']``.
#
# html_sidebars = {}
numfig = True
# Logo configuration - stacked logo with text, theme-adaptive
# Logo files stored in _static/ for reliable access on ReadTheDocs
# Golden ratio layout (62% logo, 19% text, 1% gap)
html_logo = "_static/suews-logo-stacked-light.svg"  # Fallback
html_favicon = "_static/suews-logo.svg"

# Theme-specific logos (sphinx_book_theme feature)
html_theme_options["logo"] = {
    "image_light": "_static/suews-logo-stacked-light.svg",  # Dark text for light theme
    "image_dark": "_static/suews-logo-stacked-dark.svg",  # White text for dark theme
    "link": "https://suews.io/",
}
# html_theme_options = {
# "logo_only": True,
#     "display_version": True,
# }


# -- Options for HTMLHelp output ---------------------------------------------

# Output file base name for HTML help builder.
htmlhelp_basename = "SUEWSdoc"


# -- Options for LaTeX output ------------------------------------------------
# Use XeLaTeX on all platforms so UTF-8 symbols (Greek letters, dashes, accented
# author names in bibliographies) render cleanly without pdflatex inputenc gaps.
latex_engine = "xelatex"

# Use booktabs without colorrows to avoid colortbl/array \everycr recursion
# under modern TeX Live with Sphinx 8.
latex_table_style = ["booktabs"]

# Use standard makeindex rather than xindy so PDF builds work across Ubuntu CI,
# macOS, and minimal TeX Live installations without requiring clisp/xindy.
latex_use_xindy = False

latex_elements = {
    # A screen manual needs neither blank versos nor the first sidebar caption.
    "extraclassoptions": "openany",
    "fncychap": "",
    "tableofcontents": r"\renewcommand{\contentsname}{Contents}\sphinxtableofcontents",
    # The paper size ('letterpaper' or 'a4paper').
    #
    # 'papersize': 'letterpaper',
    # The font size ('10pt', '11pt' or '12pt').
    #
    # 'pointsize': '10pt',
    # Support deeply nested API/option descriptions without hitting LaTeX's
    # default four-level list limit.
    "maxlistdepth": "10",
    # Additional stuff for the LaTeX preamble.
    #
    "preamble": r"""
\usepackage{etoolbox}
\robustify\hyperlink
\usepackage[titles]{tocloft}
\usepackage{ragged2e}
\titleformat{\chapter}[hang]{\raggedright\huge\sffamily\bfseries\color{TitleColor}}
  {\thechapter}{0.6em}{}
\titlespacing*{\chapter}{0pt}{0pt}{1.2em}
\addto\captionsenglish{\renewcommand{\bibname}{References}}
\cftsetpnumwidth {1.25cm}\cftsetrmarg{1.5cm}
\setlength{\cftchapnumwidth}{0.75cm}
\setlength{\cftsecindent}{\cftchapnumwidth}
\setlength{\cftsecnumwidth}{1.25cm}
\setlength{\tymin}{40pt}
""",
    # Latex figure (float) alignment
    #
    # 'figure_align': 'htbp',
}

latex_show_pagerefs = False

# Grouping the document tree into LaTeX files. List of tuples
# (source start file, target name, title,
#  author, documentclass [howto, manual, or own class]).
latex_documents = [
    (master_doc, "SUEWS.tex", doc_name, author, "manual"),
]
# latex_logo = 'assets/img/SUEWS_LOGO.png'

# -- Options for manual page output ------------------------------------------

# One entry per manual page. List of tuples
# (source start file, name, description, authors, manual section).
man_pages = [
    (master_doc, "suews", "SUEWS Documentation", [author], 1),
]


# -- Options for Texinfo output ----------------------------------------------

# Grouping the document tree into Texinfo files. List of tuples
# (source start file, target name, title, author,
#  dir menu entry, description, category)
texinfo_documents = [
    (
        master_doc,
        "SUEWS",
        "SUEWS Documentation",
        author,
        "SUEWS",
        "One line description of project.",
        "Miscellaneous",
    ),
]


# -- Options for Epub output -------------------------------------------------
# DISABLED: epub3 builder is incompatible with Python 3.13 (imghdr module removed)
# See: https://github.com/sphinx-doc/sphinx/issues/11780

# # Bibliographic Dublin Core info.
# epub_title = project
# epub_author = author
# epub_publisher = author
# epub_copyright = copyright

# # The unique identifier of the text. This can be a ISBN number
# # or the project homepage.
# #
# # epub_identifier = ''

# # A unique identification for the text.
# #
# # epub_uid = ''

# # A list of files that should not be packed into the epub file.
# epub_exclude_files = ["search.html"]


# -- Extension configuration -------------------------------------------------
# rinoh_documents = [('index',            # top-level file (index.rst)
#                     'target',           # output (target.pdf)
#                     'Document Title',   # document title
#                     'John A. Uthor')]   # document author


import urllib.parse


def source_read_handler(app, docname, source):
    src = source[0]
    # base location for `docname`
    if ('"metadata":' in src) and ('"nbformat":' in src):
        # consider this as an ipynb
        # and do nothing
        return

    # ``rst_prolog`` prepends content before parsing, which prevents top-of-file
    # ``:orphan:`` fields from becoming document metadata. Preserve that metadata
    # explicitly and remove the source field so it is not rendered to users.
    if src.lstrip().startswith(":orphan:"):
        app.env.metadata[docname]["orphan"] = ""
        src = src.lstrip()
        src = src[len(":orphan:") :].lstrip("\n")

    if app.builder.format != "html":
        source[0] = src
        return

    # modify the issue link to provide page specific URL
    str_base = "docs/source"
    str_repo = html_context["github_repo"]

    # encode body query to be URL compliant
    str_body = f"""## Issue
<!-- Please describe the issue below this line -->

## Links
[source doc](https://github.com/UMEP-dev/{str_repo}/blob/master/{str_base}/{docname}.rst)
[Docs page]({docs_page_base_url}/{docname}.html)
"""
    str_query_body = urllib.parse.urlencode({"body": str_body})
    str_url = f"https://github.com/UMEP-dev/SUEWS/issues/new?assignees=&labels=docs&template=docs-issue-report.md&{str_query_body}&title=[Docs]{docname}"
    # Use unique link name to avoid conflict with global "GitHub Issues" in rst_prolog
    str_GHPage = f"""
.. _Report Issue for This Page: {str_url}
"""
    rendered = "\n".join([str_GHPage, src])
    source[0] = rendered.rstrip("\n")


def point_issues_button_to_chooser(app, pagename, templatename, context, doctree):
    """Send the header "Open issue" button to the issue template chooser.

    The theme links to a blank new issue, but blank issues are disabled and the
    repository limits new issues to existing contributors. The chooser lists the
    templates alongside the forum link, which tells blocked reporters where to go.
    """
    chooser_url = "https://github.com/UMEP-dev/SUEWS/issues/new/choose"
    pending = list(context.get("header_buttons", []))
    while pending:
        button = pending.pop()
        pending.extend(button.get("buttons", []))
        if button.get("label") == "source-issues-button" or "/issues/new?" in str(
            button.get("url", "")
        ):
            button["url"] = chooser_url


def organise_manual(app, doctree, docname):
    """Group the home page and promote its navigation to chapters in the PDF."""
    if app.builder.format != "latex" or docname != app.config.root_doc:
        return

    from docutils import nodes
    from sphinx import addnodes
    from sphinx.builders.latex.nodes import thebibliography

    # After Sphinx inlines the toctrees, their documents sit inside the last
    # home-page section. Move only direct entries, preserving each subtree.
    root = next(doctree.findall(nodes.section))
    introduction = nodes.section(ids=["introduction"])
    introduction += nodes.title("", "Introduction")
    introduction.extend(root.children[1:])
    root[1:] = [introduction]
    entries = app.env.toctree_includes[docname]
    bibliography = next(doctree.findall(thebibliography), None)
    for chapter in list(introduction.findall(addnodes.start_of_file)):
        if chapter["docname"] not in entries:
            continue
        chapter.parent.remove(chapter)
        if chapter["docname"] == "references" and bibliography is not None:
            # Sphinx collects citations at the end and supplies its own heading.
            # Its heading starts a new page. Place the page anchors just after
            # the first citation label so they land on that side of the break.
            section = next(chapter.findall(nodes.section))
            anchors = nodes.target(ids=section["ids"])
            bibliography[0].insert(
                1, addnodes.start_of_file("", anchors, docname=chapter["docname"])
            )
        else:
            root += chapter


# Fix for scrolling tables in the RTD-theme
# https://rackerlabs.github.io/docs-rackspace/tools/rtd-tables.html
def setup(app):
    app.connect("source-read", source_read_handler)
    app.connect("doctree-resolved", organise_manual)
    # run after sphinx_book_theme builds its header buttons (priority 501)
    app.connect("html-page-context", point_issues_button_to_chooser, priority=900)
    app.add_css_file("theme_overrides.css")
    # SUEWS brand styling (aligned with site/css/tokens.css)
    app.add_css_file("brand.css")


# Example configuration for intersphinx: refer to the Python standard library.
intersphinx_mapping = {
    "python": ("https://docs.python.org/3/", None),
    "pandas": ("http://pandas.pydata.org/pandas-docs/stable/", None),
    "xarray": ("http://xarray.pydata.org/en/stable/", None),
    "numpy": ("https://docs.scipy.org/doc/numpy/", None),
}


# -- sphinxcontrib.bibtex configuration -------------------------------------------------
bibtex_bibfiles = [
    "assets/refs/refs-SUEWS.bib",
    "assets/refs/refs-others.bib",
    "assets/refs/refs-community.bib",
]
bibtex_default_style = "refs"
bibtex_reference_style = "author_year_round"


# https://sphinxcontrib-bibtex.readthedocs.io/en/latest/usage.html#custom-inline-citation-references
import dataclasses

import sphinxcontrib.bibtex.plugin
from sphinxcontrib.bibtex.style.referencing import BracketStyle
from sphinxcontrib.bibtex.style.referencing.author_year import AuthorYearReferenceStyle

my_bracket_style = BracketStyle(
    left="(",
    right=")",
)


# @dataclasses.dataclass
class MyReferenceStyle(AuthorYearReferenceStyle):
    bracket_parenthetical: BracketStyle = my_bracket_style
    bracket_textual: BracketStyle = my_bracket_style
    bracket_author: BracketStyle = my_bracket_style
    bracket_label: BracketStyle = my_bracket_style
    bracket_year: BracketStyle = my_bracket_style


sphinxcontrib.bibtex.plugin.register_plugin(
    "sphinxcontrib.bibtex.style.referencing", "author_year_round", MyReferenceStyle
)

import unicodedata

###############################################################################################
# ref: https://titanwolf.org/Network/Articles/Article?AID=1463c485-6603-4a3c-ac34-d68c95e67f0a
from collections import Counter

from pybtex.style.labels import BaseLabelStyle


def is_japanese(string):
    for c in string:
        name = unicodedata.name(c)
        if "CJK UNIFIED" in name or "HIRAGANA" in name or "KATAKANA" in name:
            return True
    return False


class AuthorYearLabelStyle(BaseLabelStyle):
    def format_labels(self, sorted_entries):
        labels = [self.format_label(entry) for entry in sorted_entries]

        # Key to the same entry to the Unique
        counter = Counter(labels)
        counted = Counter()

        for label in labels:
            if counter[label] == 1:
                yield label
            else:
                yield label + chr(ord("a") + counted[label])
                counted.update([label])

    def format_label(self, entry):
        # Author also no year entry
        if not "author" in entry.persons and not "year" in entry.fields:
            return entry.key

        # Label is first author of Last Name Tasu year
        if "author" in entry.persons:
            num_author = len(entry.persons["author"])
            author_first = entry.persons["author"][0]
            if num_author > 2:
                if is_japanese(
                    "".join(author_first.first_names + author_first.last_names)
                ):
                    author = "".join(author_first.first_names)
                else:
                    author = "".join(author_first.last_names) + " et al."
            elif num_author == 2:
                author_second = entry.persons["author"][1]
                # print(author_first.last_names)
                if is_japanese(
                    "".join(author_first.first_names + author_first.last_names)
                ):
                    author = " and ".join(
                        [" ".join(author_first.first_names)] + author_second.first_names
                    )
                else:
                    author = " and ".join(
                        [" ".join(author_first.last_names)] + author_second.last_names
                    )
            else:
                if is_japanese(
                    "".join(author_first.first_names + author_first.last_names)
                ):
                    author = "".join(author_first.first_names)
                else:
                    author = "".join(author_first.last_names)

        else:
            author = ""

        if "year" in entry.fields:
            yeartail = entry.fields["year"][-2:]
            year = entry.fields["year"]
        else:
            yeartail = ""
            year = ""

        # return "%s %s" % (author, yeartail)
        return f"{author} {year}"


class JsaiStyle(UnsrtStyle):
    default_label_style = "author_year_label"


register_plugin("pybtex.style.labels", "author_year_label", AuthorYearLabelStyle)
register_plugin("pybtex.style.formatting", "jsai", JsaiStyle)
###############################################################################################


from pybtex.plugin import register_plugin

# https://github.com/mcmtroffaes/sphinxcontrib-bibtex/blob/develop/test/roots/test-bibliography_style_label_2/conf.py
from pybtex.style.formatting.unsrt import Style as UnsrtStyle
from pybtex.style.labels.alpha import LabelStyle as AlphaLabelStyle


class LabelStyle_APA(AlphaLabelStyle):
    def format_label(self, entry):
        return "APA"


class ApaStyle(UnsrtStyle):
    default_label_style = "apa"


register_plugin("pybtex.style.labels", "apa", LabelStyle_APA)
register_plugin("pybtex.style.formatting", "apastyle", ApaStyle)


from pybtex.plugin import register_plugin
from pybtex.style.formatting.unsrt import Style as UnsrtStyle
from pybtex.style.labels import BaseLabelStyle


# a simple label style which uses the bibtex keys for labels
class LabelStyle_key(BaseLabelStyle):
    def format_labels(self, sorted_entries):
        for entry in sorted_entries:
            yield entry.key


class LabelStyle_key(UnsrtStyle):
    default_label_style = LabelStyle_key


register_plugin("pybtex.style.formatting", "style_key", LabelStyle_key)
register_plugin("pybtex.style.labels", "style_key", LabelStyle_key)


# Custom bibliography stuff for sphinxcontrib.bibtex
class MySort_year_author_title(Sorter):
    def sort(self, entries):
        entry_dict = dict((self.sorting_key(entry), entry) for entry in entries)

        sorted_keys = sorted(entry_dict, reverse=True)
        sorted_entries = [entry_dict[key] for key in sorted_keys]
        return sorted_entries

    def sorting_key(self, entry):
        if entry.type in ("book", "inbook"):
            author_key = self.author_editor_key(entry)
        elif "author" in entry.persons:
            author_key = self.persons_key(entry.persons["author"])
        else:
            author_key = ""

        name_mon = entry.fields.get("month", "")
        try:
            num_mon = strptime(name_mon, "%b").tm_mon
        except:
            try:
                num_mon = strptime(name_mon, "%B").tm_mon
            except:
                print(entry)
                num_mon = 1

        return (
            entry.fields.get("year", ""),
            num_mon,
            # entry.fields.get("month", ""),
            author_key,
            entry.fields.get("title", ""),
        )


class MyStyle_author_year(UnsrtStyle):
    default_sorting_style = "author_year_title"
    # default_sorting_style = "year_author_title"
    default_name_style = "lastfirst"
    # default_label_style = "alpha"
    # default_label_style = 'style_key'
    default_label_style = "author_year_label"

    def format_web_refs(self, e):
        # based on urlbst output.web.refs
        return sentence[optional[self.format_doi(e)],]

    def get_book_template(self, e):
        template = toplevel[
            self.format_author_or_editor(e),
            self.format_btitle(e, "title"),
            self.format_volume_and_series(e),
            sentence[field("publisher"), self.format_edition(e), date],
            optional[sentence[self.format_isbn(e)]],
            self.format_web_refs(e),
            # tag('strong')[optional_field('note')],
        ]

        return template


register_plugin("pybtex.style.formatting", "refs", MyStyle_author_year)


class MyStyle_year_author(UnsrtStyle):
    default_sorting_style = "year_author_title"
    default_name_style = "lastfirst"
    default_label_style = "alpha"

    def format_web_refs(self, e):
        # based on urlbst output.web.refs
        return sentence[optional[self.format_doi(e)],]

    def get_book_template(self, e):
        template = toplevel[
            self.format_author_or_editor(e),
            self.format_btitle(e, "title"),
            self.format_volume_and_series(e),
            sentence[field("publisher"), self.format_edition(e), date],
            optional[sentence[self.format_isbn(e)]],
            self.format_web_refs(e),
            # tag('strong')[optional_field('note')],
        ]

        return template


register_plugin("pybtex.style.formatting", "refs_recent", MyStyle_year_author)


# reading list style
class MyStyle_author_year_note(UnsrtStyle):
    default_sorting_style = "author_year_title"
    default_label_style = "number"
    default_name_style = "lastfirst"

    def format_web_refs(self, e):
        # based on urlbst output.web.refs
        return sentence[optional[self.format_doi(e)],]

    def get_book_template(self, e):
        template = toplevel[
            self.format_author_or_editor(e),
            self.format_btitle(e, "title"),
            self.format_volume_and_series(e),
            sentence[field("publisher"), self.format_edition(e), date],
            optional[sentence[self.format_isbn(e)]],
            optional[sentence[self.format_web_refs(e)]],
            tag("strong")[optional_field("note")],
        ]

        return template

    # format_online = format_article
    # format_book = format_article


# Add the path to custom extensions
register_plugin("pybtex.style.formatting", "rl", MyStyle_author_year_note)
register_plugin("pybtex.style.sorting", "year_author_title", MySort_year_author_title)


# Add any paths that contain custom static files (such as style sheets) here,
# relative to this directory. They are copied after the builtin static files,
# so a file named "default.css" will overwrite the builtin "default.css".

# Custom CSS and JS files are loaded via setup() function above
