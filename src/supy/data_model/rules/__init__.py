"""The rules that a site has to meet, as data: one YAML file for each subject.

``core.rule`` describes the entries of a rule, and ``core.rule_file`` reads the files.
The rules are independent of each other and of their order. Loading, public
validation and the engine handoff read them only with ``SUEWS_VALIDATOR=graph``. A new
file is also named in ``meson.build``.
"""
