"""The rules that a site has to meet, as data: one YAML file for each subject.

``core.rule`` describes the entries of a rule, and ``core.rule_file`` reads the files.
The rules are independent of each other and of their order. Nothing in loading, public
validation or the engine handoff reads them. A new file is also named in
``meson.build``.
"""
