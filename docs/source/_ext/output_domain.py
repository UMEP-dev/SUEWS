"""
Sphinx extension for SUEWS output variables.

This creates a separate namespace for output variables,
preventing collisions with YAML configuration options in the documentation.
"""

from typing import Any, ClassVar

from sphinx import addnodes
from sphinx.directives import ObjectDescription
from sphinx.domains import Domain, Index, ObjType
from sphinx.roles import XRefRole
from sphinx.util.nodes import make_refnode


class OutputVariable(ObjectDescription):
    """Directive for SUEWS output variables."""

    has_content = True
    required_arguments = 1
    optional_arguments = 0
    final_argument_whitespace = False

    def handle_signature(self, sig, signode):
        """Handle the signature (variable name)."""
        signode += addnodes.desc_name(sig, sig)
        return sig

    def add_target_and_index(self, name, sig, signode):
        """Add target and index entries."""
        targetname = f"output-variable-{sig}"
        if targetname not in self.state.document.ids:
            signode["ids"].append(targetname)
            self.state.document.note_explicit_target(signode)

            # Add to domain data
            domain = self.env.get_domain("output")
            domain.add_variable(sig, self.env.docname, targetname)

            # Add index entry
            indextext = f"{sig} (output variable)"
            inode = addnodes.index(
                entries=[("single", indextext, targetname, "", None)]
            )
            return [inode, signode]
        return []


class OutputVariableIndex(Index):
    """Index for output variables."""

    name = "variable"
    localname = "Output Variable Index"
    shortname = "Output variables"

    def generate(self, docnames=None):
        """Generate the index."""
        content = {}
        variables = self.domain.data["variables"]

        for name, entries in variables.items():
            filtered = [
                (docname, targetid)
                for docname, targetid in sorted(entries)
                if docnames is None or docname in docnames
            ]
            if not filtered:
                continue
            letter = name[0].upper()
            bucket = content.setdefault(letter, [])
            multi = len(filtered) > 1
            for docname, targetid in filtered:
                extra = docname.rsplit("/", 1)[-1] if multi else ""
                bucket.append((
                    name,  # name
                    0,  # subtype
                    docname,  # docname
                    targetid,  # target
                    extra,  # extra
                    "",  # qualifier
                    "",  # description
                ))

        # Sort entries
        for entries in content.values():
            entries.sort(key=lambda x: (x[0].lower(), x[4].lower()))

        # Return content and collapse flag (True = collapse same sub-entries)
        return sorted(content.items()), True


class OutputDomain(Domain):
    """Domain for SUEWS output variables."""

    name = "output"
    label = "Output"

    object_types: ClassVar[dict[str, ObjType]] = {
        "variable": ObjType("variable", "variable"),
    }

    directives: ClassVar[dict[str, Any]] = {
        "variable": OutputVariable,
    }

    roles: ClassVar[dict[str, Any]] = {
        "variable": XRefRole(),
    }

    indices: ClassVar[list[type[Index]]] = [OutputVariableIndex]

    initial_data: ClassVar[dict[str, Any]] = {
        "variables": {},  # name -> list[(docname, targetid)]
    }

    def add_variable(
        self, name: str, docname: str, targetid: str | None = None
    ) -> None:
        """Add a variable to the domain."""
        target = targetid or f"output-variable-{name}"
        entries = self.data["variables"].setdefault(name, [])
        entry = (docname, target)
        if entry not in entries:
            entries.append(entry)

    def get_objects(self):
        """Yield searchable output variables for Sphinx searchindex.js."""
        for name, entries in sorted(self.data["variables"].items()):
            sorted_entries = sorted(entries)
            if len(sorted_entries) == 1:
                docname, targetid = sorted_entries[0]
                yield (name, name, "variable", docname, targetid, 1)
            else:
                for docname, targetid in sorted_entries:
                    group = docname.rsplit("/", 1)[-1]
                    qualified = f"{group}.{name}"
                    yield (qualified, name, "variable", docname, targetid, 1)

    def resolve_xref(self, env, fromdocname, builder, typ, target, node, contnode):
        """Resolve cross-references."""
        if typ != "variable":
            return None

        entries = self.data["variables"].get(target)
        if entries:
            for docname, targetid in entries:
                if docname == fromdocname:
                    return make_refnode(
                        builder, fromdocname, docname, targetid, contnode, target
                    )
            docname, targetid = sorted(entries)[0]
            return make_refnode(
                builder, fromdocname, docname, targetid, contnode, target
            )

        if "." in target:
            group, _, var_name = target.partition(".")
            for docname, targetid in sorted(self.data["variables"].get(var_name, [])):
                if docname.rsplit("/", 1)[-1] == group:
                    return make_refnode(
                        builder, fromdocname, docname, targetid, contnode, var_name
                    )

        return None

    def resolve_any_xref(self, env, fromdocname, builder, target, node, contnode):
        """Resolve any cross-references.

        Returns empty list to prevent conflicts with other directives.
        Output variables should be referenced explicitly using :output:variable:`name`
        rather than bare backticks.
        """
        return []

    def clear_doc(self, docname):
        """Clear all variables from a document."""
        for name, entries in list(self.data["variables"].items()):
            remaining = [entry for entry in entries if entry[0] != docname]
            if remaining:
                self.data["variables"][name] = remaining
            else:
                del self.data["variables"][name]

    def merge_domaindata(self, docnames, otherdata):
        """Merge data from parallel builds."""
        for name, entries in otherdata["variables"].items():
            for docname, targetid in entries:
                if docname in docnames:
                    self.add_variable(name, docname, targetid)


def setup(app):
    """Setup the extension."""
    app.add_domain(OutputDomain)

    return {
        "version": "1.0",
        "parallel_read_safe": True,
        "parallel_write_safe": True,
    }
