"""
Sphinx extension for SUEWS input configuration options.

This creates a separate namespace for input configuration options,
preventing collisions with output variable directives in the documentation.
"""

from typing import Any, ClassVar

from docutils.parsers.rst import directives
from sphinx import addnodes
from sphinx.directives import ObjectDescription
from sphinx.domains import Domain, Index, ObjType
from sphinx.roles import XRefRole
from sphinx.util.nodes import make_refnode


class InputOption(ObjectDescription):
    """Directive for input configuration options."""

    has_content = True
    required_arguments = 1
    optional_arguments = 0
    final_argument_whitespace = False
    option_spec: ClassVar[dict[str, Any]] = {
        **ObjectDescription.option_spec,
        "aliases": directives.unchanged,
    }

    def handle_signature(self, sig, signode):
        """Handle the signature (option name)."""
        signode += addnodes.desc_name(sig, sig)
        return sig

    def add_target_and_index(self, name, sig, signode):
        """Add target and index entries."""
        targetname = f"input-option-{sig}"
        if targetname not in self.state.document.ids:
            signode["ids"].append(targetname)
            self.state.document.note_explicit_target(signode)

            # Add to domain data
            domain = self.env.get_domain("input")
            domain.add_option(sig, self.env.docname, targetname)

            # Register any public aliases/nested paths pointing at this option
            raw_aliases = self.options.get("aliases", "")
            for alias in (part.strip() for part in raw_aliases.split(",")):
                if alias and alias != sig:
                    domain.add_option(alias, self.env.docname, targetname)

            # Add index entry
            indextext = f"{sig} (input configuration)"
            inode = addnodes.index(
                entries=[("single", indextext, targetname, "", None)]
            )
            return [inode, signode]
        return []


class InputOptionIndex(Index):
    """Index for input options."""

    name = "option"
    localname = "Input Option Index"
    shortname = "Input options"

    def generate(self, docnames=None):
        """Generate the index."""
        content = {}
        options = self.domain.data["options"]

        for name, entries in options.items():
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


class InputDomain(Domain):
    """Domain for input configuration."""

    name = "input"
    label = "Input"

    # Priority 2 (unimportant) for ubiquitous metadata fields so they do not
    # crowd out configuration parameters in search results.
    LOW_PRIORITY_OPTIONS = frozenset({"ref"})

    object_types: ClassVar[dict[str, ObjType]] = {
        "option": ObjType("parameter", "option"),
    }

    directives: ClassVar[dict[str, Any]] = {
        "option": InputOption,
    }

    roles: ClassVar[dict[str, Any]] = {
        "option": XRefRole(),
    }

    indices: ClassVar[list[type[Index]]] = [InputOptionIndex]

    initial_data: ClassVar[dict[str, Any]] = {
        "options": {},  # name -> list[(docname, targetid)]
    }

    def add_option(
        self, name: str, docname: str, targetid: str | None = None
    ) -> None:
        """Add an option (or public alias) to the domain."""
        target = targetid or f"input-option-{name}"
        entries = self.data["options"].setdefault(name, [])
        entry = (docname, target)
        if entry not in entries:
            entries.append(entry)

    def get_objects(self):
        """Yield searchable objects for Sphinx searchindex.js and inventories."""
        for name, entries in sorted(self.data["options"].items()):
            sorted_entries = sorted(entries)
            priority = 2 if name in self.LOW_PRIORITY_OPTIONS else 0
            if len(sorted_entries) == 1:
                docname, targetid = sorted_entries[0]
                yield (name, name, "option", docname, targetid, priority)
            else:
                for docname, targetid in sorted_entries:
                    doc_stem = docname.rsplit("/", 1)[-1]
                    qualified = f"{doc_stem}.{name}"
                    yield (qualified, name, "option", docname, targetid, priority)

    def resolve_xref(self, env, fromdocname, builder, typ, target, node, contnode):
        """Resolve cross-references."""
        if typ != "option":
            return None

        entries = self.data["options"].get(target)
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

        # Support docstem.option_name qualification for shared parameter names
        if "." in target:
            doc_stem, _, opt_name = target.partition(".")
            for docname, targetid in sorted(self.data["options"].get(opt_name, [])):
                if docname.rsplit("/", 1)[-1] == doc_stem:
                    return make_refnode(
                        builder, fromdocname, docname, targetid, contnode, opt_name
                    )

        return None

    def resolve_any_xref(self, env, fromdocname, builder, target, node, contnode):
        """Resolve any cross-references.

        Returns empty list to prevent conflicts with other directives.
        Input options should be referenced explicitly using :input:option:`name`
        rather than bare backticks.
        """
        return []

    def clear_doc(self, docname):
        """Clear all options from a document."""
        for name, entries in list(self.data["options"].items()):
            remaining = [entry for entry in entries if entry[0] != docname]
            if remaining:
                self.data["options"][name] = remaining
            else:
                del self.data["options"][name]

    def merge_domaindata(self, docnames, otherdata):
        """Merge data from parallel builds."""
        for name, entries in otherdata["options"].items():
            for docname, targetid in entries:
                if docname in docnames:
                    self.add_option(name, docname, targetid)


def setup(app):
    """Setup the extension."""
    app.add_domain(InputDomain)

    return {
        "version": "1.0",
        "parallel_read_safe": True,
        "parallel_write_safe": True,
    }
