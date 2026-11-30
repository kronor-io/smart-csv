"""Helpers for _dev/sync-kronor-versions.sh and the CI job "Library with Kronor's
versions".

  entries <cabal.project>              Kronor's allow-newer entries, one per line
  scope <entries> <plan.json>          those entries scoped to the build plan
  flags <freeze> <kronor freeze> <plan.json>
                                       the freeze file with Kronor's flags added
  pinned <freeze> <plan.json>          fail unless every package in the plan
                                       has a version in the freeze file
"""

import json
import re
import sys


def field_values(text, name):
    """The values of a top-level cabal field: the rest of its line and the lines
    after it, up to the next line that starts in the first column.  Comments are
    removed."""
    values = []
    lines = text.splitlines()
    i = 0
    while i < len(lines):
        match = re.match(rf"^{re.escape(name)}\s*:(.*)$", lines[i], re.IGNORECASE)
        if not match:
            i += 1
            continue
        parts = [match.group(1)]
        i += 1
        while i < len(lines) and (lines[i][:1] in (" ", "\t") or not lines[i].strip()):
            parts.append(lines[i])
            i += 1
        values.append("\n".join(re.sub(r"--.*", "", part) for part in parts))
    return values


def split_list(value):
    return [token for token in re.split(r"[,\s]+", value) if token]


def entries(project_path):
    text = open(project_path, encoding="utf-8").read()
    for value in field_values(text, "allow-newer"):
        for token in split_list(value):
            print(token)


def load_plan(plan_path):
    """Each package's dependencies (by package name), and the local packages."""
    plan = json.load(open(plan_path, encoding="utf-8"))["install-plan"]
    name_of = {unit["id"]: unit["pkg-name"] for unit in plan}
    depends = {}
    local = set()
    for unit in plan:
        names = depends.setdefault(unit["pkg-name"], set())
        ids = list(unit.get("depends", [])) + list(unit.get("exe-depends", []))
        for component in unit.get("components", {}).values():
            ids += component.get("depends", []) + component.get("exe-depends", [])
        names.update(name_of[i] for i in ids if i in name_of)
        if unit.get("style") == "local":
            local.add(unit["pkg-name"])
    return depends, local


def scope(entries_path, plan_path):
    """Kronor's entries, scoped to the packages in the plan that use them.

    An entry for every package (*:aeson, or aeson alone) becomes one entry per
    package that depends on aeson, except the local library: its own bounds are
    what CI checks.  An entry that names the library (smart-csv:aeson) is Kronor
    relaxing it on purpose, and is kept."""
    depends, local = load_plan(plan_path)
    scoped = set()
    for token in open(entries_path, encoding="utf-8").read().split():
        if token in ("all", "*"):
            sys.exit("Kronor relaxes every bound (allow-newer: all); the library's bounds can't be checked")
        left, _, right = token.rpartition(":")
        left = left or "*"
        caret = right.startswith("^")
        dependency = right.lstrip("^")
        if left in ("*", "all"):
            packages = [p for p in depends if p not in local]
        else:
            packages = [left] if left in depends else []
        for package in packages:
            if dependency in ("*", "all"):
                targets = depends[package]
            else:
                targets = {dependency} & depends[package]
            for target in targets:
                scoped.add(f"{package}:{'^' if caret else ''}{target}")
    for entry in sorted(scoped):
        print(entry)


def constraint_entries(text):
    values = field_values(text, "constraints")
    return [entry.strip() for value in values for entry in value.split(",") if entry.strip()]


def entry_package(entry):
    return entry.split()[0].removeprefix("any.")


# Build tools cabal builds from source when the compiler install doesn't provide
# them: Kronor's dev shell does, so they are missing from a plan made there, but CI
# may build them.  Their versions are pinned whether the plan uses them or not.
BUILD_TOOLS = {"alex", "c2hs", "happy", "hsc2hs"}


def flags(freeze_path, kronor_freeze_path, plan_path):
    """The freeze file, with Kronor's flags for the packages in the plan, and
    Kronor's versions and flags of the build tools.  cabal freeze leaves out the
    flags of packages it found already built (Kronor's dev shell has them), but CI
    builds them from source and must use the same flags, such as
    aeson +ordered-keymap."""
    text = open(freeze_path, encoding="utf-8").read()
    depends, _ = load_plan(plan_path)
    entries = constraint_entries(text)
    has_flags = {entry_package(e) for e in entries if not e.startswith("any.")}
    has_version = {entry_package(e) for e in entries if e.startswith("any.")}
    for entry in constraint_entries(open(kronor_freeze_path, encoding="utf-8").read()):
        package = entry_package(entry)
        if entry.startswith("any."):
            if package in BUILD_TOOLS and package not in has_version:
                entries.append(entry)
        elif (package in depends or package in BUILD_TOOLS) and package not in has_flags:
            entries.append(entry)
    entries.sort(key=lambda e: (entry_package(e), not e.startswith("any.")))
    constraints = "constraints: " + ",\n             ".join(entries)
    other = [line for line in text.splitlines() if re.match(r"^[A-Za-z-]+\s*:", line) and not line.lower().startswith("constraints")]
    print("\n".join(other[:1] + [constraints] + other[1:]))


def pinned(freeze_path, plan_path):
    depends, local = load_plan(plan_path)
    versions = {entry_package(e) for e in constraint_entries(open(freeze_path, encoding="utf-8").read()) if e.startswith("any.")}
    missing = sorted(set(depends) - local - versions)
    if missing:
        sys.exit(
            "These packages are in the build plan but have no version in "
            f"{freeze_path}: {', '.join(missing)}.\n"
            "Run _dev/sync-kronor-versions.sh to pin Kronor's versions of them."
        )
    print(f"Every package in the plan is pinned ({len(set(depends) - local)}).")


if __name__ == "__main__":
    commands = {"entries": entries, "scope": scope, "flags": flags, "pinned": pinned}
    if len(sys.argv) < 2 or sys.argv[1] not in commands:
        sys.exit(__doc__)
    commands[sys.argv[1]](*sys.argv[2:])
