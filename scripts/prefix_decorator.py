#!/usr/bin/env python3
"""Conservatively add ELEMENTAL or PURE to eligible src/ procedures.

Requires Python 3.11+, fdoc, fpm, and fypp only when a generated source is
changed. Compiler and linker options can be set in fpm.toml under
[extra.prefix_decorator]. Run from any directory; the project defaults to this
file's parent. Generated JSON files are removed when the run finishes.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tomllib
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path


HEADER = re.compile(r"\b(function|subroutine)\s+([a-z][\w]*)\s*\(", re.I)
END = re.compile(r"^\s*end\s*(?:function|subroutine)\b", re.I)
INTERFACE = re.compile(r"^\s*(?:abstract\s+)?interface\b", re.I)
END_INTERFACE = re.compile(r"^\s*end\s*interface\b", re.I)
MODULE = re.compile(r"^\s*module\s+(?!function\b|subroutine\b|procedure\b)([a-z][\w]*)\b", re.I)
SUBMODULE = re.compile(r"^\s*submodule\s*\(\s*([a-z][\w]*)[^)]*\)\s+[a-z][\w]*", re.I)
PREFIX = re.compile(r"\b(?:pure|elemental|impure)\b", re.I)
OBVIOUS_IMPURE = re.compile(
    r"\b(?:print|read|write|open|close|inquire|flush|rewind|backspace|endfile|"
    r"wait|stop|save|common|equivalence|volatile|asynchronous)\b", re.I
)


@dataclass
class Routine:
    key: str
    name: str
    path: Path
    start: int
    end: int
    header: str
    body: str
    interface: bool
    generated: bool

    @property
    def prefix(self) -> str | None:
        match = PREFIX.search(self.header)
        return match.group(0).lower() if match else None


def die(message: str) -> None:
    raise RuntimeError(message)


def run(command: list[str], root: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(command, cwd=root, text=True, capture_output=True)


def project_config(root: Path) -> list[str]:
    for name in ("ford.md", "fpm.toml"):
        file = root / name
        if not file.is_file():
            continue
        if name == "ford.md":
            return [name]
        with file.open("rb") as stream:
            data = tomllib.load(stream)
        extra = data.get("extra", {})
        if "fdoc" in extra or "ford" in extra:
            return []
    die("Need ford.md or [extra.fdoc]/[extra.ford] in fpm.toml")


def dump_links(root: Path) -> dict:
    if not shutil.which("fdoc"):
        die("fdoc is not on PATH")
    command = ["fdoc", "--dump-links", *project_config(root)]
    result = run(command, root)
    if result.returncode:
        die(f"{' '.join(command)} failed:\n{result.stderr}")
    try:
        links = json.loads(result.stdout)
    except json.JSONDecodeError as error:
        die(f"fdoc did not return JSON: {error}")
    if not isinstance(links, dict):
        die("fdoc returned a non-object JSON value")
    (root / "links.json").write_text(json.dumps(links, indent=2) + "\n")
    return links


def generated_map(root: Path) -> dict[Path, Path]:
    result = {}
    for template in (root / "fypp").glob("*.fypp"):
        if template.name == "common.fypp":
            continue
        name = template.name.removesuffix("_inc.fypp") + ".inc" if template.name.endswith("_inc.fypp") else template.name.removesuffix(".fypp") + ".f90"
        source = root / "src" / name
        if source.exists():
            result[source] = template
    return result


def read_routines(root: Path, generated: dict[Path, Path]) -> tuple[list[Routine], dict[Path, list[str]]]:
    routines = []
    files = {}
    included_owner: dict[str, str] = {}
    interface_includes: set[str] = set()
    for source in (root / "src").rglob("*.f90"):
        depth = 0
        owner = ""
        for line in source.read_text().splitlines():
            code = line.split("!", 1)[0]
            module = MODULE.match(code)
            if module:
                owner = module.group(1).lower()
            if END_INTERFACE.match(code):
                depth = max(0, depth - 1)
            elif INTERFACE.match(code):
                depth += 1
            else:
                included = re.match(r"^\s*include\s*['\"]([^'\"]+)['\"]", code, re.I)
                if included:
                    included_owner[included.group(1).lower()] = owner
                    if depth:
                        interface_includes.add(included.group(1).lower())
    for path in sorted((root / "src").rglob("*")):
        if path.suffix.lower() not in (".f90", ".f95", ".f03", ".f08", ".inc") or not path.is_file():
            continue
        lines = path.read_text().splitlines(keepends=True)
        files[path] = lines
        unit = included_owner.get(path.name.lower(), "")
        in_interface = int(path.name.lower() in interface_includes)
        stack: list[tuple[int, str, bool]] = []
        for index, line in enumerate(lines):
            code = line.split("!", 1)[0]
            if END_INTERFACE.match(code):
                in_interface = max(0, in_interface - 1)
                continue
            if INTERFACE.match(code):
                in_interface += 1
                continue
            if not stack:
                found_unit = SUBMODULE.match(code) or MODULE.match(code)
                if found_unit:
                    unit = found_unit.group(1).lower()
            if END.match(code):
                if stack:
                    start, name, declaration = stack.pop()
                    header = lines[start]
                    key = f"{unit}/{name}" if unit else name
                    routines.append(Routine(key, name, path, start, index, header,
                                            "".join(lines[start:index + 1]), declaration,
                                            path in generated))
                continue
            if code.lstrip().lower().startswith(("end ", "endfunction", "endsubroutine")):
                continue
            match = HEADER.search(code)
            if match:
                before = code[:match.start()].lower()
                if "procedure" in before or "call" in before:
                    continue
                stack.append((index, match.group(2).lower(), in_interface > 0))
    return routines, files


def graph(links: dict, routines: list[Routine]) -> tuple[dict[str, set[str]], dict[str, set[str]]]:
    keys = {r.key for r in routines if not r.interface}
    by_name: dict[str, set[str]] = defaultdict(set)
    for key in keys:
        by_name[key.rsplit("/", 1)[-1]].add(key)
    aliases: dict[str, set[str]] = defaultdict(set)
    for key, value in links.items():
        if "modprocs" not in value:
            continue
        root = key.split("/", 1)[0]
        for member in value["modprocs"]:
            target = f"{root}/{member.lower()}"
            if target in keys:
                aliases[key].add(target)
    edges: dict[str, set[str]] = defaultdict(set)
    unknown: dict[str, set[str]] = defaultdict(set)
    for key in keys:
        for name in links.get(key, {}).get("calls", []):
            options = by_name[name.lower()]
            local = {x for x in options if x.split("/", 1)[0] == key.split("/", 1)[0]}
            alias = f"{key.split('/', 1)[0]}/{name.lower()}"
            if len(local) == 1:
                edges[key].update(local)
            elif alias in aliases:
                edges[key].update(aliases[alias])
            elif len(options) == 1:
                edges[key].update(options)
            else:
                unknown[key].add(name)
        edges[key]
    return edges, unknown


def sink_order(edges: dict[str, set[str]]) -> tuple[list[str], set[str]]:
    """Depth-first postorder; report cycles rather than guessing their purity."""
    state: dict[str, int] = {}
    order: list[str] = []
    cycles: set[str] = set()
    path: list[str] = []

    def visit(node: str) -> None:
        if state.get(node) == 2:
            return
        if state.get(node) == 1:
            cycles.update(path[path.index(node):])
            return
        state[node] = 1
        path.append(node)
        for target in sorted(edges[node]):
            visit(target)
        path.pop()
        state[node] = 2
        order.append(node)

    for node in sorted(edges):
        visit(node)
    return order, cycles


def clean_body(body: str) -> str:
    # Remove comments and literals so that diagnostic text does not look like I/O.
    output = []
    for line in body.splitlines():
        result = []
        quote = None
        index = 0
        while index < len(line):
            char = line[index]
            if quote:
                if char == quote:
                    if index + 1 < len(line) and line[index + 1] == quote:
                        index += 2
                        continue
                    quote = None
                index += 1
                continue
            if char == "!":
                break
            if char in "'\"":
                quote = char
            else:
                result.append(char)
            index += 1
        output.append("".join(result))
    return "\n".join(output)


def can_be_pure(routine: Routine, edges: dict[str, set[str]], unknown: dict[str, set[str]],
                pure: set[str]) -> tuple[bool, str]:
    if routine.prefix:
        return False, f"already {routine.prefix}"
    if routine.interface:
        return False, "interface declaration"
    body = clean_body(routine.body)
    impure = OBVIOUS_IMPURE.search(re.sub(r"\berror\s+stop\b", "", body, flags=re.I))
    if impure:
        return False, f"possible side effect: {impure.group(0).lower()}"
    if unknown.get(routine.key):
        return False, "unresolved call: " + ", ".join(sorted(unknown[routine.key])[:3])
    blocked = edges[routine.key] - pure
    if blocked:
        return False, "callee is not pure: " + ", ".join(sorted(blocked)[:3])
    return True, "candidate; compiler validation required"


def can_be_elemental(routine: Routine) -> bool:
    header = routine.header.lower()
    match = re.search(r"\b(?:function|subroutine)\s+[a-z]\w*\s*\(([^)]*)\)", header)
    if not match:
        return False
    args = [x.strip() for x in match.group(1).split(",") if x.strip()]
    if not args:
        return False
    body = clean_body(routine.body).lower()
    for arg in args:
        found = False
        for line in body.splitlines()[1:]:
            if "::" not in line or not re.search(rf"\b{re.escape(arg)}\b", line.split("::", 1)[1]):
                continue
            found = True
            if re.search(r"\b(?:dimension|pointer|allocatable)\b|\b" + re.escape(arg) + r"\s*\(", line):
                return False
        if not found:
            return False
    if "function" in header:
        result = re.search(r"\bresult\s*\(\s*([a-z]\w*)\s*\)", header)
        result_name = result.group(1) if result else routine.name
        for line in body.splitlines()[1:]:
            if "::" in line and re.search(rf"\b{re.escape(result_name)}\s*\(", line.split("::", 1)[1]):
                return False
    return True


def edit_header(text: str, prefix: str) -> str:
    indent = re.match(r"\s*", text).group(0)
    return indent + prefix + " " + text[len(indent):]


def template_headers(template: Path, names: set[str]) -> list[int]:
    found = []
    for index, line in enumerate(template.read_text().splitlines()):
        match = re.search(r"\b(?:function|subroutine)\s+([^\s(]+)\s*\(", line, re.I)
        if not match or line.lstrip().startswith(("#:", "end ")):
            continue
        pattern = re.escape(match.group(1))
        pattern = re.sub(r"\\\$\\\{[^}]+\\\}\\\$", r"[a-z0-9_]+", pattern)
        if all(re.fullmatch(pattern, name, re.I) for name in names):
            found.append(index)
    return found


def generated_group(routine: Routine, routines: list[Routine], generated: dict[Path, Path]) -> tuple[Path, list[Routine], dict[Path, list[int]]]:
    template = generated[routine.path]
    group = [r for r in routines if not r.interface and r.path == routine.path]
    for index in template_headers(template, {routine.name}):
        line = template.read_text().splitlines()[index]
        match = re.search(r"\b(?:function|subroutine)\s+([^\s(]+)\s*\(", line, re.I)
        pattern = re.escape(match.group(1))
        pattern = re.sub(r"\\\$\\\{[^}]+\\\}\\\$", r"[a-z0-9_]+", pattern)
        members = [r for r in group if re.fullmatch(pattern, r.name, re.I)]
        if routine in members:
            names = {r.name for r in members}
            edits = {template: [index]}
            for other in generated.values():
                if other == template or not other.name.endswith("_inc.fypp"):
                    continue
                matches = template_headers(other, names)
                if matches:
                    edits[other] = matches
            return template, members, edits
    return template, [], {}


def apply_template_group(root: Path, prefix: str, edits: dict[Path, list[int]], generated: dict[Path, Path], fpm_args: list[str]) -> tuple[bool, str]:
    fypp = shutil.which("fypp")
    if not fypp:
        return False, "fypp is not on PATH"
    command = [fypp]
    try:
        probe_ok = run([fypp, "--version"], root).returncode == 0
    except OSError:
        probe_ok = False
    if not probe_ok:
        # Homebrew can leave a working fypp.py beside a launcher whose Python
        # interpreter was removed during an upgrade.
        scripts = list(Path(fypp).resolve().parents[1].glob("lib/python*/site-packages/fypp.py"))
        if not scripts:
            return False, "fypp launcher is broken and fypp.py was not found"
        command = [sys.executable, str(scripts[0])]
    targets = {source for source, template in generated.items() if template in edits}
    original = {path: path.read_text() for path in set(edits) | targets}
    success = False
    message = ""
    try:
        for template, indexes in edits.items():
            lines = original[template].splitlines(keepends=True)
            for index in indexes:
                if not PREFIX.search(lines[index]):
                    lines[index] = edit_header(lines[index], prefix)
            template.write_text("".join(lines))
        for source in targets:
            result = run([*command, str(generated[source].relative_to(root))], root)
            if result.returncode:
                message = result.stderr
                return False, message
            source.write_text(result.stdout)
        success, message = validate(root, fpm_args, targets | {path for path in edits if path.suffix.lower() != ".fypp"})
        return success, message
    finally:
        if not success:
            for path, content in original.items():
                path.write_text(content)



def project_fpm_args(root: Path) -> list[str]:
    with (root / "fpm.toml").open("rb") as stream:
        data = tomllib.load(stream)
    args = data.get("extra", {}).get("prefix_decorator", {}).get("fpm_args", [])
    if not isinstance(args, list) or not all(isinstance(arg, str) for arg in args):
        die("[extra.prefix_decorator].fpm_args must be an array of strings")
    return args


def validate(root: Path, fpm_args: list[str], changed: set[Path] | None = None) -> tuple[bool, str]:
    for path in changed or ():
        # fpm uses source modification times to decide what to rebuild.
        os.utime(path, None)
    result = run(["fpm", "build", *fpm_args], root)
    return result.returncode == 0, (result.stdout + result.stderr)[-3500:]


def diagnostic(message: str) -> str:
    lines = [line.strip() for line in message.splitlines() if line.strip()]
    errors = [line for line in lines if re.search(r"\b(?:error|fatal error):", line, re.I)]
    return (errors[0] if errors else (lines[-1] if lines else "unknown compiler failure"))[:250]


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("project", nargs="?", type=Path, default=Path(__file__).resolve().parents[1])
    parser.add_argument("--apply", action="store_true", help="edit eligible sources after compiler validation")
    parser.add_argument("--fpm-arg", action="append", dest="fpm_args", help="override configured fpm build arguments; repeat for each argument")
    args = parser.parse_args()
    root = args.project.resolve()
    if not (root / "src").is_dir():
        die(f"No src/ directory in {root}")
    links = dump_links(root)
    try:
        return process_project(root, args, links)
    finally:
        for name in ("links.json", "call_graph.json", "prefix_decorator_report.json"):
            (root / name).unlink(missing_ok=True)


def process_project(root: Path, args: argparse.Namespace, links: dict) -> int:
    fpm_args = args.fpm_args if args.fpm_args is not None else project_fpm_args(root)
    generated = generated_map(root)
    routines, files = read_routines(root, generated)
    edges, unknown = graph(links, routines)
    order, cycles = sink_order(edges)
    graph_data = {"nodes": sorted(edges), "edges": sorted([{"caller": a, "callee": b}
                  for a, targets in edges.items() for b in targets], key=lambda x: (x["caller"], x["callee"])),
                  "unresolved": {k: sorted(v) for k, v in sorted(unknown.items()) if v}}
    (root / "call_graph.json").write_text(json.dumps(graph_data, indent=2) + "\n")
    definitions = defaultdict(list)
    declarations = defaultdict(list)
    for routine in routines:
        (declarations if routine.interface else definitions)[routine.key].append(routine)
    pure = {k for k, group in definitions.items() if any(r.prefix in ("pure", "elemental") for r in group)}
    report: dict[str, str] = {}
    counts = defaultdict(int)
    processed_groups: set[tuple[Path, int]] = set()
    if args.apply:
        if not shutil.which("fpm"):
            die("Applying prefixes requires fpm")
        ok, message = validate(root, fpm_args)
        if not ok:
            die("Baseline fpm build failed; refusing edits:\n" + message)
    for key in order:
        group = definitions.get(key, [])
        if len(group) != 1:
            report[key] = "no unique source definition"
            continue
        routine = group[0]
        if key in cycles:
            report[key] = "recursive call cycle"
            continue
        ok, reason = can_be_pure(routine, edges, unknown, pure)
        if not ok:
            report[key] = reason
            continue
        if routine.generated:
            template, members, edits = generated_group(routine, routines, generated)
            identity = (template, next(iter(edits.get(template, [-1]))))
            if identity in processed_groups:
                continue
            processed_groups.add(identity)
            if not members or not edits:
                report[key] = "generated source: no matching template header"
                continue
            for member in members:
                for declaration in declarations.get(member.key, []):
                    if not declaration.generated:
                        edits.setdefault(declaration.path, []).append(declaration.start)
            blocked = [(r.key, can_be_pure(r, edges, unknown, pure)[1]) for r in members
                       if not can_be_pure(r, edges, unknown, pure)[0]]
            if blocked:
                for member in members:
                    report[member.key] = "template group blocked by " + blocked[0][0] + ": " + blocked[0][1]
                continue
            if not args.apply:
                for member in members:
                    report[member.key] = "candidate: generated template group"
                counts["candidates"] += len(members)
                continue
            prefixes = ["elemental", "pure"] if all(can_be_elemental(r) for r in members) else ["pure"]
            for prefix in prefixes:
                valid, message = apply_template_group(root, prefix, edits, generated, fpm_args)
                if valid:
                    for member in members:
                        pure.add(member.key)
                        report[member.key] = "added " + prefix + " via fypp"
                    counts[prefix] += len(members)
                    break
            else:
                for member in members:
                    report[member.key] = "compiler rejected template group: " + diagnostic(message)
            continue
        if not args.apply:
            report[key] = "candidate: elemental" if can_be_elemental(routine) else "candidate: pure"
            counts["candidates"] += 1
            continue
        related = [routine] + [d for d in declarations.get(key, []) if not d.generated]
        if any(d.generated for d in declarations.get(key, [])):
            report[key] = "generated interface: template group requires separate review"
            continue
        original = {r.path: r.path.read_text() for r in related}
        for prefix in (["elemental", "pure"] if can_be_elemental(routine) else ["pure"]):
            edits = defaultdict(list)
            for item in related:
                if not item.prefix:
                    edits[item.path].append(item.start)
            for path, line_numbers in edits.items():
                lines = original[path].splitlines(keepends=True)
                for line_number in line_numbers:
                    lines[line_number] = edit_header(lines[line_number], prefix)
                path.write_text("".join(lines))
            valid, message = validate(root, fpm_args, set(edits))
            if valid:
                pure.add(key)
                report[key] = "added " + prefix
                counts[prefix] += 1
                break
            for path, content in original.items():
                path.write_text(content)
        else:
            report[key] = "compiler rejected elemental/pure: " + diagnostic(message)
    (root / "prefix_decorator_report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(f"{len(edges)} routines; {len(graph_data['edges'])} resolved edges; "
          f"{sum(map(len, unknown.values()))} unresolved calls")
    print(f"{dict(counts)}; temporary JSON files removed")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (RuntimeError, OSError) as error:
        print(f"prefix_decorator: {error}", file=sys.stderr)
        sys.exit(1)
