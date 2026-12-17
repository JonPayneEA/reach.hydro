#!/usr/bin/env python3
"""Import pdmS7 into reach.hydro, keeping pdmS7's git history.

Run from anywhere inside the reach.hydro checkout, on a working branch with a clean tree.
The script is safe to re-run against a newer pdmS7: use --dry-run first, then run it for real.

    python3 tools/import-pdms7.py --dry-run
    python3 tools/import-pdms7.py --source ../PDMS7 --ref master

What it does, one commit per step:

  1. Merges pdmS7's history (unrelated histories) so that blame and the log survive.
  2. Retires the original reach.hydro PDM: its R files, tests, vignette and man pages.
  3. Assembles the package files: DESCRIPTION, NAMESPACE, LICENSE, README, .Rbuildignore.
  4. Renames pdmS7 to reach.hydro everywhere, including the compiled-code symbols.
  5. Adds the retained reach.hydro functions to the pkgdown reference, design hydrology last.

R is not needed to run it, and none of it replaces R: the NAMESPACE and man pages it writes are a
working draft. Run devtools::document(), then R CMD check and the tests, before merging.
See tools/import/README.md for the checklist.
"""
import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

DEFAULT_URL = "https://github.com/JonPayneEA/PDMS7"
DEFAULT_REF = "master"

# Files of the original reach.hydro PDM. pdm_metrics.R is generic and stays, as R/gof_metrics.R.
KEEP_AS_GOF = "R/pdm_metrics.R"
LEGACY_TEST_GLOBS = ["tests/testthat/test-pdm-state-update.R", "tests/testthat/test-legacy-*.R"]
LEGACY_VIGNETTES = ["vignettes/pdm-introduction.Rmd"]
# Built site, lockfile and history are not renamed. NEWS keeps its original wording.
RENAME_EXCLUDE = ("renv/", "docs/", "renv.lock", "NEWS.md", "tools/import-pdms7.py", "tools/import/")
S3_DROP = re.compile(r"^S3method\((print|summary),(PdmParams|PdmStateUpdate|ReachHydroResult)\)$")
NAMESPACE_ORDER = ["S3method", "export", "exportClasses", "exportMethods", "import",
                   "importFrom", "importClassesFrom", "importMethodsFrom", "useDynLib"]


class Stop(Exception):
    pass


def say(msg=""):
    print(msg, flush=True)


def git(*args, cwd, check=True):
    env = dict(os.environ, GIT_EDITOR="true", GIT_MERGE_AUTOEDIT="no")
    r = subprocess.run(["git", *args], cwd=cwd, capture_output=True, text=True, env=env)
    if check and r.returncode != 0:
        raise Stop(f"git {' '.join(args)} failed:\n{r.stdout}{r.stderr}")
    return r.stdout.rstrip("\n")


def blob(ref, path, cwd):
    r = subprocess.run(["git", "show", f"{ref}:{path}"], cwd=cwd, capture_output=True, text=True)
    return r.stdout if r.returncode == 0 else None


def tree(ref, cwd):
    return git("ls-tree", "-r", "--name-only", ref, cwd=cwd).splitlines()


def definitions(text):
    """Top-level names assigned in an R file (functions, S7 classes, constants)."""
    return set(re.findall(r"^([.A-Za-z][A-Za-z0-9_.]*)\s*(?:<-|=)\s", text, re.M))


def exports(namespace_text):
    return set(re.findall(r"^export\(([^)]+)\)$", namespace_text, re.M))


def rd_name(fn):
    return ("dot-" + fn[1:] if fn.startswith(".") else fn) + ".Rd"


class Importer:
    def __init__(self, root, source, ref, version, trailer):
        self.root, self.source, self.ref = Path(root), source, ref
        self.version, self.trailer = version, trailer
        self.tpl = self.root / "tools" / "import"
        self.ours = None      # commit of reach.hydro before the merge
        self.theirs = None    # pdmS7 commit imported
        self.problems = []

    # -- helpers --------------------------------------------------------------
    def g(self, *a, check=True):
        return git(*a, cwd=self.root, check=check)

    def read(self, rel):
        return (self.root / rel).read_text(encoding="utf-8")

    def write(self, rel, text):
        p = self.root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text, encoding="utf-8")

    def commit(self, msg, body=""):
        self.g("add", "-A")
        if not self.g("status", "--porcelain"):
            say(f"  (nothing to commit for: {msg})")
            return
        full = msg + ("\n\n" + body if body else "")
        if self.trailer:
            full += "\n\n" + self.trailer
        self.g("commit", "-q", "-m", full)
        say(f"  committed: {msg}")

    # -- step 0: preflight ------------------------------------------------------
    def preflight(self):
        say("== Preflight")
        branch = self.g("rev-parse", "--abbrev-ref", "HEAD")
        if branch in ("main", "master"):
            raise Stop(f"Refusing to run on {branch}. Use a working branch.")
        if self.g("status", "--porcelain"):
            raise Stop("The working tree is not clean. Commit or stash first.")
        if not (self.root / "R").is_dir() or "reach.hydro" not in self.read("DESCRIPTION"):
            raise Stop("This does not look like the reach.hydro checkout.")
        if (self.root / "R" / "zzz.R").exists():
            raise Stop("R/zzz.R exists already: has the import been run on this branch?")
        self.ours = self.g("rev-parse", "HEAD")
        src = Path(self.source)
        if src.exists() and git("rev-parse", "--is-shallow-repository", cwd=src) == "true":
            raise Stop(f"{src} is a shallow clone, so its history is cut short. Run "
                       f"'git -C {src} fetch --unshallow' first, or pass the GitHub URL as --source.")
        if self.g("rev-parse", "--is-shallow-repository") == "true":
            raise Stop("This reach.hydro checkout is shallow. Run 'git fetch --unshallow' first.")
        self.g("fetch", "--no-tags", "--quiet", self.source, self.ref)
        self.theirs = self.g("rev-parse", "FETCH_HEAD")
        n = self.g("rev-list", "--count", self.theirs)
        say(f"  branch {branch}; reach.hydro {self.ours[:8]}; pdmS7 {self.theirs[:8]} ({self.ref}, {n} commits)")

        th_files = tree(self.theirs, self.root)
        ou_files = tree(self.ours, self.root)
        desc = blob(self.theirs, "DESCRIPTION", self.root) or ""
        if not re.search(r"^Package:\s*pdmS7\s*$", desc, re.M):
            raise Stop("The source DESCRIPTION is not for pdmS7.")
        ver = re.search(r"^Version:\s*(\S+)", desc, re.M).group(1)
        say(f"  pdmS7 version {ver}: {sum(f.startswith('R/') for f in th_files)} R files, "
            f"{sum(f.startswith('tests/testthat/') for f in th_files)} test files, "
            f"{sum(f.startswith('vignettes/') for f in th_files)} vignette files")
        coll = sorted(set(th_files) & set(ou_files))
        say(f"  paths in both repos ({len(coll)}): " + ", ".join(coll))

        # Which reach.hydro R files survive, and what they define
        self.old_files = sorted(f for f in ou_files if re.fullmatch(r"R/pdm_[a-z_]+\.R", f)
                                and f != KEEP_AS_GOF)
        self.kept_files = sorted(f for f in ou_files if f.startswith("R/") and f.endswith(".R")
                                 and f not in self.old_files)
        old_defs = set().union(*(definitions(blob(self.ours, f, self.root)) for f in self.old_files))
        th_defs = set().union(*(definitions(blob(self.theirs, f, self.root) or "")
                                for f in th_files if f.startswith("R/") and f.endswith(".R")))
        kept_defs = {}
        for f in self.kept_files:
            for d in definitions(blob(self.ours, f, self.root)):
                kept_defs.setdefault(d, []).append(f)
        clash = sorted(d for d in kept_defs if d in th_defs)
        say(f"  retiring {len(self.old_files)} old PDM R files defining {len(old_defs)} names; "
            f"keeping {len(self.kept_files)} R files")
        # .onLoad is handled by the package-doc template, so it is not a real clash
        real = [c for c in clash if c != ".onLoad"]
        if real:
            raise Stop("Top-level names defined both in kept reach.hydro files and in pdmS7: "
                       + ", ".join(real) + "\nResolve these by hand, then add the file to the importer.")
        self.old_defs, self.th_defs = old_defs, th_defs

        # Exports
        ou_ns = blob(self.ours, "NAMESPACE", self.root)
        th_ns = blob(self.theirs, "NAMESPACE", self.root)
        ou_exp, th_exp = exports(ou_ns), exports(th_ns)
        self.dropped = {e for e in ou_exp if e in old_defs and e not in th_exp}
        self.kept_exports = ou_exp - self.dropped - th_exp
        both = ou_exp & th_exp
        say(f"  pdmS7 exports {len(th_exp)}; reach.hydro exports {len(ou_exp)}: "
            f"{len(self.dropped)} retired, {len(self.kept_exports)} kept, "
            f"{len(both)} now supplied by pdmS7 ({', '.join(sorted(both))})")
        say("  retired exports: " + ", ".join(sorted(self.dropped)))
        stray = sorted(e for e in self.kept_exports if e not in kept_defs)
        if stray:
            raise Stop("Kept exports with no definition in a kept file: " + ", ".join(stray))
        self.th_exp = th_exp

    # -- step 1: merge ------------------------------------------------------------
    def merge(self):
        say("== Step 1: merge pdmS7 history")
        r = subprocess.run(
            ["git", "merge", "--allow-unrelated-histories", "--no-ff", "-X", "theirs", "-q",
             "-m", f"Merge pdmS7 {self.theirs[:8]} into reach.hydro: history import\n\n"
                   "Brings in the whole of pdmS7's history. Where a path exists in both "
                   "repositories, this commit takes pdmS7's version. The following commits retire "
                   "the old reach.hydro PDM, assemble the package files and rename the package."
                   + (("\n\n" + self.trailer) if self.trailer else ""), "FETCH_HEAD"],
            cwd=self.root, capture_output=True, text=True,
            env=dict(os.environ, GIT_EDITOR="true"))
        unmerged = self.g("diff", "--name-only", "--diff-filter=U", check=False).splitlines()
        if r.returncode != 0 or unmerged:
            for f in unmerged:
                self.g("checkout", "--theirs", "--", f)
                self.g("add", "--", f)
            if self.g("rev-parse", "-q", "--verify", "MERGE_HEAD", check=False):
                self.g("commit", "-q", "--no-edit")
        if self.g("rev-list", "--parents", "-n1", "HEAD").count(" ") != 2:
            raise Stop("The merge did not produce a merge commit.")
        say(f"  merge commit {self.g('rev-parse', '--short', 'HEAD')}")

    def ours_blob(self, path):
        return blob(self.ours, path, self.root)

    # -- step 2: retire the old PDM -----------------------------------------------------
    def retire(self):
        say("== Step 2: retire the original reach.hydro PDM")
        for f in self.old_files:
            self.g("rm", "-q", "--", f)
        if (self.root / KEEP_AS_GOF).exists():
            self.g("mv", KEEP_AS_GOF, "R/gof_metrics.R")
        removed = 0
        for pat in LEGACY_TEST_GLOBS + LEGACY_VIGNETTES:
            for p in sorted(self.root.glob(pat)):
                self.g("rm", "-q", "--", str(p.relative_to(self.root)))
                removed += 1
        ours_man = {f for f in tree(self.ours, self.root) if f.startswith("man/")}
        for fn in sorted(self.old_defs - self.th_defs):
            rd = "man/" + rd_name(fn)
            if rd in ours_man and (self.root / rd).exists():
                self.g("rm", "-q", "--", rd)
                removed += 1
        # package documentation
        self.write("R/reach_hydro_package.R", (self.tpl / "reach_hydro_package.R.in").read_text())
        # links in the kept files to functions that no longer exist
        gone = sorted(self.dropped)
        pat = re.compile(r"\[(" + "|".join(map(re.escape, gone)) + r")\(\)\]")
        fixed = 0
        for f in self.kept_files:
            p = self.root / f
            if not p.exists():
                continue
            t = p.read_text()
            t2 = pat.sub(lambda m: f"`{m.group(1)}()`", t)
            if f == "R/reach_io_compat.R" and "NOTE (package merge)" not in t2:
                t2 = t2.replace("\n\n", "\n# NOTE (package merge): the adapters below were written for the original\n"
                                "# pdm(), which is retired. They still return plain vectors and lists. Wiring\n"
                                "# them to the new entry points is the follow-up to the import.\n\n", 1)
            if t2 != t:
                p.write_text(t2)
                fixed += 1
        say(f"  removed {len(self.old_files)} R files and {removed} test, vignette and man files; "
            f"repaired links in {fixed} kept files")
        self.commit("Retire the original reach.hydro PDM",
                    "pdmS7 replaces it wholesale. R/pdm_metrics.R stays as R/gof_metrics.R because "
                    "nse(), kge(), pbias(), far() and gof_metrics() are generic. The old tests "
                    "were separated into test-legacy-*.R before the import and are removed here.")

    # -- step 3: assemble package files ---------------------------------------------------
    @staticmethod
    def dcf(text):
        fields, order, cur = {}, [], None
        for line in text.splitlines():
            if re.match(r"^\S[^:]*:", line):
                cur = line.split(":", 1)[0]
                fields[cur] = line
                order.append(cur)
            elif cur and line.strip():
                fields[cur] += "\n" + line
        return fields, order

    def assemble(self):
        say("== Step 3: assemble DESCRIPTION, NAMESPACE, LICENSE, README, ignores")
        ours, _ = self.dcf(self.ours_blob("DESCRIPTION"))
        theirs, t_order = self.dcf(self.read("DESCRIPTION"))
        out = {}
        for k in ("Package", "Type", "Title", "Version", "Authors@R", "Description", "License", "URL",
                  "BugReports", "Encoding"):
            if k == "Version":
                out[k] = f"Version: {self.version}" if self.version else theirs["Version"]
            elif k in ours:
                out[k] = ours[k]
            elif k in theirs:
                out[k] = theirs[k]
        # Suggests: union, keeping pdmS7's constraints first
        def pkgs(block):
            body = block.split(":", 1)[1]
            return [p.strip() for p in body.replace("\n", " ").split(",") if p.strip()]
        sug = pkgs(theirs.get("Suggests", "Suggests:"))
        have = {re.split(r"[ (]", s)[0] for s in sug}
        sug += [s for s in pkgs(ours.get("Suggests", "Suggests:")) if re.split(r"[ (]", s)[0] not in have]
        theirs["Suggests"] = "Suggests: " + self.wrap(sug, quote=False)
        coll_m = re.search(r"Collate:(.*)", theirs["Collate"], re.S)
        files = re.findall(r"'([^']+\.R)'", coll_m.group(1))
        have_r = sorted(p.name for p in (self.root / "R").glob("*.R"))
        files += [f for f in have_r if f not in files]
        files = [f for f in files if f in have_r]
        theirs["Collate"] = "Collate: " + self.wrap(files)
        order = ["Depends", "Imports", "LinkingTo", "Suggests", "VignetteBuilder",
                 "Config/testthat/edition", "Roxygen", "Config/roxygen2/version", "RoxygenNote", "Collate"]
        for k in order + [k for k in t_order if k not in out and k not in order]:
            if k in theirs and k not in out:
                out[k] = theirs[k]
        self.write("DESCRIPTION", "\n".join(v for v in out.values()) + "\n")
        self.write("LICENSE", self.ours_blob("LICENSE") or "YEAR: 2026\nCOPYRIGHT HOLDER: Forecasting and Warning Team\n")

        # NAMESPACE
        th = self.read("NAMESPACE").splitlines()
        keep = [l for l in (self.ours_blob("NAMESPACE") or "").splitlines()
                if l and not l.startswith("#") and not S3_DROP.match(l)
                and not (l.startswith("export(") and l[7:-1] in self.dropped)]
        lines = {l for l in th + keep if l and not l.startswith("#")}
        def cat(l):
            return NAMESPACE_ORDER.index(l.split("(")[0]) if l.split("(")[0] in NAMESPACE_ORDER else 99
        body = sorted(lines, key=lambda l: (cat(l), l))
        self.write("NAMESPACE", "# Generated by roxygen2: do not edit by hand\n"
                                "# (A draft from tools/import-pdms7.py: run devtools::document() to regenerate.)\n\n"
                   + "\n".join(body) + "\n")

        # README: pdmS7's, with the design hydrology section appended
        rd = self.read("README.md")
        rd = rd.replace(" It remains a standalone package, with `reach.hydro` as its proposed Flode home.", "")
        rd = rd.rstrip("\n") + "\n\n---\n\n" + (self.tpl / "README-design-hydrology.md").read_text()
        self.write("README.md", rd)

        # ignore files: union
        for rel in (".Rbuildignore", ".gitignore"):
            seen, merged = set(), []
            for l in self.read(rel).splitlines() + (self.ours_blob(rel) or "").splitlines():
                if l not in seen:
                    seen.add(l)
                    merged.append(l)
            self.write(rel, "\n".join(merged) + "\n")
        rb = self.read(".Rbuildignore").splitlines()
        for extra in (r"^UPCOMING_FEATURES\.md$", r"^data-raw$"):
            if extra not in rb:
                rb.append(extra)
        self.write(".Rbuildignore", "\n".join(rb) + "\n")

        # tests entry point and the duplicate Rproj
        if (self.root / "PDMS7.Rproj").exists():
            self.g("rm", "-q", "--", "PDMS7.Rproj")
        # status of the planned features
        up = self.root / "dev/UPCOMING_FEATURES.md"
        if up.exists() and "Status at the pdmS7 import" not in up.read_text():
            t = up.read_text()
            marker = "# Upcoming Features - reach.hydro\n"
            status = (self.tpl / "upcoming-status.md").read_text()
            up.write_text(t.replace(marker, marker + "\n" + status, 1) if marker in t else status + "\n" + t)
        self.commit("Assemble DESCRIPTION, NAMESPACE, README and ignore files for the merged package",
                    "DESCRIPTION keeps reach.hydro's title, authors, licence and URLs, and takes "
                    "pdmS7's dependencies, build settings and Collate order, with the kept reach.hydro "
                    "files appended. NAMESPACE is a draft: regenerate it with devtools::document().")

    @staticmethod
    def wrap(items, width=88, indent="    ", quote=True):
        lines, cur = [], ""
        for it in items:
            tok = f"'{it}'" if quote else it + ","
            if cur and len(indent + cur + " " + tok) > width:
                lines.append(cur)
                cur = tok
            else:
                cur = (cur + " " + tok).strip()
        lines.append(cur)
        text = ("\n" + indent).join(lines).lstrip("\n")
        return text[:-1] if not quote and text.endswith(",") else text

    # -- step 4: rename ---------------------------------------------------------------------
    def rename(self):
        say("== Step 4: rename pdmS7 to reach.hydro")
        listed = [f for f in self.g("grep", "-Il", "-e", "pdmS7", "-e", "PDMS7", check=False).splitlines()
                  if not (f.startswith(RENAME_EXCLUDE) or f in RENAME_EXCLUDE)]
        options, envvars, uses = set(), set(), 0
        texts = {}
        for rel in listed:
            try:
                texts[rel] = (self.root / rel).read_text(encoding="utf-8")
            except UnicodeDecodeError:
                continue
            options |= set(re.findall(r"\bpdmS7\.[A-Za-z_]+", texts[rel]))
            envvars |= set(re.findall(r"\bPDMS7_[A-Z_]+", texts[rel]))
        changed = 0
        for rel, o in texts.items():
            t = o
            if rel.startswith("src/") or rel == "R/cpp11.R":
                t = t.replace("_pdmS7_", "_reach_hydro_").replace("R_init_pdmS7", "R_init_reach_hydro")
            t = re.sub(r"(JonPayneEA/)PDMS7/(blob|tree|raw)/master", r"\1reach.hydro/\2/main", t)
            t = t.replace("JonPayneEA/PDMS7", "JonPayneEA/reach.hydro")
            t = t.replace("jonpayneea.github.io/PDMS7", "jonpayneea.github.io/reach.hydro")
            t = t.replace("standalone; target reach.hydro", "reach.hydro")
            # R options: pdmS7.engine becomes reach.hydro.engine. Environment variables: PDMS7_USER
            # becomes REACH_HYDRO_USER. The old names are not read any more.
            t = re.sub(r"\bPDMS7_(?=[A-Z])", "REACH_HYDRO_", t)
            t = re.sub(r"\bpdmS7_(?=\d)", "reach.hydro_", t)
            t = re.sub(r"\b(pdmS7|PDMS7)\b", "reach.hydro", t)
            if t != o:
                (self.root / rel).write_text(t, encoding="utf-8")
                changed += 1
        say(f"  rewrote {changed} files; renamed {len(options)} options and {len(envvars)} environment variables")
        self.renamed_options = sorted(options)
        self.renamed_envvars = sorted(envvars)
        self.news_entry()
        left = self.g("grep", "-In", "-e", "pdmS7", "-e", "PDMS7", "--", ".", ":!renv", ":!docs",
                      ":!renv.lock", ":!NEWS.md", ":!tools", check=False).splitlines()
        if left:
            self.problems.append("pdmS7 still appears in:\n" + "\n".join("    " + l for l in left[:20]))
        self.commit("Rename pdmS7 to reach.hydro",
                    "Package name, namespace calls, library() lines, URLs and the compiled-code "
                    "registration (R_init_reach_hydro and the _reach_hydro_ symbols). The pdmS7.* "
                    "options become reach.hydro.* and the PDMS7_* environment variables become "
                    "REACH_HYDRO_*; the old names are not read. The built site in docs/ and the "
                    "history in NEWS.md keep their original wording.")

    def news_entry(self):
        news = self.root / "NEWS.md"
        if not news.exists() or "(development version)" in news.read_text():
            return
        desc = self.read("DESCRIPTION")
        ver = re.search(r"^Version:\s*(\S+)", desc, re.M).group(1)
        pairs = lambda names, new: "\n".join(f"    - `{n}` is now `{new(n)}`" for n in names)
        opts = pairs(self.renamed_options, lambda n: n.replace("pdmS7.", "reach.hydro.", 1))
        envs = pairs(self.renamed_envvars, lambda n: n.replace("PDMS7_", "REACH_HYDRO_", 1))
        gone = ", ".join(f"`{n}()`" for n in sorted(self.dropped))
        entry = f"""# reach.hydro (development version)

- **pdmS7 is now part of reach.hydro.** The package that was pdmS7 (last release {ver}) is the PDM
  of reach.hydro, and its git history is kept. The entries below were written when the package was
  called pdmS7. Read `pdmS7::` in them as `reach.hydro::`.
- **The original reach.hydro PDM is replaced.** These functions are gone: {gone}.
  `calibrate_pdm()` and `capacity_cdf()` are pdmS7's. The flow and rainfall statistics, the
  goodness-of-fit metrics, the `reach.io` adapters and the FEH, ReFH2 and FSR code are unchanged.
  The adapters (`as_pdm_input()` and others) no longer have a `pdm()` to feed. Wiring them to
  `sim_pdm()` and the calibration functions is the next step.
- **Settings were renamed.** Anything that sets them in a script, an `.Rprofile`, an `.Renviron` or
  a CI job must change. The old names are not read.
  - R options:
{opts}
  - Environment variables:
{envs}
  - The project marker file `pdms7-project.yml` keeps its name, so existing project folders are
    still found.
- **Not a release.** The version stays at {ver} until the first checked release of the merged package.

"""
        news.write_text(entry + news.read_text())

    # -- step 5: pkgdown ---------------------------------------------------------------------
    def pkgdown(self):
        say("== Step 5: pkgdown reference")
        p = self.root / "_pkgdown.yml"
        if not p.exists():
            return
        t = p.read_text()
        extra = (self.tpl / "pkgdown-reference.yml").read_text()
        if "Design hydrology" not in t:
            p.write_text(t.rstrip("\n") + "\n" + extra)
        self.commit("pkgdown: list the kept reach.hydro functions, design hydrology last")

    # -- verification (never commits) ------------------------------------------------------------
    def verify(self):
        say("== Static checks (R is not available here: these do not replace R CMD check)")
        ns = self.read("NAMESPACE")
        exp = exports(ns)
        defs = {}
        for f in sorted((self.root / "R").glob("*.R")):
            for d in definitions(f.read_text()):
                defs.setdefault(d, []).append(f.name)
        missing = sorted(e for e in exp if e not in defs)
        self.check("every export is defined in R/", not missing, ", ".join(missing[:30]))
        desc = self.read("DESCRIPTION")
        files = re.findall(r"'([^']+\.R)'", desc.split("Collate:", 1)[-1])
        have = {p.name for p in (self.root / "R").glob("*.R")}
        self.check("Collate lists exactly the files in R/", set(files) == have and len(files) == len(set(files)),
                   f"missing {sorted(have - set(files))}; absent {sorted(set(files) - have)}")
        dup = sorted(d for d, fs in defs.items() if len(fs) > 1 and d != ".onLoad")
        self.check("no top-level name is defined in two files", not dup, ", ".join(dup[:20]))
        left = sorted(f for f in self.old_files if (self.root / f).exists())
        self.check("the old PDM files are gone", not left, ", ".join(left))
        retired = sorted(self.old_defs - self.th_defs)
        call = re.compile(r"(?<![A-Za-z0-9_.])(" + "|".join(map(re.escape, retired)) + r")\(")
        hits = []
        for rel in self.kept_files + ["R/gof_metrics.R"]:
            f = self.root / rel
            if not f.exists():
                continue
            for n, line in enumerate(f.read_text().splitlines(), 1):
                code = re.sub(r'"[^"]*"|\'[^\']*\'', '""', line)
                if not code.lstrip().startswith("#") and call.search(code):
                    hits.append(f"{rel}:{n}")
        self.check("no kept code calls a retired function", not hits, ", ".join(hits[:10]))
        loaded = re.findall(r"useDynLib\((\S+?),", ns)
        self.check("useDynLib names the package", loaded == ["reach.hydro"], str(loaded))
        syms = set(re.findall(r"`(_[A-Za-z0-9_.]+)`", (self.root / "R/cpp11.R").read_text()))
        cpp = (self.root / "src/cpp11.cpp").read_text()
        bad = sorted(s for s in syms if s not in cpp or not s.startswith("_reach_hydro_"))
        self.check("compiled symbols in R/cpp11.R match src/cpp11.cpp", not bad, ", ".join(bad[:5]))
        self.check("R_init_reach_hydro is registered", "R_init_reach_hydro" in cpp)
        pk = (self.root / "_pkgdown.yml").read_text() if (self.root / "_pkgdown.yml").exists() else ""
        un = sorted(e for e in exp if not re.search(r"(?<![\w.])" + re.escape(e) + r"(?![\w.])", pk))
        if un:
            say(f"  note: {len(un)} exports are not named in _pkgdown.yml (they may be covered by "
                f"topic aliases; run pkgdown::check_pkgdown()): {', '.join(un[:12])}"
                + (" ..." if len(un) > 12 else ""))
        for pr in self.problems:
            say("  WARN " + pr)
        return not self.failed

    failed = False

    def check(self, name, ok, detail=""):
        say(f"  [{'ok' if ok else 'FAIL'}] {name}" + ("" if ok else f": {detail}"))
        if not ok:
            self.failed = True

    def run(self):
        self.preflight()
        self.merge()
        self.retire()
        self.assemble()
        self.rename()
        self.pkgdown()
        ok = self.verify()
        say("\n== Done. Still to do, on a machine with R:")
        for s in ("devtools::document()  # regenerate NAMESPACE and man/",
                  "R CMD build and R CMD check; run the whole testthat suite",
                  "run the golden-file tests (inst/golden) and compare against pdmS7's last green run",
                  "pkgdown::check_pkgdown(), then rebuild the site (docs/ still holds the pdmS7 site)",
                  "check any script, .Rprofile, .Renviron or CI job that sets the renamed options or variables"):
            say("  - " + s)
        return 0 if ok else 1


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--source", help="pdmS7 checkout or URL (default: ../PDMS7 if present, else GitHub)")
    ap.add_argument("--ref", default=DEFAULT_REF, help=f"pdmS7 branch or commit (default {DEFAULT_REF})")
    ap.add_argument("--version", help="reach.hydro version after the import (default: pdmS7's)")
    ap.add_argument("--trailer", help="text to end each commit message with")
    ap.add_argument("--dry-run", action="store_true",
                    help="run the whole import in a throwaway clone and discard it")
    ap.add_argument("--keep", action="store_true", help="with --dry-run, keep the clone and print its path")
    a = ap.parse_args()

    root = Path(git("rev-parse", "--show-toplevel", cwd=Path.cwd()))
    source = a.source
    if not source:
        sib = root.parent / "PDMS7"
        source = str(sib) if sib.is_dir() else DEFAULT_URL
    elif Path(source).exists():
        source = str(Path(source).resolve())

    work, tmp = root, None
    if a.dry_run:
        tmp = tempfile.mkdtemp(prefix="reach-hydro-dryrun-")
        branch = git("rev-parse", "--abbrev-ref", "HEAD", cwd=root)
        git("clone", "-q", "--no-hardlinks", "--branch", branch, str(root), tmp, cwd=root)
        for k in ("user.name", "user.email"):
            v = git("config", k, cwd=root, check=False)
            if v:
                git("config", k, v, cwd=tmp)
        # use the working copy of the importer's templates, committed or not
        shutil.rmtree(Path(tmp) / "tools" / "import", ignore_errors=True)
        shutil.copytree(root / "tools" / "import", Path(tmp) / "tools" / "import")
        git("add", "-A", cwd=tmp)
        if git("status", "--porcelain", cwd=tmp):
            git("-c", "user.name=dry-run", "-c", "user.email=dry-run@invalid",
                "commit", "-q", "-m", "dry run: working-copy templates", cwd=tmp)
        work = Path(tmp)
        say(f"Dry run in {work}")
    try:
        imp = Importer(work, source, a.ref, a.version, a.trailer)
        code = imp.run()
        if a.dry_run:
            say("\n== Commits the real run would make")
            say(git("log", "--oneline", "--first-parent", "-6", cwd=work))
            say("\n== Result against reach.hydro before the import")
            say(git("diff", "--shortstat", imp.ours, "HEAD", cwd=work, check=False))
        return code
    except Stop as e:
        say(f"\nSTOPPED: {e}")
        return 2
    finally:
        if tmp and not a.keep:
            shutil.rmtree(tmp, ignore_errors=True)
        elif tmp:
            say(f"Kept dry-run clone: {tmp}")


if __name__ == "__main__":
    sys.exit(main())
