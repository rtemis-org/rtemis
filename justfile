# justfile
# ::rtemis::
# 2026- EDG rtemis.org

pkg := `awk '/^Package:/{print $2; exit}' DESCRIPTION`
r := env("R", "R")
rscript := env("RSCRIPT", "Rscript")
tarball_glob := pkg + "_*.tar.gz"

# Optional, and absent from a clone: the recipes that publish the generated
# schema registry need working copies of three other repositories, so they are
# kept with the notes that explain them. Everything below stands on its own.
import? '__dev/publish.just'

# Optional, and absent from a clone: recipes that read a working directory this
# package does not ship, kept with it rather than named here.
import? '__dev/plan.just'

# List available recipes
default:
    @just --list

[doc("Run a saved R development probe")]
probe script:
    {{ rscript }} "{{ script }}"

_msg msg:
    @printf '\033[38;2;108;163;160m[%s] %s\033[0m\n' "$(date '+%Y-%m-%d %H:%M:%S')" "{{ msg }}"

# Format R code with air CLI (if available)
format:
    @just _msg "─── Formatting {{ pkg }} package... ───"
    @if command -v air >/dev/null 2>&1; then \
        air format .; \
    else \
        echo "   Note: 'air' CLI not found -- skipping R code formatting."; \
    fi
    @just _msg "Done"

# Check R code formatting without modifying files (CI-friendly; fails if unformatted)
format-check:
    @just _msg "─── Checking formatting for {{ pkg }}... ───"
    @if command -v air >/dev/null 2>&1; then \
        air format --check .; \
    else \
        echo "   Error: 'air' CLI not found."; \
        exit 1; \
    fi
    @just _msg "Done"

# Generate roxygen2 documentation; fails if roxygen2 reports any problem
document: format
    @just _msg "─── Documenting {{ pkg }} package... ───"
    {{ rscript }} tools/document.R
    @just _msg "Done"

# Lint package source for unused objects (variables/arguments) with lintr
lint:
    @just _msg "─── Linting {{ pkg }} source for unused objects... ───"
    {{ rscript }} -e "l <- lintr::lint_dir('R', linters = list(lintr::object_usage_linter())); print(l); if (length(l) > 0L) quit(status = 1L)"
    @just _msg "Done"

# Check that each man/*.Rd file has \value and \examples sections
check-rd:
    @just _msg "─── Checking Rd sections for {{ pkg }}... ───"
    tools/check-rd-sections.sh man
    @just _msg "Done"

# Like check-rd but also enforces \keyword{internal} docs (data/package stay exempt)
check-rd-all:
    @just _msg "─── Checking Rd sections (incl. internal) for {{ pkg }}... ───"
    tools/check-rd-sections.sh -internal man
    @just _msg "Done"

# Spell-check package; accepted technical terms live in inst/WORDLIST (see `spell-update`)
spell:
    @just _msg "─── Spell-checking {{ pkg }}... ───"
    {{ rscript }} -e "r <- spelling::spell_check_package(); print(r); if (nrow(r) > 0L) quit(status = 1L)"
    @just _msg "Done"

# Add all current spell-check terms to inst/WORDLIST (review the diff before committing)
spell-update:
    @just _msg "─── Updating inst/WORDLIST for {{ pkg }}... ───"
    {{ rscript }} -e "spelling::update_wordlist(confirm = FALSE)"
    @just _msg "Done"

# Builds the source tarball in a temporary directory and removes the directory.
# Document, build, and install the package
install: document
    @just _msg "─── Installing {{ pkg }} package... ───"
    tmp="$(mktemp -d)" && cd "$tmp" && {{ r }} CMD build --no-build-vignettes --no-manual "{{ justfile_directory() }}" && {{ r }} CMD INSTALL {{ tarball_glob }}; status=$?; rm -rf "$tmp"; exit $status
    @just _msg "Done"

# Install and update the dependencies of the package with pak
deps:
    @just _msg "─── Installing the dependencies of {{ pkg }}... ───"
    {{ rscript }} -e "pak::local_install_deps(upgrade = TRUE)"
    @just _msg "Done"

# Run testthat::test_local(stop_on_failure = TRUE)
test:
    @just _msg "─── Running testthat tests for {{ pkg }}... ───"
    {{ rscript }} -e "testthat::test_local(stop_on_failure = TRUE)"
    @just _msg "Done"

# Measure local test coverage, including tests skipped on CRAN
coverage-local output="coverage/local":
    {{rscript}} tools/coverage-local.R {{quote(output)}}

# A filtered run takes minutes, so it wants to be started once, in the
# background, and waited on -- `<out>/verdict` is written only when the run
# ends, which makes its existence the completion signal, and `<out>/log` holds
# everything else. Wait with `until [ -f <out>/verdict ]; do sleep 15; done`.
# Do not wait on the log: it contains the test names and would match a pattern
# before the run has produced a result.
[doc("Run tests matching a filter, verdict to <out>/verdict, log to <out>/log")]
test-filter filter out="/tmp/rtemis-test":
    @mkdir -p {{ out }} && rm -f {{ out }}/verdict {{ out }}/log
    @just _msg "─── Running tests matching '{{ filter }}' for {{ pkg }}... ───"
    -@RTEMIS_TEST_FILTER='{{ filter }}' RTEMIS_TEST_OUT='{{ out }}' \
        {{ rscript }} tools/test-filter.R > {{ out }}/log 2>&1
    @cat {{ out }}/verdict 2>/dev/null || { echo "no verdict -- the run died, see {{ out }}/log"; exit 1; }
    @grep -q '^failed=0 error=0 ' {{ out }}/verdict || exit 1

[doc("Time tests under CRAN check settings, tables to <out>; files: cran (default) or all")]
test-timing out files="cran":
    {{ rscript }} tools/test-timing.R "{{ out }}" "{{ files }}"

[doc("Run opt-in parallel tests with a process deadline and persistent diagnostics")]
test-parallel out="/tmp/rtemis-parallel-diagnostic" timeout="180" filter="^parallel_outer$":
    {{ rscript }} tools/test-parallel.R {{quote(out)}} {{quote(timeout)}} {{quote(filter)}}

# Generate the complete artifact corpus without publishing or indexing it.
[doc("Generate every schema artifact into a local directory")]
schema-artifacts out:
    {{ rscript }} data-raw/generate_schemas.R "{{ out }}"
    {{ rscript }} data-raw/generate_defaults.R "{{ out }}"
    {{ rscript }} tools/defaults-conformance.R "{{ out }}/defaults/v1/corpus.json"
    {{ rscript }} data-raw/generate_authoring.R "{{ out }}"
    {{ rscript }} data-raw/generate_reporting.R "{{ out }}"
    {{ rscript }} data-raw/generate_checks.R "{{ out }}"
    {{ rscript }} data-raw/generate_checks_corpus.R "{{ out }}"
    {{ rscript }} data-raw/generate_profile_fixture.R "{{ out }}"

[doc("Generate the defaults artifact beside an existing schema corpus")]
schema-defaults out:
    {{ rscript }} data-raw/generate_defaults.R "{{ out }}"

[doc("Verify defaults generation ignores unrelated files and requires its catalog graph")]
schema-defaults-check artifacts report:
    python3 tools/schema-defaults-check.py "{{ artifacts }}" "{{ report }}"

[doc("Refresh the checks, traits, and profile fixture artifacts shipped with the package")]
checks-refresh:
    {{ rscript }} data-raw/generate_checks.R inst
    {{ rscript }} data-raw/generate_profile_fixture.R --refresh

[doc("Audit property reconstruction from an existing generated artifact corpus")]
schema-roundtrip artifacts report:
    {{ rscript }} tools/schema-roundtrip.R "{{ artifacts }}" "{{ report }}"

[doc("Compare generated artifact bytes and save both manifests")]
schema-diff before after report:
    python3 tools/schema-diff.py "{{ before }}" "{{ after }}" "{{ report }}"

[doc("Compile the real generated schema graph and validate serialized documents; `published` supplies other implementations' documents")]
schema-graph artifacts report published="":
    {{ rscript }} tools/schema-graph.R "{{ artifacts }}" "{{ report }}" "{{ published }}"

[doc("Export class-rule boundary cases for an independent JSONLogic evaluator")]
schema-rules report:
    {{ rscript }} tools/schema-rules.R "{{ report }}"

[doc("Export supervised result relation cases for foreign evaluators")]
result-rules report:
    {{ rscript }} tools/result-rules.R "{{ report }}"

# Check the full generated corpus and compare shipped artifacts without
# modifying them. `checks-refresh` explicitly updates those package copies.
[doc("Generate schemas + defaults + checks into a throwaway directory to assert the contracts")]
schemas-check:
    @just _msg "─── Checking schema generation for {{ pkg }}... ───"
    @dir=$(mktemp -d); trap 'rm -rf "$dir"' EXIT; \
        just schema-artifacts "$dir" && \
        just schema-defaults-check "$dir" "$dir/defaults-check.json" && \
        { diff -u inst/checks/v1/checks.json "$dir/checks/v1/checks.json" && \
          diff -u inst/traits/v1/traits.json "$dir/traits/v1/traits.json" && \
          diff -u inst/profile/fixture.json "$dir/profile/v1/fixture.json"; } || { \
            echo "   Generation or artifact comparison failed; inspect the diagnostics above."; \
            echo "   For shipped checks/traits/profile drift, run 'just checks-refresh' and review the diff."; \
            exit 1; \
        }
    @just _msg "Done"

# Build the source tarball
build: clean
    @just _msg "─── Building {{ pkg }} package... ───"
    {{ r }} CMD build .
    @just _msg "Done"

# Run R CMD check on the built tarball (pass extra flags, e.g. `just check --as-cran`)
check *flags: build
    @just _msg "─── Running R CMD check {{ flags }} on {{ pkg }}... ───"
    {{ r }} CMD check {{ tarball_glob }} {{ flags }}
    rm -f {{ tarball_glob }}
    @just _msg "Done"

# NOT_CRAN unset selects the CRAN tests; _R_CHECK_DONTTEST_EXAMPLES_=false runs
# one examples pass without \donttest code, as win-builder does (`--as-cran` adds
# a second pass with --run-donttest).
[doc("Run R CMD check --as-cran as CRAN runs it")]
check-cran *flags: build
    @just _msg "─── Running R CMD check --as-cran {{ flags }} on {{ pkg }}... ───"
    env -u NOT_CRAN _R_CHECK_DONTTEST_EXAMPLES_=false {{ r }} CMD check {{ tarball_glob }} --as-cran {{ flags }}
    rm -f {{ tarball_glob }}
    @just _msg "Done"

# Run R CMD check --as-cran --no-tests, as `check-cran`
check-cran-no-tests: (check-cran "--no-tests")

# Check URLs in package documentation with urlchecker
urls:
    @just _msg "─── Checking URLs for {{ pkg }}... ───"
    {{ rscript }} -e "urlchecker::url_check()"
    @just _msg "Done"

# Build package manual (PDF)
manual:
    @just _msg "─── Building manual for {{ pkg }}... ───"
    {{ r }} CMD Rd2pdf . --output={{ pkg }}.pdf
    @just _msg "Done"

# Build pkgdown site
site:
    @just _msg "─── Building pkgdown site for {{ pkg }}... ───"
    {{ rscript }} -e "pkgdown::build_site()"
    @just _msg "Done"

# Run rhub checks across CRAN platforms
rhub-check:
    @just _msg "─── Running rhub checks for {{ pkg }}... ───"
    {{ rscript }} -e "rhub::rhub_check(platforms = c('linux', 'macos-arm64', 'windows'))"
    @just _msg "Done"

# Run reverse dependency checks
revdep:
    @just _msg "─── Running reverse dependency checks for {{ pkg }}... ───"
    {{ rscript }} -e "revdepcheck::revdep_reset()"
    {{ rscript }} -e "revdepcheck::revdep_check(num_workers = 6)"
    @just _msg "Done"

# Remove tarballs and .Rcheck output
clean:
    @just _msg "─── Cleaning build artifacts... ───"
    rm -rf {{ pkg }}.Rcheck
    rm -f {{ tarball_glob }}
    @just _msg "Done"

[doc("Export R defaults conformance cases for shared consumers")]
defaults-conformance out:
    {{ rscript }} tools/defaults-conformance.R "{{ out }}"
