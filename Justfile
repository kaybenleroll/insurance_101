# Insurance 101 deck: build the image, render, export and check.
# Every recipe runs under bash with errexit and pipefail, so a failing step fails the recipe.
set shell := ["bash", "-euo", "pipefail", "-c"]

IMAGE     := "localhost/insurance101:r4.6.2"
DECKTAPE  := "docker.io/astefanutti/decktape:3.12.0"
SLIDE_SIZE := "1920x1080"
# Slides in index.html, counting the title slide and every section opener. Change it with the deck.
EXPECTED_SLIDES := "38"
WORKDIR   := "/home/rstudio/work"
PWD       := `pwd`
HOST_UID  := `id -u`
HOST_GID  := `id -g`

# Sources of index.html, as a fixed list in sorted order, and the command that hashes them. `render`
# stamps the hash into index.html and `check` recomputes it, so a source changed without a render
# fails the check (by content, so it also holds on a fresh clone). Add any new source file here.
SOURCES  := "index.qmd lib_chain.R lib_data.R lib_sim.R lib_theme.R styles.css"
SRC_HASH := "sha256sum " + SOURCES + " | sha256sum | cut -d ' ' -f 1"

# Container runtime (prefers podman if available)
OCI := `command -v podman >/dev/null 2>&1 && echo podman || echo docker`

# Run as the host user so rendered files are owned by you
OCI_FLAGS := if OCI == "podman" { "--userns=keep-id" } else { "-u " + HOST_UID + ":" + HOST_GID }
MOUNT_Z   := if OCI == "podman" { ":z" } else { "" }

# List available recipes
default:
  @just --list

# Build the image
build:
  {{OCI}} build -t {{IMAGE}} \
    --build-arg BUILD_DATE="$(date -u +'%Y-%m-%dT%H:%M:%SZ')" \
    -f Dockerfile .

# Build the image without the layer cache
rebuild:
  {{OCI}} build --no-cache -t {{IMAGE}} \
    --build-arg BUILD_DATE="$(date -u +'%Y-%m-%dT%H:%M:%SZ')" \
    -f Dockerfile .

# Render a deck to self-contained HTML (path relative to the repo root)
render deck="index.qmd":
  test -f "{{deck}}"
  {{OCI}} run --rm {{OCI_FLAGS}} \
    -v "{{PWD}}:{{WORKDIR}}{{MOUNT_Z}}" -w {{WORKDIR}} \
    {{IMAGE}} \
    quarto render "{{deck}}" --to revealjs
  test -s "{{without_extension(deck)}}.html"
  if [[ "{{deck}}" == "index.qmd" ]]; then hash=$({{SRC_HASH}}); printf '\n<!-- src-sha256: %s -->\n' "$hash" >> index.html; fi

# Export a rendered deck to PDF with decktape, offline, into .scratch/pdf/
pdf html="index.html":
  test -s "{{html}}"
  mkdir -p .scratch/pdf
  rm -f ".scratch/pdf/{{file_stem(html)}}.pdf"
  {{OCI}} run --rm --network=none {{OCI_FLAGS}} \
    -v "{{PWD}}:/slides{{MOUNT_Z}}" \
    {{DECKTAPE}} \
    --size {{SLIDE_SIZE}} \
    "/slides/{{html}}" "/slides/.scratch/pdf/{{file_stem(html)}}.pdf"
  test -s ".scratch/pdf/{{file_stem(html)}}.pdf"

# Convert the exported PDF to one PNG per slide in .scratch/png/ (host pdftoppm)
pngs html="index.html":
  test -s ".scratch/pdf/{{file_stem(html)}}.pdf"
  mkdir -p .scratch/png
  rm -f .scratch/png/{{file_stem(html)}}-*.png
  pdftoppm -png -r 60 ".scratch/pdf/{{file_stem(html)}}.pdf" ".scratch/png/{{file_stem(html)}}"
  ls .scratch/png/{{file_stem(html)}}-*.png

# Check the deck is self-contained and that no personal email or secret is published
check html="index.html":
  #!/usr/bin/env bash
  set -euo pipefail
  fail=0
  html="{{html}}"
  stem="{{file_stem(html)}}"

  # Patterns are written with bracket expressions so this file never matches itself. All of them
  # are matched without regard to case.
  email_pat='cooney[@]|[@]describedata[.]com'
  secret_pat='(PASS(WORD)?|SECRET|TOKEN|API_?KEY)[[:space:]]*[:=][[:space:]]*[^[:space:]]'
  token_pat='gh[pousr]_[A-Za-z0-9]{20,}'
  key_pat='BEGIN [A-Z ]*PRIVATE KEY'

  # Positive controls: prove the patterns can match, so an empty result is meaningful. Canaries are
  # assembled at run time (so this file holds no match) and use mixed case.
  canary() {
    local label="$1" pat="$2" text="$3"
    grep -qiE -- "$pat" <<< "$text" || { echo "FAIL: $label pattern does not match its canary"; exit 1; }
    echo "ok:   $label pattern matches its canary"
  }
  c="MCooney"; c+="@Example.org";                   canary "email (name)" "$email_pat" "$c"
  c="someone@"; c+="DescribeData.com";              canary "email (domain)" "$email_pat" "$c"
  c="Pass"; c+="word = hunter2";                    canary "secret assignment" "$secret_pat" "$c"
  c="gh"; c+="p_ABCDEFGHIJ0123456789";              canary "GitHub token" "$token_pat" "$c"
  c="-----BEGIN RSA PRIV"; c+="ATE KEY-----";       canary "private key" "$key_pat" "$c"

  # Navigation: Quarto writes `navigation-mode: vertical` as navigationMode: 'default' in the deck's
  # config (single quotes; reveal.js's own bundled literals use double quotes and are in every render).
  nav_ok() {
    grep -q -a "navigationMode: 'default'" "$1" && ! grep -q -a -E "navigationMode: '(grid|linear)'" "$1"
  }

  # Tags: every slide with an embedded figure carries exactly one of data-tag, data-source and
  # data-figure="diagram", and no section carries both a tag and a source. Reads the stream of section
  # tags and images on stdin; prints one line per problem and the diagram count last.
  tag_problems() {
    awk '
      /^<section/ {
        d++; slide[d] = ($0 ~ /id="title-slide"/ || $0 ~ /class="([^"]* )?slide( [^"]*)?"/)
        tag[d] = ($0 ~ / data-tag="/); src[d] = ($0 ~ / data-source="/)
        dia[d] = ($0 ~ / data-figure="diagram"/); img[d] = 0
        id[d] = $0; sub(/^<section id="/, "", id[d]); sub(/".*/, "", id[d])
        if (tag[d] && src[d]) print "section " id[d] " has both data-tag and data-source"
        diagrams += dia[d]; next
      }
      /^<img/ { img[d] = 1; next }
      /^<\/section>/ {
        if (slide[d] && img[d] && tag[d] + src[d] + dia[d] != 1)
          print "slide " id[d] " has a figure but not exactly one of data-tag, data-source, data-figure=\"diagram\""
        d--
      }
      END { print "diagrams " diagrams + 0 }'
  }
  tag_stream() { grep -o -a -E '<section[^>]*>|<img |</section>' "$1"; }
  tags_ok() {
    local out
    out=$(tag_problems)
    [[ "$(grep -c -v '^diagrams ' <<< "$out")" -eq 0 && "$(tail -n 1 <<< "$out")" == "diagrams 3" ]]
  }

  # Positive controls for the navigation and tag checks: each must fail on a broken input.
  c="navigationMode: 'li"; c+="near'"
  if nav_ok <(printf '%s\n' "$c"); then echo "FAIL: navigation check passes a linear deck"; exit 1; fi
  c="navigationMode: 'default'"
  if ! nav_ok <(printf '%s\n' "$c"); then echo "FAIL: navigation check fails a vertical deck"; exit 1; fi
  echo "ok:   navigation check tells vertical from linear"
  mech=.scratch/redesign/mech
  if [[ -f "$mech/mech-linear.html" && -f "$mech/mech-grid.html" && -f "$mech/mech-vertical.html" ]]; then
    if nav_ok "$mech/mech-linear.html" || nav_ok "$mech/mech-grid.html" || ! nav_ok "$mech/mech-vertical.html"; then
      echo "FAIL: navigation check does not tell the linear, grid and vertical test renders apart"; exit 1
    fi
    echo "ok:   navigation check fails the linear and grid test renders and passes the vertical one"
  fi

  # Columns: every top-level section is a plain wrapper (not itself a slide) holding a top slide and at
  # least one slide beneath it. Reads the stream of section tags on stdin; prints one line per problem
  # and the column count last.
  column_problems() {
    awk '
      /^<section/ {
        d++; s = ($0 ~ /class="([^"]* )?slide( [^"]*)?"/)
        if (d == 1) { cols++; n = 0; if (s) print "column " cols " is a lone slide, not a stack" }
        if (d == 2 && s) n++
        next
      }
      /^<\/section>/ {
        if (d == 1 && n < 2) print "column " cols " has " n " nested slides, needs a top slide and one beneath"
        d--
      }
      END { print "columns " cols + 0 }'
  }
  columns_ok() {
    local out
    out=$(column_problems)
    [[ "$(grep -c -v '^columns ' <<< "$out")" -eq 0 && "$(tail -n 1 <<< "$out")" == "columns 10" ]]
  }
  # For the canary: delete every slide beneath the top one in the first column, keeping the wrapper.
  strip_first_column() {
    awk '
      /^<section/ { d++; if (d == 1) { cols++; k = 0 } if (d == 2 && ++k > 1 && cols == 1) skip = 1 }
      !skip { print }
      /^<\/section>/ { if (d == 2) skip = 0; d-- }'
  }

  # grep returns 0 on a match, 1 on no match and 2 on error; only 1 is a pass.
  scan() {
    local label="$1" pat="$2"; shift 2
    local rc=0
    grep -E -i -a -o -n -H -- "$pat" "$@" || rc=$?
    case "$rc" in
      0) echo "FAIL: $label"; fail=1 ;;
      1) echo "ok:   $label" ;;
      *) echo "FAIL: grep error ($rc) while checking $label"; fail=1 ;;
    esac
  }

  # 1. The rendered deck exists and is self-contained.
  if [[ ! -s "$html" ]]; then
    echo "FAIL: $html is missing or empty"; exit 1
  fi
  scan "no ${stem}_files/ references in $html" "${stem}_files/" "$html"
  if [[ "$html" == "index.html" ]]; then
    hash=$({{SRC_HASH}})
    if [[ "$(tail -n 1 "$html")" == "<!-- src-sha256: $hash -->" ]]; then
      echo "ok:   $html was rendered from the current sources"
    else
      echo "FAIL: $html is stale: its src-sha256 stamp is missing or does not match the sources (run just render)"
      fail=1
    fi
  fi

  if nav_ok "$html"; then
    echo "ok:   $html navigates in sections (navigationMode 'default')"
  else
    echo "FAIL: $html does not set navigation-mode: vertical"; fail=1
  fi
  if [[ "$html" == "index.html" ]]; then
    stream=$(tag_stream "$html")
    # Canaries: drop the first data-tag, or give a tagged slide a source too; both must fail.
    if tags_ok < <(sed '0,/ data-tag="[^"]*"/s///' <<< "$stream"); then
      echo "FAIL: tag check passes a slide with its tag removed"; exit 1
    fi
    if tags_ok < <(sed '0,/ data-tag="/s// data-source="x" data-tag="/' <<< "$stream"); then
      echo "FAIL: tag check passes a slide with both a tag and a source"; exit 1
    fi
    echo "ok:   tag check fails a missing tag and a tag with a source"
    if tags_ok <<< "$stream"; then
      echo "ok:   every figure has one tag, source or diagram mark; 3 diagrams"
    else
      tag_problems <<< "$stream" | sed 's/^/FAIL: /'; fail=1
    fi
    if columns_ok < <(strip_first_column <<< "$stream"); then
      echo "FAIL: column check passes a column with nothing beneath its top slide"; exit 1
    fi
    echo "ok:   column check fails a column with nothing beneath its top slide"
    if columns_ok <<< "$stream"; then
      echo "ok:   10 columns, each a top slide with at least one slide beneath"
    else
      column_problems <<< "$stream" | sed 's/^/FAIL: /'; fail=1
    fi
  fi

  # 2. Offline export: every slide must load with no network.
  mkdir -p .scratch/check
  rm -f ".scratch/check/${stem}-offline.pdf"
  log=".scratch/check/${stem}-offline.log"
  rc=0
  {{OCI}} run --rm --network=none {{OCI_FLAGS}} \
    -v "{{PWD}}:/slides{{MOUNT_Z}}" \
    {{DECKTAPE}} --size {{SLIDE_SIZE}} \
    "/slides/$html" "/slides/.scratch/check/${stem}-offline.pdf" > "$log" 2>&1 || rc=$?
  if [[ "$rc" -ne 0 ]]; then
    cat "$log"; echo "FAIL: offline decktape export exited $rc"; fail=1
  fi
  scan "offline export loaded every resource" 'Unable to load resource|ERR_INTERNET_DISCONNECTED|net::ERR_' "$log"
  printed=$(sed -n 's/.*Printed \([0-9][0-9]*\) slides.*/\1/p' "$log" | tail -n 1)
  # Count Reveal slides: the title slide plus every section with the `slide` class.
  expected=$(grep -o -a -E '<section id="title-slide"|<section id="[^"]*" class="[^"]*\bslide\b' "$html" | wc -l)
  if [[ -z "$printed" || "$expected" -eq 0 || "$printed" -ne "$expected" ]]; then
    echo "FAIL: offline export printed '${printed:-none}' slides, expected $expected"; fail=1
  else
    echo "ok:   offline export printed all $printed slides"
  fi
  if [[ "$html" == "index.html" && "$expected" -ne {{EXPECTED_SLIDES}} ]]; then
    echo "FAIL: $html has $expected slides, expected {{EXPECTED_SLIDES}} (EXPECTED_SLIDES)"; fail=1
  fi

  # 3. No personal email or secret in tracked or about-to-be-tracked files, the deck or commit metadata.
  mapfile -d '' files < <(git ls-files -z --cached --others --exclude-standard)
  if [[ "${#files[@]}" -eq 0 ]]; then
    echo "FAIL: no tracked files found"; exit 1
  fi
  existing=()
  for f in "${files[@]}"; do [[ -f "$f" ]] && existing+=("$f"); done
  scan "no personal email in repository files" "$email_pat" "${existing[@]}"
  scan "no personal email in $html" "$email_pat" "$html"
  nonhtml=()
  for f in "${existing[@]}"; do [[ "$f" == *.html ]] || nonhtml+=("$f"); done
  scan "no secret assignments in repository files" "$secret_pat" "${nonhtml[@]}"
  scan "no GitHub token in repository files" "$token_pat" "${existing[@]}"
  scan "no private key in repository files" "$key_pat" "${existing[@]}"
  scan "no GitHub token in $html" "$token_pat" "$html"
  scan "no private key in $html" "$key_pat" "$html"

  authors=$(git log --all --format='%ae %ce')
  if [[ -z "$authors" ]]; then
    echo "FAIL: git log returned no commits"; fail=1
  else
    scan "no personal email in commit metadata" "$email_pat" <(printf '%s\n' "$authors")
  fi

  if [[ "$fail" -ne 0 ]]; then
    echo "check FAILED"; exit 1
  fi
  echo "check passed"

# Open a shell in the image with the repository mounted
shell:
  {{OCI}} run --rm -it {{OCI_FLAGS}} \
    -v "{{PWD}}:{{WORKDIR}}{{MOUNT_Z}}" -w {{WORKDIR}} \
    {{IMAGE}} bash

# Remove render intermediates and exports (keeps the committed index.html)
clean:
  rm -rf index_files .quarto .scratch/pdf .scratch/png .scratch/check
