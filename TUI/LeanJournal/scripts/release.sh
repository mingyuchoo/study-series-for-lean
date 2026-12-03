#!/usr/bin/env bash
# Release pipeline for macOS and Linux:
#   dependencies -> format -> lint -> build -> test -> bundle -> installers
#
# Outputs (in dist/):
#   macOS : leanjournal-<ver>-macos-<arch>.tar.gz, leanjournal-<ver>-macos-<arch>.pkg
#   Linux : leanjournal-<ver>-linux-<arch>.tar.gz, leanjournal_<ver>_<arch>.deb,
#           leanjournal-<ver>-1.<arch>.rpm
#
# Usage: scripts/release.sh [--skip-deps]
set -euo pipefail

APP_NAME="leanjournal"
APP_ID="io.github.mingyuchoo.leanjournal"
APP_SUMMARY="Terminal outliner and journal for Org-mode graphs, written in Lean 4"
APP_URL="https://github.com/mingyuchoo/study-series-for-lean"
APP_MAINTAINER="mingyuchoo <mingyuchoo@users.noreply.github.com>"
APP_LICENSE="Unspecified"

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "${SCRIPT_DIR}/.." && pwd)"
DIST_DIR="${PROJECT_ROOT}/dist"
WORK_DIR="${DIST_DIR}/.work"
trap 'rm -rf "${WORK_DIR}"' EXIT

SKIP_DEPS=0
for arg in "$@"; do
  case "${arg}" in
    --skip-deps) SKIP_DEPS=1 ;;
    -h|--help) sed -n '2,10p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *) echo "Error: unknown option '${arg}'" >&2; exit 2 ;;
  esac
done

step() { printf '\n==> [%s/7] %s\n' "$1" "$2"; }
warn() { printf 'Warning: %s\n' "$*" >&2; }
die()  { printf 'Error: %s\n' "$*" >&2; exit 1; }
have() { command -v "$1" >/dev/null 2>&1; }

case "$(uname -s)" in
  Darwin) OS="macos" ;;
  Linux)  OS="linux" ;;
  *) die "unsupported OS '$(uname -s)'. Use scripts/release.ps1 on Windows." ;;
esac

case "$(uname -m)" in
  x86_64|amd64)  ARCH="x86_64";  DEB_ARCH="amd64" ;;
  arm64|aarch64) ARCH="aarch64"; DEB_ARCH="arm64" ;;
  *) die "unsupported architecture '$(uname -m)'." ;;
esac
# macOS convention is "arm64"; Linux/RPM convention is "aarch64".
if [[ "${OS}" == "macos" && "${ARCH}" == "aarch64" ]]; then BUNDLE_ARCH="arm64"; else BUNDLE_ARCH="${ARCH}"; fi

cd "${PROJECT_ROOT}"

# ---------------------------------------------------------------- 1. dependencies
as_root() { if [[ "$(id -u)" -eq 0 ]]; then "$@"; else sudo "$@"; fi; }

install_system_packages() {
  # Git and curl are needed to fetch the toolchain and Lake packages, a C
  # compiler (cc) builds the native terminal bindings, and dpkg-deb and
  # rpmbuild are needed for the Linux installers.
  local missing=0
  for tool in git curl cc; do have "${tool}" || missing=1; done
  if [[ "${OS}" == "linux" ]]; then
    for tool in dpkg-deb rpmbuild; do have "${tool}" || missing=1; done
  fi
  [[ "${missing}" -eq 1 ]] || return 0

  if [[ "${OS}" == "macos" ]]; then
    # git and cc ship with the Xcode Command Line Tools; curl and pkgbuild ship with macOS.
    die "git/curl/cc not found. Install the Xcode Command Line Tools: xcode-select --install"
  elif have apt-get; then
    as_root apt-get update
    as_root apt-get install -y git curl ca-certificates gcc libc6-dev dpkg rpm
  elif have dnf; then
    as_root dnf install -y git curl gcc rpm-build dpkg
  elif have yum; then
    as_root yum install -y git curl gcc rpm-build dpkg
  elif have zypper; then
    as_root zypper --non-interactive install git curl gcc rpm-build dpkg
  else
    warn "no supported package manager (apt/dnf/yum/zypper); install git, curl, a C compiler, dpkg-deb, rpmbuild manually."
  fi
}

install_lean_toolchain() {
  export PATH="${HOME}/.elan/bin:${PATH}"
  if ! have elan; then
    echo "Installing elan (Lean toolchain manager)..."
    local tmp_init
    tmp_init="$(mktemp)"
    chmod 0700 "${tmp_init}"
    if ! curl --proto '=https' --tlsv1.2 -sSfL -o "${tmp_init}" https://elan.lean-lang.org/elan-init.sh; then
      rm -f "${tmp_init}"
      die "failed to download elan-init.sh."
    fi
    sh "${tmp_init}" -y --default-toolchain none
    rm -f "${tmp_init}"
  fi
  # Running any toolchain binary inside the project makes elan install the
  # version pinned in lean-toolchain.
  lean --version
  lake --version
}

step 1 "Installing dependencies..."
if [[ "${SKIP_DEPS}" -eq 1 ]]; then
  echo "Skipped (--skip-deps)."
  export PATH="${HOME}/.elan/bin:${PATH}"
else
  install_system_packages
  install_lean_toolchain
  # Fetch and build the Lake packages pinned in lake-manifest.json (lean-fmt).
  lake build lean-fmt/lean-fmt
fi
have lake || die "'lake' was not found on PATH. Please install Lean 4 via elan."

VERSION="$(sed -n 's/.*version := v!"\([^"]*\)".*/\1/p' lakefile.lean | head -n 1)"
[[ -n "${VERSION}" ]] || die "could not read the package version from lakefile.lean."
echo "Releasing ${APP_NAME} ${VERSION} for ${OS}/${BUNDLE_ARCH}"

# ---------------------------------------------------------------- 2-5. format, lint, build, test
step 2 "Formatting code..."
lake exe lean-fmt format

step 3 "Linting code..."
lake exe lean-fmt check --fix
lake lint

step 4 "Building project..."
lake build

step 5 "Running tests..."
lake test

BINARY="${PROJECT_ROOT}/.lake/build/bin/${APP_NAME}"
[[ -x "${BINARY}" ]] || die "built executable not found at ${BINARY}."

# ---------------------------------------------------------------- 6. bundle
step 6 "Bundling..."
rm -rf "${WORK_DIR}"
mkdir -p "${WORK_DIR}"

BUNDLE_NAME="${APP_NAME}-${VERSION}-${OS}-${BUNDLE_ARCH}"
BUNDLE_DIR="${WORK_DIR}/${BUNDLE_NAME}"
mkdir -p "${BUNDLE_DIR}/bin"
install -m 0755 "${BINARY}" "${BUNDLE_DIR}/bin/${APP_NAME}"
install -m 0644 README.md "${BUNDLE_DIR}/README.md"

# Smoke-test the bundled binary before packaging it.
"${BUNDLE_DIR}/bin/${APP_NAME}" --help >/dev/null

ARTIFACTS=()
TARBALL="${DIST_DIR}/${BUNDLE_NAME}.tar.gz"
rm -f "${TARBALL}"
tar -C "${WORK_DIR}" -czf "${TARBALL}" "${BUNDLE_NAME}"
ARTIFACTS+=("${TARBALL}")
echo "Created ${TARBALL}"

# ---------------------------------------------------------------- 7. installers
# Lay the bundle out under <root>/<prefix> the way an installer will place it.
stage_root() {
  local root="$1" prefix="$2"
  mkdir -p "${root}${prefix}/bin" "${root}${prefix}/share/doc/${APP_NAME}"
  install -m 0755 "${BUNDLE_DIR}/bin/${APP_NAME}" "${root}${prefix}/bin/${APP_NAME}"
  install -m 0644 "${BUNDLE_DIR}/README.md" "${root}${prefix}/share/doc/${APP_NAME}/README.md"
}

build_pkg() {
  local root="${WORK_DIR}/pkgroot" out="${DIST_DIR}/${BUNDLE_NAME}.pkg"
  stage_root "${root}" "/usr/local"
  rm -f "${out}"
  pkgbuild --root "${root}" --identifier "${APP_ID}" --version "${VERSION}" \
    --install-location "/" "${out}"
  ARTIFACTS+=("${out}")
}

build_deb() {
  local root="${WORK_DIR}/debroot" out="${DIST_DIR}/${APP_NAME}_${VERSION}_${DEB_ARCH}.deb"
  stage_root "${root}" "/usr"
  mkdir -p "${root}/DEBIAN"
  cat > "${root}/DEBIAN/control" <<EOF
Package: ${APP_NAME}
Version: ${VERSION}
Section: utils
Priority: optional
Architecture: ${DEB_ARCH}
Depends: libc6
Maintainer: ${APP_MAINTAINER}
Homepage: ${APP_URL}
Description: ${APP_SUMMARY}
 LeanJournal is a keyboard-driven TUI outliner that reads and writes
 Org-mode journal and page files, with Helix and Emacs keymaps.
EOF
  rm -f "${out}"
  dpkg-deb --build --root-owner-group "${root}" "${out}"
  ARTIFACTS+=("${out}")
}

build_rpm() {
  local top="${WORK_DIR}/rpmbuild" root="${WORK_DIR}/rpmroot"
  case "${root}" in
    *[\"\'\`\$\;\&\|\(\)\<\>\n\r]*) die "unsafe characters in staging path '${root}'." ;;
  esac
  stage_root "${root}" "/usr"
  mkdir -p "${top}/SPECS"
  cat > "${top}/SPECS/${APP_NAME}.spec" <<EOF
%global debug_package %{nil}
%global _build_id_links none
%global __os_install_post %{nil}

Name:           ${APP_NAME}
Version:        ${VERSION}
Release:        1
Summary:        ${APP_SUMMARY}
License:        ${APP_LICENSE}
URL:            ${APP_URL}

%description
LeanJournal is a keyboard-driven TUI outliner that reads and writes
Org-mode journal and page files, with Helix and Emacs keymaps.

%install
mkdir -p %{buildroot}
cp -a "${root}/." %{buildroot}/

%files
/usr/bin/${APP_NAME}
%doc /usr/share/doc/${APP_NAME}/README.md
EOF
  rpmbuild -bb --define "_topdir ${top}" --target "${ARCH}" "${top}/SPECS/${APP_NAME}.spec"
  local built
  built="$(find "${top}/RPMS" -name '*.rpm' | head -n 1)"
  [[ -n "${built}" ]] || die "rpmbuild produced no package."
  cp -f "${built}" "${DIST_DIR}/"
  ARTIFACTS+=("${DIST_DIR}/$(basename "${built}")")
}

step 7 "Creating installers..."
if [[ "${OS}" == "macos" ]]; then
  build_pkg
else
  if have dpkg-deb; then build_deb; else warn "dpkg-deb not found; skipping .deb."; fi
  if have rpmbuild; then build_rpm; else warn "rpmbuild not found; skipping .rpm."; fi
fi

rm -rf "${WORK_DIR}"

# Checksums for everything produced by this run.
(
  cd "${DIST_DIR}"
  names=()
  for artifact in "${ARTIFACTS[@]}"; do names+=("$(basename "${artifact}")"); done
  if have sha256sum; then sha256sum "${names[@]}"; else shasum -a 256 "${names[@]}"; fi \
    > "SHA256SUMS-${OS}-${BUNDLE_ARCH}.txt"
)

printf '\nRelease artifacts:\n'
for artifact in "${ARTIFACTS[@]}"; do printf '  %s\n' "${artifact}"; done
printf '  %s\n' "${DIST_DIR}/SHA256SUMS-${OS}-${BUNDLE_ARCH}.txt"
