#
# spec file for package olive-css
#
# Copyright (c) 2026 SUSE LLC and contributors
#
# All modifications and additions to the file contributed by third parties
# remain the property of their copyright owners, unless otherwise agreed
# upon. The license for this file, and modifications and additions to the
# file, is the same license as for the pristine package itself (unless the
# license for the pristine package is not an Open Source License, in which
# case the license is the MIT License). An "Open Source License" is a
# license that conforms to the Open Source Definition (Version 1.9)
# published by the Open Source Initiative.

# Please submit bugfixes or comments via http://bugs.opensuse.org/
#

# Copied from olive-css's own tree by this repository.  openSUSE has no package
# for it, and iter-vitae's %check imports (olive-css tree-shaking) - the
# stylesheets that program ships are generated and pruned with this library.
# The Void template, the Debian changelog and this spec have to name one
# release, and `maak rpm-build' refuses to build when they disagree.

# Scheme sources plus a bash launcher: there is no compiled binary to
# debug, so the empty -debugsource package is skipped.
%global debug_package %{nil}

Name:           olive-css
Version:        2.3.2
Release:        0
Summary:        Utility-class CSS framework written in Guile Scheme
License:        MIT
URL:            https://github.com/jjba23/olive-css
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  veritas
Requires:       guile

# veritas is produced by the same packaging batch; build it first.

%description
Olive CSS is a utility-first CSS framework whose classes are generated from
Guile Scheme. It produces a single stylesheet with the utilities a page uses
and can tree-shake the result down to those classes.

%prep
%autosetup -n %{name}-%{version}

%build
# Nothing to build: the program is Scheme sources plus a launcher, and
# the sources are byte-compiled during %install so that they land in
# the interpreter's compiled-module directory.

%install
# Both directories are asked of Guile's pkg-config file rather than
# assumed, so the modules land where this distribution's Guile looks
# for them.  The launcher is the command the package exists for.
SITE_DIR="%{buildroot}$(pkg-config --variable=sitedir guile-3.0)"
CCACHE_DIR="%{buildroot}$(pkg-config --variable=siteccachedir guile-3.0)"
install -Dm755 bin/olive-css "%{buildroot}%{_bindir}/olive-css"

mkdir -p "$SITE_DIR/olive-css" "$CCACHE_DIR/olive-css"
cp -r src/olive-css/. "$SITE_DIR/olive-css/"

# Byte-compile every module so that loading it does not compile it
# again on first use.
find "$SITE_DIR/olive-css" -name '*.scm' | while read -r scm_file; do
  rel_path="${scm_file#$SITE_DIR/}"
  go_file="$CCACHE_DIR/${rel_path%.scm}.go"
  mkdir -p "$(dirname "$go_file")"
  guild compile -L "$SITE_DIR" -o "$go_file" "$scm_file"
done

%check
VERITAS_TEST_TYPE=unit VERITAS_RUN_BENCHMARKS=false guile --fresh-auto-compile -L ./src -L ./test -L . -c '((@ (veritas runner) run-tests))'

%files
%license LICENSE
%doc README.org CHANGELOG.org docs/*.org
%{_bindir}/olive-css
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/olive-css
%dir %{_libdir}/guile
%dir %{_libdir}/guile/3.0
%dir %{_libdir}/guile/3.0/site-ccache
%{_libdir}/guile/3.0/site-ccache/olive-css

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.3.2
- Pin Guix master and the channel that carries jointhefreeworld 2.0.14, relock the flake inputs, refresh the README, and update the Arch checksum for v2.3.1.
* Fri Dec 04 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.3.1
- New upstream release: the README's pipeline diagram is drawn from one source whose palette is the Mermaid init directive, so one SVG suits a light and a dark reader, and a literal `@` in a docstring no longer stops the API reference - dokgen reads each docstring as Texinfo, where `@` opens a command.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.3.0
- New upstream release: `scan-mode' reads a program's Scheme sources as well as its markup, so a stylesheet is pruned against the classes a program writes rather than the ones its markup mentions; the fonts, customization and tree-shaking chapters of the manual follow it.

* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.0.15
- The channel is pinned at jointhefreeworld 2.0.10, which carries guile-dokgen 0.23.8: a reference page asks for its manual's index once for the page rather than once per definition.
