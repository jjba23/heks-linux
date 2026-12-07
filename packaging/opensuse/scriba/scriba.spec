#
# spec file for package scriba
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

# Scheme sources plus a bash launcher: there is no compiled binary to
# debug, so the empty -debugsource package is skipped.
%global debug_package %{nil}

Name:           scriba
Version:        1.2.2
Release:        0
Summary:        Structured logging framework for Guile Scheme
License:        MIT
URL:            https://codeberg.org/jjba23/scriba
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  guile-json
Requires:       guile
Requires:       guile-json

%description
Scriba is a structured logging framework for Guile: log routing, formatting
and filtering, JSON logs for production, plain text and rotating files, an
auto-logger configured from the environment and dynamically scoped log
contexts.

%prep
%autosetup -n %{name}-%{version}

%build
# Nothing to build: the program is Scheme sources plus a launcher, and
# the sources are byte-compiled during %install so that they land in
# the interpreter's compiled-module directory.

%install
# Both directories are asked of Guile's pkg-config file rather than
# assumed, so the modules land where this distribution's Guile looks
# for them.
SITE_DIR="%{buildroot}$(pkg-config --variable=sitedir guile-3.0)"
CCACHE_DIR="%{buildroot}$(pkg-config --variable=siteccachedir guile-3.0)"

mkdir -p "$SITE_DIR/scriba" "$CCACHE_DIR/scriba"
cp -r src/scriba/. "$SITE_DIR/scriba/"

# Byte-compile every module so that loading it does not compile it
# again on first use.
find "$SITE_DIR/scriba" -name '*.scm' | while read -r scm_file; do
  rel_path="${scm_file#$SITE_DIR/}"
  go_file="$CCACHE_DIR/${rel_path%.scm}.go"
  mkdir -p "$(dirname "$go_file")"
  guild compile -L "$SITE_DIR" -o "$go_file" "$scm_file"
done

# Upstream's suites need Veritas, which is not packaged here, so there is no
# %check: the sources are byte-compiled above and that is the whole build.

%files
%license LICENSE
%doc README.org docs
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/scriba
%dir %{_libdir}/guile
%dir %{_libdir}/guile/3.0
%dir %{_libdir}/guile/3.0/site-ccache
%{_libdir}/guile/3.0/site-ccache/scriba

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.2.2
- Pin Guix master and the channel that carries jointhefreeworld 2.0.14, relock the flake inputs, pin the Arch source checksum for v1.2.1, and say in the docs when that checksum is pinned.
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.2.1
- Point the project's release links and packaging metadata at GitHub, where the tags and releases live, and pin the Arch source checksum from the published archive.  Serialize the test suites that share the process environment or the current logger - the auto-logger, environment-config and Artanis adapter suites - so the release gate no longer races on SCRIBA_* settings and current-logger swaps.
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.2.0
- Add the Artanis adapter: `(scriba artanis)` installs Scriba as the framework's pluggable logger, turns access lines, warnings and websocket failures into Scriba events that carry the request's fields and application context, and adopts the request's W3C trace with `#:trace #t`.  Add `(scriba trace)`, the framework-neutral half that reads and writes `traceparent`, opens root and child spans, and puts `trace-id`, `span-id` and `parent-id` on the lines written inside them.  The Artanis integration guide and the tracing guide document both; the adapter needs Artanis master, since its pluggable logger is not in the 1.3.0 release.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.1.9
- The channel is pinned at jointhefreeworld 2.0.10, which carries guile-dokgen 0.23.8: a reference page asks for its manual's index once for the page rather than once per definition.

* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.1.8
- Every asset ~dokgen~ writes is copied beside the chapter, so a published API reference no longer 404s on ~dokgen-index.json~ and ~dokgen-mermaid.js~.
* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.1.7
- Scriba builds against Guix master at ecbebf72 and the channel that carries jointhefreeworld 2.0.9; nothing else changed.
* Mon Nov 30 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.1.6
- The release logic is one ritual, the same in every project: `maak release' writes the copies, the notes, the commit, the tag, the push and the release on the forge.
