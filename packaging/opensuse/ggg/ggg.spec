#
# spec file for package ggg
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

# ggg is Scheme sources plus a bash launcher: there is no compiled binary to
# debug, so the empty -debugsource package the build would otherwise create
# is skipped.
%global debug_package %{nil}

Name:           ggg
Version:        2.4.6
Release:        0
Summary:        SVG badge and glyph generator written in Guile Scheme
License:        MIT
URL:            https://github.com/jjba23/ggg
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  pkgconfig(guile-3.0)
Requires:       bash
Requires:       coreutils
Requires:       guile
Requires:       util-linux
Recommends:     ImageMagick
Recommends:     inkscape

%description
GGG (Guile Glyph Generator) generates the SVG badges projects use to
announce the technologies they build with, the versions they support and the
projects they appreciate.

Badges are described in ordinary Scheme files, can have one, two or three
sections, and are rendered from S-expressions, so a badge is a value in your
build rather than a screenshot.  Converting the badges to PNG is optional and
is done with ImageMagick, falling back to Inkscape.

%prep
%autosetup -n %{name}-%{version}

# The launcher is a bash script; point it at the interpreter path openSUSE
# packages are expected to use instead of relying on /usr/bin/env.
sed -i '1s|^#!%{_bindir}/env \(.*\)$|#!%{_bindir}/\1|' scripts/ggg

%build
# Nothing to build: the program is Scheme sources plus a bash launcher, and
# the sources are byte-compiled during %%install so that they land in the
# interpreter's compiled-module directory.

%install
# Both directories are asked of Guile's pkg-config file rather than assumed, so
# the compiled modules land where this distribution's Guile looks for them.
SITE_DIR="%{buildroot}$(pkg-config --variable=sitedir guile-3.0)"
CCACHE_DIR="%{buildroot}$(pkg-config --variable=siteccachedir guile-3.0)"

mkdir -p "$SITE_DIR/ggg" "$CCACHE_DIR/ggg"
cp src/ggg/*.scm "$SITE_DIR/ggg/"

# Byte-compile every module so that starting ggg does not compile it again on
# first run.
find "$SITE_DIR/ggg" -name '*.scm' | while read -r scm_file; do
  rel_path="${scm_file#$SITE_DIR/}"
  go_file="$CCACHE_DIR/${rel_path%.scm}.go"
  mkdir -p "$(dirname "$go_file")"
  guild compile -L "$SITE_DIR" -o "$go_file" "$scm_file"
done

install -D -m 0755 scripts/ggg %{buildroot}%{_bindir}/ggg

install -d "%{buildroot}%{_datadir}/ggg/resources/logos"
install -D -m 0644 resources/help.txt "%{buildroot}%{_datadir}/ggg/resources/help.txt"
install -D -m 0644 logo.svg "%{buildroot}%{_datadir}/ggg/resources/logo.svg"
cp resources/logos/*.svg "%{buildroot}%{_datadir}/ggg/resources/logos/"

%check
guile -L ./src ./test/ggg-tests.scm

%files
%license LICENSE
%doc README.org CREDITS.org
%doc glyphs/*.scm
%{_bindir}/ggg
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/ggg
%dir %{_libdir}/guile
%dir %{_libdir}/guile/3.0
%dir %{_libdir}/guile/3.0/site-ccache
%{_libdir}/guile/3.0/site-ccache/ggg
%dir %{_datadir}/ggg
%{_datadir}/ggg/resources/help.txt
%{_datadir}/ggg/resources/logo.svg
%{_datadir}/ggg/resources/logos

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.4.6
- Pin Guix master and the channel that carries jointhefreeworld 2.0.14, and relock the flake inputs.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.4.5
- The channel is pinned at jointhefreeworld 2.0.10, which carries guile-dokgen 0.23.8: a reference page asks for its manual's index once for the page rather than once per definition.

* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.4.4
- Every asset ~dokgen~ writes is copied beside the chapter, so a published API reference no longer 404s on ~dokgen-index.json~ and ~dokgen-mermaid.js~.
* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.4.3
- Builds against Guix master at ecbebf72 and the channel that carries jointhefreeworld 2.0.9; nothing else changed.
* Mon Nov 30 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.4.2
- The release logic is one ritual, the same in every project: `maak release' writes the copies, the notes, the commit, the tag, the push and the release on the forge.
* Mon Nov 09 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.22.0-1
- New upstream release: `maak production-server` starts the badge server the
  way a deployment does, so a pulled checkout and a restarted service run the
  pulled code.
* Mon Nov 09 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.21.0-1
- New upstream release: the gallery gains the builder's light/dark theme
  toggle.
* Mon Nov 09 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.20.0-1
- New upstream release: a light theme for the badge builder and the project
  mark plus the builder-style footer on the gallery.
* Mon Nov 09 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.19.0-1
- New upstream release: builder autocompletion and preview cards, a footer with
  version, build revision, license and docs, the project logo at /logo.svg and
  slightly rounder default corners.
