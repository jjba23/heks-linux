#
# spec file for package guile-dokgen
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

# Scheme sources plus a POSIX sh launcher: there is no compiled binary to
# debug, so the empty -debugsource package is skipped.
%global debug_package %{nil}

Name:           guile-dokgen
Version:        0.25.1
Release:        0
Summary:        API documentation generator for GNU Guile Scheme projects
License:        MIT
URL:            https://github.com/jjba23/guile-dokgen
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  guile-config
BuildRequires:  guile-lib
Requires:       guile
Requires:       guile-config
Requires:       guile-lib
Requires:       coreutils
Recommends:     gnuplot

# NOTE: neither guile-config nor guile-lib is packaged in openSUSE yet.  Both
# are built from this tree first -- packaging/opensuse/guile-config and
# packaging/opensuse/guile-lib -- because (config) is named by (dokgen cli)
# and (texinfo serialize) comes from guile-lib.
# gnuplot is only recommended: a plot is drawn when it is installed, and the
# diagram is kept as source when it is not.

%description
Dokgen reads a project's Guile modules and writes their API reference as
Texinfo: every exported procedure, macro, variable, parameter object and record
type, with the docstring that documents it.  The documentation is read from the
module that is loaded rather than parsed from its text, so a name the program
can call is a name the manual documents.

A docstring may carry a Mermaid or a Gnuplot diagram, drawn into the page or
kept as source when no renderer could draw it, and the renderer dokgen bundles
is copied beside each page so a published reference works without a network.

%prep
%autosetup -n %{name}-%{version}

%build
# Nothing to build: the program is Scheme sources plus a launcher, and the
# sources are byte-compiled during %install so that they land in the
# interpreter's compiled-module directory.

%install
# Both directories are asked of Guile's pkg-config file rather than assumed, so
# the modules land where this distribution's Guile looks for them.
SITE_PATH="$(pkg-config --variable=sitedir guile-3.0)"
SITE_DIR="%{buildroot}$SITE_PATH"
CCACHE_DIR="%{buildroot}$(pkg-config --variable=siteccachedir guile-3.0)"

mkdir -p "$SITE_DIR/dokgen" "$CCACHE_DIR/dokgen"
# The whole module directory is copied, not only the .scm files:
# mermaid.min.js and mermaid.LICENSE belong beside (dokgen assets), which finds
# them through the load path.
cp -r src/dokgen/. "$SITE_DIR/dokgen/"

# Byte-compile every module so that loading it does not compile it again on
# first use.
find "$SITE_DIR/dokgen" -name '*.scm' | while read -r scm_file; do
  rel_path="${scm_file#$SITE_DIR/}"
  go_file="$CCACHE_DIR/${rel_path%.scm}.go"
  mkdir -p "$(dirname "$go_file")"
  guild compile -L "$SITE_DIR" -o "$go_file" "$scm_file"
done

install -D -m 0755 bin/dokgen %{buildroot}%{_bindir}/dokgen

# The launcher falls back to $here/../src, which is right in a checkout and
# wrong under /usr/bin; the installed copy names the directory its modules went
# to instead, and $DOKGEN_LOAD_PATH still takes precedence.
sed -i "s|\$here/../src|$SITE_PATH|" %{buildroot}%{_bindir}/dokgen

# Upstream's suite needs Veritas, which is not packaged here, so there is no
# %check: the sources are byte-compiled above, which is also what proves (config)
# and (texinfo serialize) are installed where the build expects them.

%files
%license LICENSE
%doc README.org CHANGELOG.org manual
%{_bindir}/dokgen
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/dokgen
%dir %{_libdir}/guile
%dir %{_libdir}/guile/3.0
%dir %{_libdir}/guile/3.0/site-ccache
%{_libdir}/guile/3.0/site-ccache/dokgen

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.25.1
- Pin Guix master and the channel that carries jointhefreeworld 2.0.14, and relock the flake inputs.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.25.0
- The behaviour a chapter is read with is now written in TypeScript: src/dokgen/dokgen.ts is the source, checked in strict mode by tsconfig.json, and the JavaScript the module carries is compiled from it.

* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.23.7
- First openSUSE package: the modules and the Mermaid renderer beside them go under /usr/share/guile/site/3.0/dokgen and are byte-compiled into Guile's site-ccache, the launcher in /usr/bin/dokgen is upstream's with the fallback load path rewritten to the installed directory, and the texinfo manual and its generated reference ship as documentation.
