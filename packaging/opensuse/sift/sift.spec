#
# spec file for package sift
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

Name:           sift
Version:        1.45.1
Release:        0
Summary:        Formatter and linter for Scheme, Racket, Emacs Lisp and Common Lisp
License:        MIT
URL:            https://github.com/jjba23/sift
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  pkgconfig(guile-3.0)
Requires:       guile
Requires:       bash
Requires:       coreutils

# Guile is the whole interpreter sift needs.  bash and coreutils are what the
# pre-commit hook `sift install-hooks' writes and the pipelines its output is
# meant for assume.  gzip, curl and tar buy one feature each -- reading a
# compressed source, and fetching a standard library the documentation names as
# an archive -- and sift reports a missing program and skips the feature, so
# they are not required here.

%description
sift formats and lints Scheme, Racket, Emacs Lisp and Common Lisp without
losing a byte: every comment, blank line and reader prefix is read into a node
of its own, so formatting is reversible and idempotent, and the dialect a file
is written in decides which rules apply to it.

The same tree answers a pipeline and an editor: reports as text, JSON, SARIF or
GitHub annotations, YAML configuration that is data rather than code, a
catalogue of checkers that can be queried one by one, a pre-commit hook, and a
language server over the reader.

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

mkdir -p "$SITE_DIR/sift" "$CCACHE_DIR/sift"
cp -r src/sift/. "$SITE_DIR/sift/"

# Byte-compile every module so that loading it does not compile it again on
# first use.
find "$SITE_DIR/sift" -name '*.scm' | while read -r scm_file; do
  rel_path="${scm_file#$SITE_DIR/}"
  go_file="$CCACHE_DIR/${rel_path%.scm}.go"
  mkdir -p "$(dirname "$go_file")"
  guild compile -L "$SITE_DIR" -o "$go_file" "$scm_file"
done

install -D -m 0755 bin/sift %{buildroot}%{_bindir}/sift

# The launcher puts $here/../src on Guile's load path, which is right in a
# checkout and wrong under /usr/bin; the installed copy names the directory its
# modules went to instead, and $SIFT_LOAD_PATH still takes precedence.
sed -i "s|\"\$here/../src\"|\"$SITE_PATH\"|" %{buildroot}%{_bindir}/sift

# Upstream's suite needs Veritas, which is not packaged here, so there is no
# %check: the sources are byte-compiled above and that is the whole build.

%files
%license LICENSE
%doc README.org doc
%{_bindir}/sift
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/sift
%dir %{_libdir}/guile
%dir %{_libdir}/guile/3.0
%dir %{_libdir}/guile/3.0/site-ccache
%{_libdir}/guile/3.0/site-ccache/sift

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.45.1
- Pin Guix master and the channel that carries jointhefreeworld 2.0.14, relock the flake inputs, and name v1.45.0 in the formula and the Void template.
* Sun Dec 06 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.45.0
- The browser build answers both of its questions from one read of the buffer: analyze returns the formatted text, whether it differs, and the findings, and Format asks it once instead of formatting and then linting the same buffer.  A Check button (Ctrl-Shift-K) says whether the buffer would be reformatted without touching it, the status bar is a live region, and the footer names the extract shortcuts.  Underneath, a rule that walked the top level of the file once per definition is gone.
* Sun Dec 06 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.44.0
- Thirteen Emacs Lisp rules covering what package-lint asks of a package before it is published: the descriptor a package menu reads, a lexical-binding declaration below the first line, an autoload cookie on a private name, the key sequences the manual reserves, eval-after-load, and a literal .emacs.d written into a package.
* Sun Dec 06 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.43.0
- A Debian, an openSUSE and a Void Linux recipe in packaging/: each byte-compiles the modules into the interpreter's site-ccache and installs the launcher and a manual page.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.42.4
- New upstream release: Common Lisp name resolution with package qualifiers and a 2,081-symbol SBCL index, `#'name` navigation, `defpackage`-aware linting and compiler diagnostics, `sift indent-rules --emacs`, unknown elisp `#` tokens kept whole, and the WebAssembly build fixed.

* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.41.2
- The demo GIF in the README now plays two Emacs acts: the executable answering a buffer through Flymake and `sift-fix-buffer`, and then the same buffer with Eglot - the hover, the inlay hints, `M-.` to the definition and `M-x eglot-format`.

* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.40.7
- First openSUSE package: the modules go under /usr/share/guile/site/3.0/sift and are byte-compiled into Guile's site-ccache, the launcher in /usr/bin/sift is upstream's with the load path it computed from its own location rewritten to the installed directory, and the guide under doc/ ships beside it.
