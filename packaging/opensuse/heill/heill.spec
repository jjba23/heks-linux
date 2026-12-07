#
# spec file for package heill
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

Name:           heill
Version:        0.2.3
Release:        0
Summary:        Welcome screen for Wayland desktops in Rust, GTK4 and GNU Guile Scheme
License:        MIT
URL:            https://github.com/jjba23/heill
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  cargo
BuildRequires:  gcc
BuildRequires:  pkgconfig
BuildRequires:  pkgconfig(glib-2.0)
BuildRequires:  pkgconfig(gtk4)
BuildRequires:  pkgconfig(gtk4-layer-shell-0)
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  rust
# The shared libraries are rpm's to name: its ELF dependency generator
# writes the soname requires, and the package that provides one is called
# libgtk-4-1 on openSUSE and gtk4 on Fedora.  The one here is the runtime
# piece that carries no soname.
Requires:       guile
Requires:       hicolor-icon-theme

%description
heill draws the first screen a session shows: a layer-shell card over a wash of
the desktop, with a greeting, sections of rows that each run a command or open
an address, and a footer whose checkbox ends it for good.

The words, the material and the rows are described in a GNU Guile Scheme
settings file that heill evaluates itself with libguile, and the ink is measured
against the palette rather than assumed.  It is a program, not a daemon: it
draws one card and exits when the card closes.

%prep
%autosetup

%build
# rpm 4.20 and later extract into a per-package build directory and leave
# the working directory there; older versions leave it one level above.
[ -d %{name}-%{version} ] && cd %{name}-%{version} || true

# `cargo build' fetches crates.io, which an OBS build cannot reach: vendor the
# registry (the cargo_vendor service, or cargo vendor plus a .cargo/config.toml
# source replacement) and add --offline to this command and to %check.
cargo build --release --locked --bin heill

%check
# rpm 4.20 and later extract into a per-package build directory and leave
# the working directory there; older versions leave it one level above.
[ -d %{name}-%{version} ] && cd %{name}-%{version} || true

# The tests find the source tree's scheme/ through the debug build's manifest
# directory; spell the path out for Guile as well, so the check does not depend
# on which profile the test binary was built with.
export GUILE_LOAD_PATH="$PWD/scheme${GUILE_LOAD_PATH:+:$GUILE_LOAD_PATH}"
export GUILE_AUTO_COMPILE=0
cargo test --locked

%install
# rpm 4.20 and later extract into a per-package build directory and leave
# the working directory there; older versions leave it one level above.
[ -d %{name}-%{version} ] && cd %{name}-%{version} || true

# One installer for every recipe: scripts/install.sh stages the binary, the
# (heill config) module, the manual, the README, the NEWS, the banner, the
# screenshot and the licence.
scripts/install.sh --prefix /usr --destdir %{buildroot} --no-build

%files
%license %{_datadir}/licenses/%{name}/LICENSE
%{_datadir}/doc/%{name}
%{_bindir}/heill
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/heill

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.2.3
- Pin Guix master
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.2.2
- The veil between the desktop and the card covers the whole output instead of a rectangle inset from every edge, and its corners are square whatever the theme rounds windows with.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.2.1
- A README that opens with the card in motion: an animated demo recorded from the real program, install paths for every ecosystem the tree packages, a quick start that creates its own settings file, and a troubleshooting page.

* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.2.0
- A card you can type at: a filter over every row, keywords a label does not say, arrow-key navigation, badges, one-time rows, a countdown any hand stops, and a save that redraws the card. Typos in a settings file are named by --check-config instead of being dropped.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.1.0
- First release: the welcome screen, the settings language, the skin, the
  dismissal marker and the four inspection verbs
