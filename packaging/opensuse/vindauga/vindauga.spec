#
# spec file for package vindauga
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

# Copied from vindauga's own tree by this repository.  The Void template, the
# Debian changelog and this spec have to name one release, and `maak rpm-build'
# refuses to build when they disagree.

Name:           vindauga
Version:        0.4.0
Release:        0
Summary:        A display configuration studio for Wayland desktops
License:        MIT
URL:            https://github.com/jjba23/vindauga
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  cargo
BuildRequires:  gcc
BuildRequires:  pkgconfig
BuildRequires:  pkgconfig(cairo)
BuildRequires:  pkgconfig(glib-2.0)
BuildRequires:  pkgconfig(gtk4)
BuildRequires:  pkgconfig(gtk4-layer-shell-0)
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  pkgconfig(wayland-client)
BuildRequires:  rust
# The shared libraries are rpm's to name: its ELF dependency generator
# writes the soname requires, and the package that provides one is called
# libgtk-4-1 on openSUSE and gtk4 on Fedora.  Guile is loaded through
# libguile, but its Scheme module is what vindauga cannot start without, and
# the icon theme carries the application icon.
Requires:       guile
Requires:       hicolor-icon-theme
# The screen-contents preview shells out to grim; without it the preview says
# so and the rest of the studio works.
Recommends:     grim

%description
vindauga arranges, scales, rotates and mode-sets the displays of a Wayland
desktop.  It talks to niri's IPC or to wlr-output-management, so LabWC, Sway,
River and Wayfire work too, and it reads its own Scheme settings with libguile:
named profiles, a dark or light palette, and an accent of your choosing.

Every applied arrangement can be kept or reverted, and the arrangement on
screen can be copied back out as a Scheme profile.  Apply is the only operation
that changes a compositor; a Keep/Revert countdown restores the previous
arrangement if nobody keeps the new one.

%prep
%autosetup

%build
# rpm 4.20 and later extract into a per-package build directory and leave
# the working directory there; older versions leave it one level above.
[ -d %{name}-%{version} ] && cd %{name}-%{version} || true

# `cargo build' fetches crates.io, which an OBS build cannot reach: vendor the
# registry (the cargo_vendor service, or cargo vendor plus a .cargo/config.toml
# source replacement) and add --offline to this command and to %check.
cargo build --release --locked --bin vindauga

%check
# rpm 4.20 and later extract into a per-package build directory and leave
# the working directory there; older versions leave it one level above.
[ -d %{name}-%{version} ] && cd %{name}-%{version} || true

# The settings tests evaluate a real settings file with libguile, so spell the
# source tree's scheme/ out rather than relying on the path the build script
# compiled in.  No display and no compositor is needed.
export GUILE_LOAD_PATH="$PWD/scheme${GUILE_LOAD_PATH:+:$GUILE_LOAD_PATH}"
cargo test --locked

%install
# rpm 4.20 and later extract into a per-package build directory and leave
# the working directory there; older versions leave it one level above.
[ -d %{name}-%{version} ] && cd %{name}-%{version} || true

# One installer for every recipe: scripts/install.sh stages the binary, the
# (vindauga config) settings language, the documents, the desktop entry and the
# icon -- the same tree the Guix, Nix, Debian and Void recipes install.
scripts/install.sh --prefix /usr --destdir %{buildroot} --no-build

%files
%license %{_datadir}/licenses/%{name}/LICENSE
%{_datadir}/doc/%{name}
%{_bindir}/vindauga
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/vindauga
%{_datadir}/applications/vindauga.desktop
%{_mandir}/man1/vindauga.1*
%{_datadir}/icons/hicolor/scalable/apps/org.jointhefreeworld.vindauga.svg

%changelog
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.4.0
- New upstream release: Apply is a persisted transaction that an interrupted session recovers on the next start, with a bounded history and the no-GUI `vindauga rescue` and `vindauga history` commands; Revert, rescue and profile apply roll back to the arrangement they found; a profile output can be marked `#:required?` and every profile apply shows a preflight report; `restore --if-present` waits for late displays; and a headless GTK suite covers Apply, Keep, Revert, close and Identify.

* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.3.1
- A maintenance release for displays that come back, and a README that shows the studio before asking anyone to build it.

* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.2.0
- Initial package: the display studio, the (vindauga config) settings language,
  the desktop entry and the icon, staged by scripts/install.sh
- Pinned to the newest tag; 0.3.0 is not cut yet
