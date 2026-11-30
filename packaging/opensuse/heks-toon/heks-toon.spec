#
# spec file for package heks-toon
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>
#
# Written here rather than copied from heks-toon's own tree, which carries no
# packaging: it is a C and Guile program with a Meson build, so this is the whole
# of the recipe.  The version is the one `packaging/void/heks-toon/template'
# pins, and `maak rpm-build` fetches that template's archive and checks its
# digest before anything is unpacked, so the two cannot disagree about which
# release a machine gets.
#
# The archive is Codeberg's, which extracts to `heks-toon/' without the version:
# the prep section names that directory, or the build would look for
# heks-toon-0.3.9 and find nothing.

Name:           heks-toon
Version:        0.3.9
Release:        0
Summary:        Keyboard reference, wallpaper and palette chooser in one GTK4 window
License:        GPL-3.0-or-later
URL:            https://codeberg.org/jjba23/heks-toon
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  meson
BuildRequires:  ninja
BuildRequires:  pkgconfig(gdk-pixbuf-2.0)
BuildRequires:  pkgconfig(glib-2.0)
BuildRequires:  pkgconfig(gtk4)
BuildRequires:  pkgconfig(guile-3.0)
# gtk4 and guile are the library and the interpreter the binary links; the
# hicolor theme is where its icon is installed.  The shared libraries are rpm's
# to name: its ELF dependency generator writes the soname requires.
Requires:       gtk4
Requires:       guile
Requires:       hicolor-icon-theme

%description
The three pages the desktop used to render as separate windows, in one GTK4
window: the keyboard reference, the wallpaper chooser and the palette chooser.
It reads the collection under ~/.config/heks-linux, hands a choice to the
configuration's own scripts and draws with the palette it is given.

%prep
%autosetup -n %{name}

%build
%meson
%meson_build

%check
%meson_test

%install
%meson_install

%files
%license COPYING
%doc README.org
%{_bindir}/heks-toon
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/heks-toon
%{_datadir}/applications/org.jointhefreeworld.heks-toon.desktop
%{_datadir}/metainfo/org.jointhefreeworld.heks-toon.metainfo.xml
%{_datadir}/icons/hicolor/scalable/apps/org.jointhefreeworld.heks-toon.svg

%changelog
* Sun Nov 29 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.3.9
- Initial package: the window, the Scheme half it reads and the desktop entry,
  staged by Meson from the release `packaging/void/heks-toon/template' pins
