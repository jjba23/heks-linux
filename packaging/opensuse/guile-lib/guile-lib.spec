#
# spec file for package guile-lib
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

# Scheme modules and their compiled copies: there is no compiled binary to
# debug, so the empty debuginfo package is skipped.
%global debug_package %{nil}

Name:           guile-lib
Version:        0.2.8.1
Release:        0
Summary:        Library of utility modules for Guile Scheme
License:        GPL-3.0-or-later
URL:            https://www.nongnu.org/guile-lib/html/
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  gcc
BuildRequires:  make
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  texinfo
Requires:       guile

%description
Guile-Lib is the set of Scheme modules Guile does not carry itself: the
(sxml ...) readers, the (texinfo ...) writers, a unit-test framework, a
statistical profiler, and the container, string, math and IO helpers.

The modules are installed in Guile's site directory with their compiled copies
in its site-ccache, so the first import of a module does not compile it again.

%prep
%autosetup -n %{name}-%{version}

%build
# Left to itself guile-lib installs into a guile-lib subdirectory of the data
# directory, which is on no load path; --with-guile-site=yes puts the modules in
# Guile's own site directory and the compiled copies in its site-ccache.
%configure --with-guile-site=yes
make %{?_smp_mflags}

%install
%make_install

%files
%license COPYING COPYING.GPL COPYING.LGPL
%doc AUTHORS NEWS README
# The modules the package owns, in the directories the guile package owns: a
# glob because every (sxml ...), (texinfo ...) and helper subdirectory is its own
# directory, and listing each one would go stale with the next release.  The site
# directory carries no interpreter version, which is where this release's
# configure puts the modules and which Guile 3.0 still searches: its load path
# names that directory beside the versioned one.
%{_datadir}/guile/site/*
%{_libdir}/guile/3.0/site-ccache/*
%{_infodir}/guile-library.info*
%{_libdir}/pkgconfig/guile-lib-1.0.pc

%changelog
* Tue Dec 01 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.2.8.1
- Initial package: the Guile-Lib modules under Guile's site directory, their
  compiled copies and the manual.
