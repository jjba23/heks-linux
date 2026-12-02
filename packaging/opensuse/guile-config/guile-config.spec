#
# spec file for package guile-config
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

Name:           guile-config
Version:        0.5.1
Release:        0
Summary:        Declarative configuration for Guile Scheme applications
License:        GPL-3.0-or-later
URL:            https://gitlab.com/a-sassmannshausen/guile-config
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  autoconf
BuildRequires:  automake
BuildRequires:  make
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  texinfo
Requires:       guile

%description
Guile-Config describes an application's settings once: the library renders the
configuration file, parses it back, and derives the getopt-long command line --
including --help, --usage and --version -- from the same description.

%prep
%autosetup -n %{name}-%{version}

%build
# The tarball carries configure.ac only, so configure is generated here.
autoreconf -fi
%configure
make %{?_smp_mflags}

%install
%make_install

%files
%license COPYING
%doc README README.org HACKING NEWS AUTHORS
%{_datadir}/guile/site/3.0/*
%{_libdir}/guile/3.0/site-ccache/*
%{_infodir}/guile-config.info*

%changelog
* Tue Dec 01 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.5.1
- Initial package: the config modules under Guile's site directory, their
  compiled copies and the manual.
