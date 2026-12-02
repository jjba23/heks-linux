#
# spec file for package guile-gcrypt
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

Name:           guile-gcrypt
Version:        0.5.0
Release:        0
Summary:        Access to libgcrypt from Guile Scheme
License:        LGPL-3.0-or-later
URL:            https://codeberg.org/guile-gcrypt/guile-gcrypt
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  autoconf
BuildRequires:  automake
BuildRequires:  libgcrypt-devel
BuildRequires:  make
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  texinfo
Requires:       guile
# Nothing is linked, so the ELF generator names no library: the package that
# installs libgcrypt.so.20 is spelled out instead.
Requires:       libgcrypt20

%description
Guile-Gcrypt binds GNU libgcrypt for Guile: hash functions, message
authentication codes, public-key crypto and the randomness libgcrypt provides.

The binding is Scheme over Guile's foreign function interface, so nothing is
linked here: libgcrypt is opened by name when a module is loaded.

%prep
%autosetup -n guile-gcrypt

%build
# The tarball is a `git archive' of a tag: configure.ac and bootstrap.sh, but no
# generated configure, so configure is generated here.  The configure step then
# checks that libgcrypt loads through Guile, which is why its -devel package is a
# build requirement.
./bootstrap.sh
%configure
make %{?_smp_mflags}

%install
%make_install

%files
%license COPYING
%doc README NEWS AUTHORS
%{_datadir}/guile/site/3.0/*
%{_libdir}/guile/3.0/site-ccache/*
%{_infodir}/guile-gcrypt.info*

%changelog
* Tue Dec 01 2026 Josep Bigorra <jjbigorra@gmail.com> - 0.5.0
- Initial package: the gcrypt modules under Guile's site directory and their
  compiled copies.
