#
# spec file for package guile-fibers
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

Name:           guile-fibers
Version:        2.0.1
Release:        0
Summary:        Concurrent programming for Guile Scheme
License:        LGPL-3.0-or-later
URL:            https://codeberg.org/guile/fibers
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  autoconf
BuildRequires:  automake
BuildRequires:  gcc
BuildRequires:  libtool
BuildRequires:  make
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  texinfo
Requires:       guile

%description
Fibers provides concurrency for Guile on top of delimited continuations:
lightweight threads, channels, promises, conditions, timeouts and an io-wakeup
backend, so a program can wait on many sockets from one thread.

The Scheme modules come with the C extension that libguile loads for the epoll
and posix-clock parts.

%prep
%autosetup -n fibers

%build
# The tarball is a `git archive' of a tag: configure.ac and autogen.sh, but no
# generated configure, so configure is generated here.  NOCONFIGURE keeps
# autogen.sh from configuring on its own before the macro below does.
NOCONFIGURE=1 ./autogen.sh
# --disable-rpath: the extension links the interpreter's own library, which ld.so
# finds where the distribution installs it; an rpath would name the directory of
# whatever built the package instead.
%configure --disable-rpath
make %{?_smp_mflags}

%install
%make_install

%files
%license COPYING.LESSER
%doc README NEWS HACKING
%{_datadir}/guile/site/3.0/*
%{_libdir}/guile/3.0/site-ccache/*
%{_libdir}/guile/3.0/extensions/*
%{_infodir}/fibers.info*

%changelog
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.0.1
- (fibers io-wakeup) no longer suffers from the limitations of select(2), which is what a port waiting on more than FD_SETSIZE descriptors tripped over; nothing else changed.
* Tue Dec 01 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.0.0
- Initial package: the fibers modules, their compiled copies and the C extension
  Guile loads from its extensions directory.
