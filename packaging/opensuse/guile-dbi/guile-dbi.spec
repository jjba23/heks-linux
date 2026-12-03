#
# spec file for package guile-dbi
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

# The package is two shared objects and one Scheme module: they are loaded, not
# linked, so there is no separate debugsource to build.
%global debug_package %{nil}

Name:           guile-dbi
Version:        3.3.0
Release:        0
Summary:        SQL database interface for Guile Scheme, with the SQLite3 driver
License:        GPL-2.0-or-later
URL:            https://github.com/opencog/guile-dbi
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  autoconf
BuildRequires:  automake
BuildRequires:  gcc
BuildRequires:  libtool
BuildRequires:  make
BuildRequires:  patchelf
BuildRequires:  pkgconfig(guile-3.0)
BuildRequires:  pkgconfig(sqlite3)
# 3.x builds the manual from the same tree, and it is a file of the package.
BuildRequires:  texinfo
Requires:       guile
Requires:       libsqlite3-0

%description
guile-dbi is a database interface in two halves: a front end that turns a
connection string into a handle, and one backend shared object per database.  The
front end opens a backend by name -- libguile-dbd-<name> -- so more than one
database can be used from the same program.

This package carries the front end and the SQLite3 driver.  The mysql and
postgresql drivers are not built: each needs its own client library.

%prep
%autosetup -n guile-dbi-guile-dbi-%{version}

%build
# The archive is four autotools projects side by side and its top level has no
# configure, so each one is bootstrapped, configured and made on its own.  The
# directory is spelled out in each section: which one rpm leaves the script in
# has changed between versions.
cd %{_builddir}/%{buildsubdir}/guile-dbi
./autogen.sh --no-configure
%configure --with-guile-site-dir=%{_datadir}/guile/site/3.0
make %{?_smp_mflags}

# 3.x builds the driver against a *front end*, not against a header: its
# configure asks pkg-config for guile-dbi, so what the driver's pkg-config search
# path has to name is the stage of the front end.
make install DESTDIR=%{_builddir}/guile-dbi-stage

# The front end is staged, not installed, and the .pc it writes names the paths it
# would have after installation: point them at the stage, or the driver compiles
# against a host that has no guile-dbi.  A sysroot would do the same to Guile's own
# flags, which name the interpreter this build uses.
sed -i "s|^libdir=.*|libdir=%{_builddir}/guile-dbi-stage%{_libdir}|; \
        s|^includedir=.*|includedir=%{_builddir}/guile-dbi-stage%{_includedir}|" \
  %{_builddir}/guile-dbi-stage%{_libdir}/pkgconfig/guile-dbi.pc

cd %{_builddir}/%{buildsubdir}/guile-dbd-sqlite3
./autogen.sh --no-configure
%configure PKG_CONFIG_PATH="%{_builddir}/guile-dbi-stage%{_libdir}/pkgconfig"
make %{?_smp_mflags}

%install
cd %{_builddir}/%{buildsubdir}/guile-dbi
%make_install

cd %{_builddir}/%{buildsubdir}/guile-dbd-sqlite3
%make_install

# src/test builds a dummy backend to exercise the front end with and installs it
# like a real driver: a package must not ship it.  The static archives and the
# libtool wrappers beside the two shared objects are build leftovers: nothing
# here is linked statically, and libtool's .la files name a build directory.
rm -f %{buildroot}%{_libdir}/libguile-dbd-test.* \
      %{buildroot}%{_libdir}/libguile-dbi.{a,la} \
      %{buildroot}%{_libdir}/libguile-dbd-sqlite3.{a,la}

# The two shared objects are loaded by the interpreter, which finds libguile on
# its own, and upstream's autotools are older than libtool's --disable-rpath, so
# the runpath stays whatever tree the package was linked in.  A runpath names a
# directory the installing machine does not have - and one naming a standard
# libdir is an error on openSUSE besides.  Remove it.
find %{buildroot} -name 'libguile-db*.so.*' -exec patchelf --remove-rpath {} +

# dbi.scm is the Scheme half of the front end, and its compiled copy saves the
# first import a compile.  It is compiled from a copy outside %{buildroot}: the
# compiler records the path it was handed, and a .go naming the build tree is a
# file check-buildroot rejects - the path is dead on the machine that installs it
# anyway.
mkdir -p %{_builddir}/guile-dbi-site
cp -r %{buildroot}%{_datadir}/guile/site/3.0/dbi %{_builddir}/guile-dbi-site/
mkdir -p %{buildroot}%{_libdir}/guile/3.0/site-ccache/dbi
cd %{_builddir}/guile-dbi-site
guild compile -L . -o %{buildroot}%{_libdir}/guile/3.0/site-ccache/dbi/dbi.go \
  dbi/dbi.scm

%files
%license guile-dbi/COPYING
%doc guile-dbi/AUTHORS guile-dbi/README.md
%{_libdir}/libguile-dbi.so*
%{_libdir}/libguile-dbd-sqlite3.so*
%{_includedir}/guile-dbi
%{_libdir}/pkgconfig/guile-dbi.pc
%{_datadir}/guile/site/3.0/dbi
%{_libdir}/guile/3.0/site-ccache/dbi
%{_infodir}/guile-dbi.info*

%changelog
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 3.3.0
- Upstream's autotools are brought up to date: autoconf 2.71 and the deprecated macros replaced, and the manual is built from the same tree, so texinfo joins the build requirements.

* Tue Dec 01 2026 Josep Bigorra <jjbigorra@gmail.com> - 2.1.8
- Initial package: the DBI front end and its SQLite3 driver, with the compiled
  copy of (dbi dbi)
