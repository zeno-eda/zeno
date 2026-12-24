%global debug_package %{nil}
%bcond tests 1

Name:           zeno
Version:        0.4.0.0
Release:        1%{?dist}
Summary:        VHDL-2019 and VHDL-AMS discrete-event and continuous-time simulator

License:        Apache-2.0
URL:            https://github.com/zeno-eda/zeno
Source0:        %{url}/archive/refs/tags/v%{version}.tar.gz

BuildRequires:  ghc-compiler
BuildRequires:  ghc-rpm-macros
BuildRequires:  ghc-Cabal-devel
BuildRequires:  ghc-array-devel
BuildRequires:  ghc-base-devel
BuildRequires:  ghc-bytestring-devel
BuildRequires:  ghc-containers-devel
BuildRequires:  ghc-directory-devel
BuildRequires:  ghc-mtl-devel
BuildRequires:  ghc-process-devel
BuildRequires:  ghc-text-devel
BuildRequires:  ghc-time-devel
%if %{with tests}
BuildRequires:  libasan
BuildRequires:  libubsan
%endif

Recommends:     gcc

%description
Zeno is a clean-room implementation of VHDL-2019 (IEEE 1076-2019) with
VHDL-AMS (IEEE 1076.1-2017) mixed-signal extensions written in Haskell.
It provides an interactive bytecode VM, native C99 code generation
(--backend c), FST waveform output, and analog analyses (--ac, --dc,
--tf, --fft, --meas-*).

%prep
%autosetup

%build
%ghc_bin_build

%install
%ghc_bin_install
# zeno.cabal defines an exposed library alongside the CLI; omit library
# artifacts so only the standalone simulator binary and docs are packaged.
rm -rf %{buildroot}%{_libdir} %{buildroot}%{_datadir}/doc/%{name}-%{version}
install -Dpm 0644 doc/zeno.1 %{buildroot}%{_mandir}/man1/zeno.1

%check
%if %{with tests}
%cabal_test
%endif

%files
%license LICENSE
%doc README.md CHANGELOG.md
%{_bindir}/%{name}
%{_mandir}/man1/zeno.1*

%changelog
* Thu Dec 24 2026 Tom Dixon <tomgdixon@gmail.com> - 0.4.0.0-1
- Add CLI generic overrides (-g / --generic) and std.env.stop/finish exit-code propagation
- Add OSVVM compatibility fixes across elaboration, VM, and C backends
- Add missing std/ieee library routines including 2-argument to_string(real, digits)
- Fix package scoping, enum literal shadowing, deallocate, character comparisons, and collision-free package file paths

* Mon Dec 21 2026 Tom Dixon <tomgdixon@gmail.com> - 0.3.0.0-1
- Add native macOS (arm64) and Windows (x86_64) support for VM and C backends
- Fix Clang -Wunused-function on single-TU C builds, Windows traj.dat handle leak, and unused g_reg_loc on 0-signal designs

* Sat Dec 19 2026 Tom Dixon <tomgdixon@gmail.com> - 0.2.0.0-1
- Fix FST enum table escaping, reference ordering, and C backend deduplication
- C backend performance improvements (stack-local registers, -O1 default, --c-opt, event hoisting)
- Fix VHDL concatenation and compile-order sorting bugs
- Add Microwatt, NeoRV32, and LFSR examples, CI/release workflows, and README updates

* Wed Dec 16 2026 Tom Dixon <tomgdixon@gmail.com> - 0.1.0.0-1
- Initial standalone simulator RPM package
