;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux virtual-machine).
;;
;; The module answers one question - is this machine somebody's guest, and which
;; hypervisor - and the answer is read from DMI files that are the machine's.  So
;; every case here writes its own DMI directory and points the parameter at it: a
;; spec that read /sys would be a spec that asks the machine its tests run on.
;;
;; The last suite runs the *shell* the installer carries.  That is the half a
;; unit test usually cannot reach and the half that matters here: the wizard is a
;; script on a medium that cannot load Guile, so its detection is rendered from
;; the same tables this module reads, and a table edited on one side only is a
;; medium that asks the wrong question.

;;; Code:

(define-module (veritas unit virtual-machine-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux virtual-machine)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; What each hypervisor publishes in /sys/class/dmi/id, as a person would read
;; it off the machine.  The values are the real strings: a pattern added here to
;; make a test pass is a pattern that would meet the real machine differently.
(define hypervisor-dmi
  '((kvm ("sys_vendor" . "QEMU")
         ("product_name" . "Standard PC (Q35 + ICH9, 2009)"))
    (vmware ("sys_vendor" . "VMware, Inc.")
            ("product_name" . "VMware Virtual Platform"))
    (virtualbox ("sys_vendor" . "innotek GmbH")
                ("product_name" . "VirtualBox"))
    (hyperv ("sys_vendor" . "Microsoft Corporation")
            ("product_name" . "Virtual Machine"))
    (xen ("sys_vendor" . "Xen")
         ("product_name" . "HVM domu"))
    (parallels ("sys_vendor" . "Parallels Software International Inc.")
               ("product_name" . "Parallels Virtual Platform"))
    (bhyve ("sys_vendor" . "NetBSD")
           ("product_name" . "bhyve"))))

;; A desk, for the cases that need a machine no hypervisor made.
(define bare-metal-dmi
  '(("sys_vendor" . "Framework")
    ("product_name" . "Laptop 13 (AMD Ryzen 7040Series)")))

(define (dmi-directory fields)
  "Return a fresh directory holding FIELDS, an alist of file name to contents."
  (let ((dir (format #f "/tmp/heks-dmi-~a-~a" (getpid) (random 1000000))))
    (mkdir dir)
    (for-each (lambda (field)
                (call-with-output-file (format #f "~a/~a" dir (car field))
                                       (lambda (port)
                                         (display (cdr field) port))))
              fields)
    dir))

(define (kind-in fields)
  "Return the hypervisor detected for a machine whose DMI files are FIELDS."
  (parameterize ((virtual-machine-dmi-dir (dmi-directory fields)))
    (virtual-machine-kind)))

(define (shell-output fields lines)
  "Return what LINES print when the rendered shell runs against FIELDS."
  (let ((path (format #f "/tmp/heks-vm-spec-~a.sh" (getpid))))
    (call-with-output-file path
                           (lambda (port)
                             (parameterize ((virtual-machine-dmi-dir (dmi-directory fields)))
                               (display (virtual-machine-shell-detection) port))
                             (for-each (lambda (line)
                                         (display line port)
                                         (newline port))
                                       lines)))
    (let* ((port (open-input-pipe (format #f "sh ~a" path)))
           (text (get-string-all port)))
      (close-pipe port)
      (string-trim-both text))))

(define (bare-metal-cases)
  (suite "A Machine That Is Nobody's Guest"
    (test "The Laptop This Desktop Is Developed On Is Not A Guest"
      (assert-equal #:expect #f
        #:got (kind-in bare-metal-dmi)
        #:name "A vendor and a product that name no hypervisor is bare metal"))
    (test "A Machine With No DMI At All Is Not A Guest"
      (assert-equal #:expect #f
        #:got (kind-in '())
        #:name "An empty directory is a machine nothing says is virtual"))
    (test "Bare Metal Wants Nothing Installed"
      (assert-equal #:expect #f
        #:got (parameterize ((virtual-machine-dmi-dir (dmi-directory '())))
                (virtual-machine-package-names 'xbps (virtual-machine-kind)))
        #:name "No hypervisor, no package: a desk is not a guest")
      (assert-equal #:expect #t
        #:got (parameterize ((virtual-machine-dmi-dir (dmi-directory bare-metal-dmi)))
                (install-virtual-machine-guest))
        #:name "and the task says so rather than failing"))))

(define (guest-cases)
  (suite "Every Hypervisor The Tree Can Name"
    (test "The DMI Strings Each Hypervisor Publishes"
      (for-each (lambda (row)
                  (assert-equal #:expect (car row)
                    #:got (kind-in (cdr row))
                    #:name (format #f "~a is read from its own DMI strings" (car row))))
                hypervisor-dmi))
    (test "The Hypervisor Is Named The Way A Person Reads It"
      (assert-equal #:expect "KVM/QEMU"
        #:got (virtual-machine-name 'kvm)
        #:name "A log line and a question say KVM/QEMU, not kvm")
      (assert-equal #:expect "VirtualBox"
        #:got (virtual-machine-name 'virtualbox)
        #:name "and VirtualBox keeps its capital letters"))))

(define (package-cases)
  (suite "The Guest Packages"
    (test "Each Hypervisor Gets Its Own Guest Program"
      ;; Void's names, which are the repository's and not the obvious ones: the
      ;; QEMU agent is `qemu-ga' there, and the VirtualBox guest is the OSE build,
      ;; one package holding the service and the client.  A name no repository
      ;; carries installs nothing, which is exactly how this table was wrong.
      (assert-equal #:expect '("qemu-ga" "spice-vdagent")
        #:got (virtual-machine-package-names 'xbps 'kvm)
        #:name "A KVM guest gets the host's agent and SPICE's")
      (assert-equal #:expect '("open-vm-tools")
        #:got (virtual-machine-package-names 'xbps 'vmware)
        #:name "A VMware guest gets VMware's tools, not QEMU's")
      (assert-equal #:expect '("virtualbox-ose-guest")
        #:got (virtual-machine-package-names 'xbps 'virtualbox)
        #:name "A VirtualBox guest gets the OSE guest package"))
    (test "Debian's Guest Packages Are Debian's Names"
      ;; Debian splits the VirtualBox userspace in two and names the QEMU agent
      ;; the long way; its kernel carries the modules, so no row asks for headers.
      (assert-equal #:expect '("qemu-guest-agent" "spice-vdagent")
        #:got (virtual-machine-package-names 'apt 'kvm)
        #:name "A KVM guest gets Debian's agent names")
      (assert-equal #:expect '("open-vm-tools" "open-vm-tools-desktop")
        #:got (virtual-machine-package-names 'apt 'vmware)
        #:name "A VMware guest gets the tools and their desktop half")
      (assert-equal #:expect '("virtualbox-guest-utils" "virtualbox-guest-x11")
        #:got (virtual-machine-package-names 'apt 'virtualbox)
        #:name "A VirtualBox guest gets the service and VBoxClient")
      (for-each (lambda (manager)
                  (for-each (lambda (kind)
                              (assert-true
                                (not (any (lambda (name)
                                            (or (string=? name "linux-headers")
                                              (string-suffix? "-dkms" name)))
                                          (virtual-machine-package-names manager kind)))
                                #:name (format #f "~a's ~a row asks for no module to build"
                                               manager kind)))
                            '(kvm vmware virtualbox)))
                '(xbps apt)))
    (test "A Hypervisor With No Package Is Said, Not Guessed"
      ;; The vendor's own archive is the only source for some of these, and a
      ;; name no repository carries is an install that fails on its first line.
      (assert-equal #:expect #f
        #:got (virtual-machine-package-names 'xbps 'hyperv)
        #:name "Hyper-V's guest service is not a Void package this tree names")
      (assert-equal #:expect #f
        #:got (virtual-machine-package-names 'zypper 'kvm)
        #:name "A manager this tree does not serve has no row at all"))))

(define (shell-cases)
  (suite "The Wizard Reads The Same Tables"
    (test "The Shell And The Module Agree On Every Hypervisor"
      (for-each (lambda (row)
                  (assert-equal #:expect (symbol->string (car row))
                    #:got (shell-output (cdr row) '("detect_virtual_machine"))
                    #:name (format #f "the wizard detects ~a too" (car row))))
                hypervisor-dmi))
    (test "The Shell Agrees About Bare Metal"
      (assert-equal #:expect ""
        #:got (shell-output bare-metal-dmi '("detect_virtual_machine"))
        #:name "A desk is asked no question, because nothing is printed"))
    (test "The Shell Asks For The Same Packages"
      (assert-equal #:expect (string-join (virtual-machine-package-names 'xbps 'kvm) " ")
        #:got (shell-output bare-metal-dmi '("virtual_machine_packages kvm"))
        #:name "The question names the packages the task would install")
      (assert-equal #:expect ""
        #:got (shell-output bare-metal-dmi '("virtual_machine_packages hyperv"))
        #:name "And a hypervisor with no package is asked about nothing"))))

(define (spec)
  (veritas-run (bare-metal-cases)
    (guest-cases)
    (package-cases)
    (shell-cases)))
