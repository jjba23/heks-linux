;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The machine this desktop runs on when that machine is a guest.
;;
;; A virtual machine is a desktop with three things missing that no compositor can
;; supply: the clipboard and the display size the host is told about, the clock
;; that otherwise runs fast or slow against its host, and a shutdown the host can
;; ask for.  Every hypervisor ships a guest program for them, every distribution
;; packages it under its own name, and none of them is on this tree's list - a
;; bare-metal machine has no use for any of it.
;;
;; So the tree asks instead of guessing.  The hypervisor is read from the DMI
;; strings the firmware publishes, which is the same answer @command{systemd-detect-virt}
;; gives and needs no program to be installed: a guest is a machine whose
;; @code{sys_vendor} or @code{product_name} says so.  What the answer is worth is
;; one question in the installer and one task on the machine - both here, so the
;; installer and a person who runs the task later cannot disagree about what this
;; machine is.
;;
;; Two readers of the tables below: this module, which asks a machine, and
;; @code{virtual-machine-shell-detection}, which renders the same tables as shell
;; for the wizard - a medium whose installer is a shell script cannot load a
;; Guile module, and two hand-written lists would drift the first time a
;; hypervisor was added to one of them.

;;; Code:

(define-module (heks-linux virtual-machine)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux packages zypper)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:use-module (srfi srfi-1)
  #:export (virtual-machine-dmi-dir
            virtual-machine-signatures
            virtual-machine-labels
            virtual-machine-dmi-text
            virtual-machine-kind
            virtual-machine-name
            virtual-machine-guest-packages
            virtual-machine-package-names
            virtual-machine-shell-detection
            install-virtual-machine-guest))

(define s
  (scriba-auto-logger))

;; Where the firmware's identification strings live.  A parameter rather than a
;; constant because it is the one thing this module reads from the machine, and a
;; spec points it at a directory of its own instead of the machine's.
(define virtual-machine-dmi-dir
  (make-parameter "/sys/class/dmi/id"))

;; The files under that directory, in the order they are read: the vendor that
;; signed the firmware, the product, the board and the firmware itself.  Every
;; hypervisor writes its name into at least one of them.
(define virtual-machine-dmi-fields
  '("sys_vendor" "product_name" "board_vendor" "bios_vendor"))

;; The hypervisors this tree can name, as @code{(KIND PATTERN ...)} rows: a
;; machine is that kind of guest when any pattern appears in the DMI text, in the
;; order the rows are given, and a machine no row matches is not a guest.
;;
;; The patterns are lowercase substrings because the strings are lowercased
;; before they are matched, and each one is chosen to appear on that hypervisor
;; and nowhere else: Hyper-V says \"Microsoft Virtual Machine\", VMware says
;; \"VMware Virtual Platform\", VirtualBox ships Innotek's old name beside its
;; own, and QEMU (which is what KVM a guest sees) says \"QEMU\" or Bochs'.
(define virtual-machine-signatures
  '((hyperv "virtual machine")
    (vmware "vmware")
    (virtualbox "virtualbox" "innotek")
    (kvm "qemu" "kvm" "bochs")
    (xen "xen")
    (parallels "parallels")
    (bhyve "bhyve")))

;; How each kind is written where a person reads it: a question, a log line, a
;; report.
(define virtual-machine-labels
  '((hyperv . "Hyper-V")
    (vmware . "VMware")
    (virtualbox . "VirtualBox")
    (kvm . "KVM/QEMU")
    (xen . "Xen")
    (parallels . "Parallels")
    (bhyve . "bhyve")))

(define (virtual-machine-dmi-text)
  "Return what this machine's firmware says about itself, lowercased.

The four strings are joined with a space, which is what a pattern is matched
against: a machine is asked one question, and the answer is one string."
  (let ((dir (virtual-machine-dmi-dir)))
    (string-downcase
     (string-join
      (filter-map (lambda (field)
                    (let ((path (format #f "~a/~a" dir field)))
                      (and (file-exists? path)
                        (call-with-input-file path
                                              (lambda (port)
                                                (string-trim-both
                                                 (get-string-all port)))))))
                  virtual-machine-dmi-fields)
      " "))))

(define (virtual-machine-kind)
  "Return the hypervisor this machine runs under, as a symbol, or @code{#f}.

@code{#f} is a machine that is nobody's guest - bare metal - and it is the answer
the installer and the task both act on: neither has anything to offer a machine
that is not a virtual machine.

@example
(virtual-machine-kind) @result{} kvm
@end example"
  (let ((text (virtual-machine-dmi-text)))
    (and (not (string-null? text))
      (any (lambda (row)
             (and (any (lambda (pattern)
                         (not (eq? #f (string-contains text pattern))))
                       (cdr row))
               (car row)))
           virtual-machine-signatures))))

(define* (virtual-machine-name #:optional (kind (virtual-machine-kind)))
  "Return @var{kind} as it is written where a person reads it, or @code{#f}."
  (and kind (assq-ref virtual-machine-labels kind)))

;; --- what the guest wants installed --------------------------------------
;;
;; One row per manager, one row per hypervisor inside it, so a KVM guest does not
;; install VMware's daemon and a distribution that spells a package differently
;; is not asked for the other one's name.  A kind with no row here is a
;; hypervisor this tree can name and has no package for: the guest program may
;; only exist as the vendor's own archive, and naming a guess would be an install
;; that fails on a name no repository carries.
;;
;; `kvm' covers QEMU's own guest agent (the host asks it to freeze a filesystem
;; before a snapshot) and SPICE's agent (the clipboard and the display size, which
;; is the one a person notices).
;;
;; What each distribution carries is its own, and three of the names are not the
;; obvious ones.  Void's QEMU agent is `qemu-ga' - the program's name, not the
;; `qemu-guest-agent' every other distribution packages - and its VirtualBox
;; guest is `virtualbox-ose-guest', the OSE build, which is one package holding
;; VBoxService, VBoxClient and mount.vboxsf.  Debian splits that userspace in two:
;; `virtualbox-guest-utils' is the service (the clock and the host's shutdown) and
;; `virtualbox-guest-x11' carries VBoxClient, which is the clipboard and the
;; display size - a guest with only the first cannot paste, and the second is
;; named even though the session is Wayland, because Xwayland bridges the X11
;; selection VBoxClient writes to the one the compositor reads.
;;
;; No row names a kernel-module package, and that is deliberate: Void's and
;; Debian's kernels both build `vboxguest', `vboxsf' and `vboxvideo' as modules
;; of their own (checked in the configs both ship), so there is nothing to compile
;; and no headers to ask for.  A distribution that stops doing that is one whose
;; row grows a `-dkms' name.
(define virtual-machine-guest-packages
  (make-parameter
   '((xbps
      (kvm "qemu-ga" "spice-vdagent")
      (vmware "open-vm-tools")
      (virtualbox "virtualbox-ose-guest"))
     (apt
      (kvm "qemu-guest-agent" "spice-vdagent")
      (vmware "open-vm-tools" "open-vm-tools-desktop")
      (virtualbox "virtualbox-guest-utils" "virtualbox-guest-x11"))
     (zypper
      (kvm "qemu-guest-agent" "spice-vdagent")
      (vmware "open-vm-tools")
      (virtualbox "virtualbox-guest-tools")))))

(define* (virtual-machine-package-names #:optional (manager 'xbps)
                                        (kind (virtual-machine-kind)))
  "Return the guest packages @var{kind} wants from @var{manager}, or @code{#f}.

@code{#f} is a hypervisor this tree knows no package for, which is a different
answer from an empty list: one says the distribution does not carry it, the other
that there is nothing to install."
  (and kind
    (let ((by-kind (assq-ref (virtual-machine-guest-packages) manager)))
      (and by-kind (assq-ref by-kind kind)))))

;; --- the machine's own package manager ------------------------------------
;;
;; The task is one task on three distributions, so the manager is found by the
;; command that manager ships rather than by a variable somebody has to set.  A
;; machine with two of them - a Debian box with xbps built from source - answers
;; with the first, which is the one this tree is built on.
(define (command-on-path? name)
  "Return @code{#t} when @var{name} is an executable on @env{PATH}."
  (let ((path (getenv "PATH")))
    (and path
      (any (lambda (directory)
             (let ((candidate (format #f "~a/~a" directory name)))
               (and (file-exists? candidate)
                 (access? candidate X_OK))))
           (string-split path #\:)))))

(define (virtual-machine-backend)
  "Return this machine's package backend, or @code{#f} when it has none of the three."
  (cond [(command-on-path? "xbps-install") xbps-backend]
        [(command-on-path? "apt-get") apt-backend]
        [(command-on-path? "zypper") zypper-backend]
        [else #f]))

;; --- installing it -------------------------------------------------------

(define (install-virtual-machine-guest)
  "Install the guest packages this machine's hypervisor wants.

The hypervisor is detected here rather than passed in: the machine is the same
machine whether the installer asked about it a minute ago or a person ran this
task a month later, and an answer carried between them is an answer that can be
about another machine.

Each package is installed on its own, because the managers refuse a transaction
that holds one name they do not carry: a distribution that does not ship one of
them loses that one, keeps the rest, and says which it lost.  A machine that is
not a guest, and a guest whose hypervisor this tree has no package for, are both
told so and neither is an error."
  (let* ((kind (virtual-machine-kind))
         (backend (virtual-machine-backend))
         (manager (and backend (package-backend-name backend)))
         (names (and manager (virtual-machine-package-names manager kind))))
    (cond
      [(not kind)
       (log-info s "this machine is not a virtual machine: no guest packages to install")
       #t]
      [(not backend)
       (log-warning s
                    "no xbps, apt or zypper: install the ~a guest packages by hand"
                    (virtual-machine-name kind))
       #f]
      [(not names)
       (log-warning s
                    "no guest package for a ~a guest on ~a: install the vendor's own tools"
                    (virtual-machine-name kind) manager)
       #t]
      [else
        (log-info s "this machine is a ~a guest: installing ~a"
                  (virtual-machine-name kind)
                  (string-join names " "))
        (let ((failed (remove (lambda (name)
                                (package-backend-install backend (list name)))
                              names)))
          (if (null? failed)
            (begin
              (log-success s "the guest packages are installed")
              #t)
            (begin
              ;; The manager's own message is above this line and is the answer:
              ;; a repository this machine has not enabled, or a name its
              ;; distribution spells differently.  A guess at which of the two is
              ;; what used to be printed here instead.
              (log-warning s
                           "~a did not install with ~a: what it said above is why"
                           (string-join failed ", ")
                           manager)
              #f)))])))

;; --- the same two answers, as shell ---------------------------------------
;;
;; The installer is a shell script on a medium that cannot load this module, so
;; the tables above are rendered into it: one reader of them for the machine,
;; one for the wizard, and a hypervisor added above is in both.

(define (virtual-machine-shell-case variable rows)
  "Return a shell @code{case} over @code{$@var{variable}}, one arm per row.

@var{rows} is a list of @code{(GLOB ... . VALUE)}: the globs are joined with
@code{|} and @var{VALUE} is what the arm prints.  The @code{*} arm prints nothing,
so a value the table does not know is an empty answer rather than a wrong one."
  (format #f "case \"$~a\" in\n~a\n    *) printf '\\n' ;;\nesac"
          variable
          (string-join
           (map (lambda (row)
                  (format #f "    ~a) printf '~a\\n' ;;"
                          (string-join (car row) "|")
                          (cdr row)))
                rows)
           "\n")))

(define (virtual-machine-shell-pattern pattern)
  "Return PATTERN as one shell case glob: @code{*} around it, spaces escaped.

A case pattern is one word, and Hyper-V's DMI string holds a space; quoting the
pattern instead would make it a literal string and stop it matching at all, which
is the one thing this function exists to get right."
  (format #f "*~a*" (string-join (string-split pattern #\space) "\\ ")))

(define (virtual-machine-shell-detection)
  "Return the shell the wizard asks this module's questions with.

Three functions, all rendered from the tables above: @code{detect_virtual_machine}
prints the kind, @code{virtual_machine_name} its label, and
@code{virtual_machine_packages} the guest packages that kind wants from xbps -
the installer's target is Void, whatever the medium was built on."
  (format #f "detect_virtual_machine() {
    local field text=''
    local dir='~a'
    for field in ~a; do
        if [ -r \"$dir/$field\" ]; then
            text=\"$text $(tr 'A-Z' 'a-z' < \"$dir/$field\" 2>/dev/null)\"
        fi
    done
    case \"$text\" in
~a
    esac
}

virtual_machine_name() {
~a
}

virtual_machine_packages() {
~a
}
"
          (virtual-machine-dmi-dir)
          (string-join virtual-machine-dmi-fields " ")
          (string-join
           (append
            (map (lambda (row)
                   (format #f "        ~a) printf '~a\\n' ;;"
                           (string-join
                            (map virtual-machine-shell-pattern (cdr row))
                            "|")
                           (car row)))
                 virtual-machine-signatures)
            (list "        *) printf '\\n' ;;"))
           "\n")
          (virtual-machine-shell-case
           "1"
           (map (lambda (row)
                  (cons (list (symbol->string (car row))) (cdr row)))
                virtual-machine-labels))
          (virtual-machine-shell-case
           "1"
           (map (lambda (row)
                  (cons (list (symbol->string (car row)))
                        (string-join (cdr row) " ")))
                (assq-ref (virtual-machine-guest-packages) 'xbps)))))

;;; virtual-machine.scm ends here
