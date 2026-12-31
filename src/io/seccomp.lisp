;;;; src/io/seccomp.lisp --- The system calls a program shut in is refused.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A seccomp filter refuses a program in the sandbox (sandbox.lisp) the system
;;;; calls no decoder needs and that reach into the kernel's most exposed parts:
;;;; mounting, namespaces, kernel modules and keys, tracing other processes,
;;;; io_uring, BPF, sockets other than local ones, and pushing keys into a
;;;; terminal; nor may it make a named pipe or a device. A program given a copy on
;;;; the drive may not change any file's permissions or access list either.

(in-package #:tuatara.io)

(define-setting *sandbox-seccomp* t
  "Whether the kernel refuses a program decoding a file the system calls no
decoder needs (see the file's header), on x86-64 and AArch64.
- t: it refuses them (the standard).
- nil: they are left to the program, the rest of the sandbox kept."
  :values boolean)

(defparameter *seccomp-refused*
  '((:x86-64 #xC000003E
     ;; acct add_key keyctl request_key bpf chroot pivot_root mount umount2 unshare setns
     163 248 250 249 321 161 155 165 166 272 308
     ;; init_module finit_module delete_module kexec_load kexec_file_load reboot swapon swapoff syslog
     175 313 176 246 320 169 167 168 103
     ;; quotactl quotactl_fd perf_event_open ptrace process_vm_readv process_vm_writev userfaultfd
     179 443 298 101 310 311 323
     ;; uselib lookup_dcookie open_by_handle_at name_to_handle_at fanotify_init
     134 212 304 303 300
     ;; open_tree move_mount fsopen fsconfig fsmount fspick mount_setattr open_tree_attr
     428 429 430 431 432 433 442 467
     ;; io_uring_setup io_uring_enter io_uring_register vhangup clock_adjtime clock_settime
     425 426 427 153 305 227
     ;; settimeofday adjtimex iopl ioperm nfsservctl pidfd_getfd
     164 159 172 173 180 438
     ;; mknod mknodat
     133 259)
    (:arm64 #xC00000B7
     89 217 219 218 280 51 41 40 39 97 268
     105 273 106 104 294 142 224 225 116
     60 443 241 117 270 271 282
     18 265 264 262
     428 429 430 431 432 433 442 467
     425 426 427 58 266 112
     170 171 42 438
     33))
  "For each processor the seccomp filter knows (a feature of the Lisp, then
the kernel's AUDIT_ARCH number), the system calls refused, by number.")

(defparameter *seccomp-guarding*
  '((:x86-64
     ;; chmod fchmod fchmodat fchmodat2 setxattr lsetxattr fsetxattr setxattrat
     90 91 268 452 188 189 190 463)
    (:arm64
     ;; fchmod fchmodat fchmodat2 setxattr lsetxattr fsetxattr setxattrat
     52 53 452 5 6 7 463))
  "For each processor, the system calls also refused to a program given a copy
on the drive (DISK-COPY), by number: those that change a file's permissions,
directly or through its access list (system.posix_acl_access), and so could
make the read-only copy writable to its owner, which the program runs as.
Without them, opening it again to write is refused by its permissions.")

(defparameter *seccomp-direct*
  '((:x86-64
     ;; setsid setpgid
     112 109
     ;; chmod fchmod fchmodat fchmodat2 chown fchown lchown fchownat
     90 91 268 452 92 93 94 260
     ;; utime utimes utimensat futimesat
     132 235 280 261
     ;; setxattr lsetxattr fsetxattr setxattrat removexattr lremovexattr fremovexattr removexattrat
     188 189 190 463 197 198 199 466)
    (:arm64
     157 154
     52 53 452 55 54
     88
     5 6 7 463 14 15 16 466))
  "For each processor, the system calls also refused to a program started
directly in a process shut in already (MARK-SHUT-IN), by number: leaving its
process group or session, so that ending the group ends all it started, and
changing a file's permissions, owner, times or extended attributes, which
Landlock does not hold, so that it cannot lock the next program out of the
directories it needs.")

(defparameter *seccomp-held*
  '((:x86-64
     ;; socket socketpair connect
     41 53 42
     ;; kill tkill tgkill rt_sigqueueinfo rt_tgsigqueueinfo pidfd_send_signal
     62 200 234 129 297 424)
    (:arm64
     198 199 203
     129 130 131 138 240 424))
  "For each processor, the system calls also refused to a program held by
Landlock from a process not shut in (SANDBOX-RUN's LANDLOCK), by number:
making a socket of any family, so that it reaches none of the sockets of
your session, its bus, agents and display among them, which Landlock does not
hold; and sending a signal, so that it cannot stop or end the editor or
another program of yours. It shares the editor's processes and its local
sockets, where a sandbox has its own.")

(defun seccomp-cpu ()
  "The entry of *SECCOMP-REFUSED* for the processor the editor runs on, or NIL
for one the seccomp filter does not know."
  (find-if (lambda (entry) (member (first entry) *features*)) *seccomp-refused*))

(defparameter *seccomp-calls*
  '((:x86-64 :clone 56 :clone3 435 :ioctl 16 :socket 41 :fcntl 72)
    (:arm64 :clone 220 :clone3 435 :ioctl 29 :socket 198 :fcntl 25))
  "For each processor, the numbers of the system calls the seccomp filter
looks into the arguments of.")

(defun seccomp-program (&key guarded direct held)
  "The seccomp filter of the sandbox as the octets of a classic BPF program,
as bwrap's --seccomp reads it, for the processor here. It is NIL on one it
does not know. Another processor's calls (32-bit ones on x86-64) end the
program. The calls of *SECCOMP-REFUSED* fail with EPERM, with GUARDED those
of *SECCOMP-GUARDING* too, with DIRECT those of *SECCOMP-DIRECT* and with
HELD those of *SECCOMP-HELD*. clone3 fails with ENOSYS (so that its flags,
out of reach of the filter, are asked through clone). clone making a
namespace fails too, and so do ioctl pushing input into a terminal (TIOCSTI,
TIOCLINUX) and a socket that is not a local one (AF_UNIX). With HELD, so do
naming a process to be signalled when a file is ready (fcntl F_SETOWN and
F_SETOWN_EX, ioctl FIOSETOWN and SIOCSPGRP). Everything else is let be."
  (let* ((cpu (seccomp-cpu))
         (calls (and cpu (rest (assoc (first cpu) *seccomp-calls*))))
         (code '()))
    (when cpu
      (let ((allow #x7FFF0000) (kill #x80000000)
            (eperm (logior #x00050000 1)) (enosys (logior #x00050000 38)) (eafnosupport (logior #x00050000 97)))
        (labels ((op (opcode jt jf k) (push (list opcode jt jf k) code))
                 (ret (k) (push (list #x06 0 0 k) code))
                 (refuse-with (call values)
                   ;; CALL fails with EPERM when its second argument is among VALUES; the call's number loaded after
                   (op #x15 0 (+ (length values) 3) call)
                   (op #x20 0 0 24)
                   (loop for (value . more) on values
                         do (if more (op #x15 (length more) 0 value) (op #x15 0 1 value)))
                   (ret eperm)
                   (op #x20 0 0 0)))
          (op #x20 0 0 4)                                   ; the processor
          (op #x15 1 0 (second cpu))
          (ret kill)
          (op #x20 0 0 0)                                   ; the call
          (when (eq (first cpu) :x86-64)                    ; x32 calls
            (op #x35 0 1 #x40000000)
            (ret eperm))
          (dolist (number (remove-duplicates
                           (append (cddr cpu) (and guarded (rest (assoc (first cpu) *seccomp-guarding*)))
                                   (and direct (rest (assoc (first cpu) *seccomp-direct*)))
                                   (and held (rest (assoc (first cpu) *seccomp-held*))))))
            (op #x15 0 1 number)
            (ret eperm))
          (op #x15 0 1 (getf calls :clone3))
          (ret enosys)
          ;; clone with CLONE_NEWNS, NEWCGROUP, NEWUTS, NEWIPC, NEWUSER, NEWPID, NEWNET or NEWTIME
          (op #x15 0 4 (getf calls :clone))
          (op #x20 0 0 16)
          (op #x45 0 1 #x7E020080)
          (ret eperm)
          (op #x20 0 0 0)
          ;; ioctl TIOCSTI and TIOCLINUX; held, FIOSETOWN and SIOCSPGRP too, and fcntl F_SETOWN and F_SETOWN_EX
          (refuse-with (getf calls :ioctl) (append '(#x5412 #x541C) (and held '(#x8901 #x8902))))
          (when held
            (refuse-with (getf calls :fcntl) '(8 15)))
          ;; socket of another family than AF_UNIX
          (op #x15 0 4 (getf calls :socket))
          (op #x20 0 0 16)
          (op #x15 1 0 1)
          (ret eafnosupport)
          (op #x20 0 0 0)
          (ret allow)))
      (let ((octets (make-array (* 8 (length code)) :element-type '(unsigned-byte 8))))
        (loop for (opcode jt jf k) in (reverse code)
              for at from 0 by 8
              do (octets-put-integer octets opcode 2 :at at)
                 (setf (aref octets (+ at 2)) jt (aref octets (+ at 3)) jf)
                 (octets-put-integer octets k 4 :at (+ at 4)))
        octets))))

(defun sandbox-filtered-p ()
  "True when programs in the sandbox run under its seccomp filter: turned on
(*SANDBOX-SECCOMP*) and a processor it knows."
  (and *sandbox-seccomp* (seccomp-cpu) t))
