;;;; test/tools.lisp --- The scripts of tools/: the desktop entry, the development container, the AppImage.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test tools
  :description "The scripts of tools/ that build, install and set up Tuatara.")

(defun tools-script (name)
  "The native path of the script NAME in this repository's tools/."
  (uiop:native-namestring (asdf:system-relative-pathname :tuatara (format nil "tools/~a" name))))

(defun bash-output (script &rest arguments)
  "What bash prints running the text SCRIPT with ARGUMENTS as $1 and on."
  (uiop:run-program (list* "bash" "-c" script "_" arguments) :output :string :ignore-error-status t))

(define-test (tools desktop-entry-exec-line)
  ;; a path with characters a desktop entry's Exec= line treats specially: each
  ;; escaped as a quoted argument wants it after the line is read as a string
  (let* ((entry (tuatara.program::desktop-entry :application :program "/opt/50%/a\\b\"c`d$e f|g&h/tuatara"))
         (line (find-if (lambda (line) (uiop:string-prefix-p "Exec=" line))
                        (uiop:split-string entry :separator '(#\Newline)))))
    (is string= "Exec=\"/opt/50%%/a\\\\\\\\b\\\\\"c\\\\`d\\\\$e f|g&h/tuatara\" --gui %F" line))
  ;; no word with a control character in it, which would end the line
  (fail (tuatara.program::exec-argument (format nil "/opt/a~%Exec=evil")) 'tuatara.runtime:refusal)
  ;; a path holding a key of the template stays as it is
  (let ((entry (tuatara.program::desktop-entry :daemon :program "/opt/@TITLE@/@NAME@/tuatara" :name "work")))
    (true (search "Exec=\"/opt/@TITLE@/@NAME@/tuatara\" --daemon=work" entry) "~a" entry)))

(defun template-with-exec (name exec)
  "The template NAME of data/ as the scripts filled it before the program did,
its @EXEC@ replaced by EXEC."
  (let* ((text (uiop:read-file-string (asdf:system-relative-pathname :tuatara (format nil "data/~a" name))))
         (at (search "@EXEC@" text)))
    (concatenate 'string (subseq text 0 at) exec (subseq text (+ at 6)))))

(define-test (tools application-entries-as-before)
  ;; the application entry the program writes is, byte for byte, the one the scripts wrote: the packages'
  ;; and the AppImage's (tuatara), the AppImage installed (its path), the project's own
  (is string= (template-with-exec "tuatara.desktop.in" "tuatara") (tuatara.program::desktop-entry :application))
  (is string= (template-with-exec "tuatara.desktop.in"
                                  "\"/home/k a/50%%/x\\\\\\\\y\\\\\"z\\\\`\\\\$w|q&r/tuatara\"")
      (tuatara.program::desktop-entry :application :program "/home/k a/50%/x\\y\"z`$w|q&r/tuatara"))
  (is string= (template-with-exec "tuatara.desktop.in" "\"/opt/my tools/tuatara-tui.sh\"")
      (tuatara.program::desktop-entry :application :program "/opt/my tools/tuatara-tui.sh")))

(defun desktop-entry-valid-p (path)
  "True when desktop-file-validate finds nothing wrong in the entry at PATH,
or is not installed here; what it says as a second value. Its hint that a program
of two main categories may stand in the menu twice is left out: that is meant."
  (if (tuatara.io:find-program "desktop-file-validate")
      (multiple-value-bind (out error code)
          (uiop:run-program (list "desktop-file-validate" path) :output :string :error-output :output
                                                                :ignore-error-status t)
        (declare (ignore error))
        (let ((said (remove-if (lambda (line)
                                 (or (string= line "")
                                     (and (search ": hint: " line) (search "more than one main category" line))))
                               (uiop:split-string out :separator '(#\Newline)))))
          (values (and (zerop code) (null said)) (format nil "~{~a~^~%~}" said))))
      (values t "")))

(define-test (tools application-entries-written)
  ;; both application entries, Tuatara's and the client's, written where asked, each valid, the client's
  ;; starting a client that falls back to an editor of its own
  (with-test-directory (directory)
    (let* ((dir (namestring (merge-pathnames "applications/" directory)))
           (paths (tuatara.program::write-application-entries dir "/opt/tuatara 1/tuatara")))
      (is equal (list (concatenate 'string dir "tuatara.desktop")
                      (concatenate 'string dir "tuatara-client.desktop"))
          paths)
      (dolist (path paths)
        (multiple-value-bind (valid said) (desktop-entry-valid-p path)
          (true valid "~a: ~a" path said))
        ;; under Utilities and under Development in the desktop's menu
        (true (search (format nil "~%Categories=Utility;Development;TextEditor;IDE;~%") (file-text path)) "~a" path))
      (let ((client (file-text (second paths))))
        (true (search (format nil "~%Name=Tuatara (client)~%") client))
        (true (search (format nil "~%Exec=\"/opt/tuatara 1/tuatara\" --gui --client --fallback %F~%") client)))
      ;; asked by the environment, as the scripts ask: the directory there, the program and its words as arguments
      (let ((again (namestring (merge-pathnames "again/" directory))))
        (sb-posix:setenv "TUATARA_DESKTOP_ENTRIES" again 1)
        (let ((out (with-output-to-string (*standard-output*)
                     (is = 0 (tuatara.program::desktop-entries-child '("tuatara"))))))
          (true (search "tuatara-client.desktop" out)))
        (false (sb-posix:getenv "TUATARA_DESKTOP_ENTRIES") "the request goes with its answer")
        (is string= (tuatara.program::desktop-entry :client)
            (file-text (concatenate 'string again "tuatara-client.desktop")))))))

(define-test (tools desktop-entries-request-checked)
  ;; the request to write desktop entries is taken only for this program and no word after it, into a
  ;; directory named from the root: a file named on the command line with the variable left set never
  ;; becomes a program the desktop runs, and the program starts as it would
  (with-test-directory (directory)
    (let* ((dir (namestring (merge-pathnames "applications/" directory)))
           (evidence (namestring (put-file (merge-pathnames "attachment.exe" directory) "MZ"))))
      (flet ((asked (dir &rest arguments)
               (sb-posix:setenv "TUATARA_DESKTOP_ENTRIES" dir 1)
               (let* ((code :none)
                      (said (with-output-to-string (*error-output*)
                              (let ((*standard-output* (make-broadcast-stream)))
                                (setf code (tuatara.program::desktop-entries-child arguments))))))
                 (false (sb-posix:getenv "TUATARA_DESKTOP_ENTRIES") "the request goes, taken or not")
                 (values code said))))
        (dolist (refused (list (list dir evidence) (list "applications/" "tuatara")
                               (list dir "tuatara" evidence) (list dir "tuatara" "--gui")
                               (list dir)))
          (multiple-value-bind (code said) (apply #'asked refused)
            (false code "~s taken" refused)
            (true (search "TUATARA_DESKTOP_ENTRIES left alone" said))
            (false (probe-file (concatenate 'string dir "tuatara.desktop")))))
        (is eql 0 (asked dir "tuatara"))
        (true (search (format nil "~%Exec=tuatara --gui %F~%")
                      (file-text (concatenate 'string dir "tuatara.desktop"))))))
    ;; this program (the AppImage's path when it runs from one), or the launcher of the checkout it was
    ;; built in
    (let ((self (namestring (merge-pathnames "checkout/build/tuatara" directory)))
          (launcher (namestring (merge-pathnames "checkout/tools/tuatara-tui.sh" directory))))
      (dolist (file (list self launcher))
        (put-file (ensure-directories-exist file) ""))
      (false (tuatara.program::desktop-entries-refusal "/a/" (list self) :self self))
      (false (tuatara.program::desktop-entries-refusal "/a/" (list launcher) :self self))
      (true (tuatara.program::desktop-entries-refusal "/a/" (list "/bin/sh" "--light") :self "/bin/sh"))
      (true (tuatara.program::desktop-entries-refusal "/a/" (list "/bin/sh") :self self))))
  ;; the program quoted as the Exec line needs
  (is string= "\"a b\"" (tuatara.program::exec-argument "a b")))

(define-test (tools desktop-entries-program-named-from-root)
  ;; the program an entry starts is named from the root, never relative to where the request was made; an
  ;; AppImage named by the environment alone is not taken for this program
  (with-test-directory (directory)
    (let ((self (namestring (merge-pathnames "checkout/build/tuatara" directory))))
      (put-file (ensure-directories-exist self) "")
      (uiop:with-current-directory ((merge-pathnames "checkout/" directory))
        (let ((why (tuatara.program::desktop-entries-refusal "/a/" (list "build/tuatara") :self self)))
          (true (and why (search "not named from the root" why)) "~a" why)))
      (let ((before (sb-posix:getenv "APPIMAGE")))
        (sb-posix:setenv "APPIMAGE" "/bin/sh" 1)
        (unwind-protect
             (true (tuatara.program::desktop-entries-refusal "/a/" (list "/bin/sh") :self self)
                   "an inherited APPIMAGE taken")
          (if before (sb-posix:setenv "APPIMAGE" before 1) (sb-posix:unsetenv "APPIMAGE")))))))

(define-test (tools autostart-generated)
  ;; tuatara --generate-autostart writes the daemon's autostart entry and says where; never over a file
  ;; there, a link neither; --daemon=NAME writes the named daemon's
  (let* ((directory (namestring (uiop:xdg-config-home "autostart/")))
         (path (concatenate 'string directory "tuatara-daemon.desktop"))
         (named (concatenate 'string directory "tuatara-daemon-work.desktop")))
    (true (uiop:subpathp (pathname directory) *test-home-directory*) "the tests' own configuration directory")
    (unwind-protect
         (progn
           (let ((out (with-output-to-string (*standard-output*)
                        (is = 0 (tuatara.program:main '("--generate-autostart"))))))
             (true (search (format nil "Wrote ~a" path) out)))
           (let ((text (file-text path)))
             (true (search (format nil "~%Exec=") text))
             (true (search (format nil " --daemon~%") text))
             (true (search (format nil "~%Name=Tuatara daemon~%") text))
             (true (search (format nil "~%NoDisplay=true~%") text)))
           (multiple-value-bind (valid said) (desktop-entry-valid-p path)
             (true valid "~a" said))
           (alexandria:write-string-into-file "mine" path :if-exists :supersede)
           (let ((said (with-output-to-string (*error-output*)
                         (is = 1 (tuatara.program:main '("--generate-autostart"))))))
             (true (search "move it away" said)))
           (is string= "mine" (file-text path) "a file there is left as it is")
           (let ((out (with-output-to-string (*standard-output*)
                        (is = 0 (tuatara.program:main '("--generate-autostart" "--daemon=work"))))))
             (true (search named out)))
           (let ((text (file-text named)))
             (true (search (format nil " --daemon=work~%") text))
             (true (search (format nil "~%Name=Tuatara daemon (work)~%") text)))
           ;; a link where the entry goes is not written through
           (delete-file named)
           (let ((target (concatenate 'string directory "target")))
             (tuatara.io:make-symbolic-link target named)
             (is = 1 (tuatara.program:main '("--generate-autostart" "--daemon=work")))
             (false (probe-file target) "nothing written through the link")))
      (dolist (file (list path named))
        (ignore-errors (tuatara.io:remove-file file)))))
  ;; the program named as the PATH finds it when it is this one, else by its own path
  (is string= "tuatara" (tuatara.program::autostart-program :self "/bin/sh" :found "/bin/sh"))
  (is string= "/bin/sh" (tuatara.program::autostart-program :self "/bin/sh" :found "/bin/ls"))
  (is string= "/bin/sh" (tuatara.program::autostart-program :self "/bin/sh" :found nil)))

(define-test (tools remove-desktop-takes-both)
  ;; tools/install-desktop.sh --remove takes away both application entries and the icon, and no program but
  ;; the AppImage it put there
  (with-test-directory (directory)
    (let* ((home (merge-pathnames "home/" directory))
           (applications (merge-pathnames ".local/share/applications/" home))
           (bin (merge-pathnames ".local/bin/tuatara" home)))
      (ensure-directories-exist applications)
      (ensure-directories-exist bin)
      (dolist (name '("tuatara.desktop" "tuatara-client.desktop" "other.desktop"))
        (put-file (merge-pathnames name applications) "[Desktop Entry]"))
      (put-file bin "#!/bin/sh")
      (uiop:run-program (list "bash" (tools-script "install-desktop.sh") "--remove")
                        :output nil :error-output nil
                        :environment (list (format nil "HOME=~a" (uiop:native-namestring home))
                                           (format nil "XDG_DATA_HOME=~a"
                                                   (uiop:native-namestring (merge-pathnames ".local/share/" home)))
                                           "PATH=/usr/bin:/bin"))
      (false (probe-file (merge-pathnames "tuatara.desktop" applications)))
      (false (probe-file (merge-pathnames "tuatara-client.desktop" applications)))
      (true (probe-file (merge-pathnames "other.desktop" applications)))
      (true (probe-file bin) "not an AppImage: left"))))

(define-test (tools install-desktop-keeps-the-icons-without-new-ones)
  ;; installed from a tree with no icons to put in their place, the icons there before are kept, and it says so
  (with-test-directory (directory)
    (let* ((home (merge-pathnames "home/" directory))
           (icon (merge-pathnames ".local/share/icons/hicolor/32x32/apps/tuatara.png" home))
           (script (merge-pathnames "tree/tools/install-desktop.sh" directory)))
      (ensure-directories-exist script)
      (uiop:copy-file (tools-script "install-desktop.sh") script)
      (ensure-directories-exist icon)
      (put-file icon "png")
      (multiple-value-bind (out error code)
          (uiop:run-program (list "bash" (uiop:native-namestring script))
                            :output :string :error-output :string :ignore-error-status t
                            :environment (list (format nil "HOME=~a" (uiop:native-namestring home))
                                               (format nil "XDG_DATA_HOME=~a"
                                                       (uiop:native-namestring (merge-pathnames ".local/share/" home)))
                                               "PATH=/usr/bin:/bin"))
        (declare (ignore out))
        (is = 1 code)
        (true (search "No icons" error) "~a" error)
        (true (probe-file icon) "the icon there before is kept")))))

(define-test (tools weekly-check-asked-first)
  ;; setting up the container starts no weekly network job unless asked, and
  ;; with no one to answer, none is started
  (with-test-directory (directory)
    (let ((tools (merge-pathnames "tools/" directory))
          (bin (merge-pathnames "bin/" directory))
          (started (merge-pathnames "started" directory)))
      (ensure-directories-exist tools)
      (ensure-directories-exist bin)
      (uiop:copy-file (tools-script "toolbox-setup.sh") (merge-pathnames "toolbox-setup.sh" tools))
      (flet ((script (path text)
               (with-open-file (o path :direction :output) (write-string text o))
               (sb-posix:chmod (uiop:native-namestring path) #o755)))
        (script (merge-pathnames "check-updates.sh" tools)
                (format nil "#!/bin/sh~%touch '~a'~%" (uiop:native-namestring started)))
        (script (merge-pathnames "toolbox" bin)
                (format nil "#!/bin/sh~%[ \"$1\" = list ] && echo ' x tuatara-made-up y'~%exit 0~%")))
      (uiop:run-program (list "bash" (uiop:native-namestring (merge-pathnames "toolbox-setup.sh" tools)))
                        :input nil :output nil :error-output nil :ignore-error-status t
                        :environment (list (format nil "PATH=~a:/usr/bin:/bin" (uiop:native-namestring bin))
                                           "TUATARA_CONTAINER=tuatara-made-up"))
      (false (probe-file started)))))

(define-test (tools appimage-runtime-pinned)
  ;; the runtime put at the front of every AppImage: a fixed release for the machine's processor, checked by its
  ;; SHA-256, one for each processor a release is built on, and the source archive of it and of each library linked
  ;; into it pinned the same way
  (let ((runtime (tools-text "appimage-runtime.sh"))
        (appimage (tools-text "appimage.sh")))
    (true (cl-ppcre:scan "(?m)^runtime_release=[0-9]{8}$" runtime))
    (is = 2 (length (cl-ppcre:all-matches-as-strings "(?m)^runtime_sha256_(x86_64|aarch64)=[0-9a-f]{64}$" runtime)))
    (dolist (part '("type2-runtime" "libfuse" "squashfuse" "zstd" "zlib" "musl" "mimalloc"))
      (true (cl-ppcre:scan (format nil "(?m)^~a [^ ]+ [^ ]+ [0-9a-f]{64} \\\\\\nhttps://[^ ]+$" part) runtime) part))
    (true (search ". tools/appimage-runtime.sh" appimage))
    (true (search "runtime=\"$(appimage_runtime \"$tools_dir\" \"$processor\")\"" appimage))
    (true (search "--runtime-file \"$runtime\"" appimage))
    (false (search "runtime_url" appimage))
    ;; a processor of no runtime is refused before its name is used to look up a sum, so that it is never run
    (is string= (format nil "no AppImage runtime is pinned for x[$(echo ran >&2)]~%refused 1~%")
        (bash-output ". \"$1\"; appimage_runtime_address 'x[$(echo ran >&2)]' 2>&1; echo \"refused $?\""
                     (tools-script "appimage-runtime.sh")))
    ;; the libraries of Alpine named as they were on the runtime's day, with the faults mended since
    (true (cl-ppcre:scan "(?m)^runtime_aports_commit=[0-9a-f]{40}$" runtime))
    (true (search "aports/-/tree/$runtime_aports_commit" runtime))
    (false (search "tree/3.21-stable" runtime))
    (dolist (fault '("CVE-2026-6042" "CVE-2026-40200" "CVE-2026-107891"))
      (true (search fault runtime) fault))))

(define-test (tools appimage-runtime-licences-and-sources-carried)
  ;; the licences of the runtime and of what is linked into it go inside the AppImage before it is packed, and
  ;; their source archives beside the libraries' sources before those are packed; each archive is taken only as
  ;; pinned, and a licence that is not in its archive stops the build
  (let ((appimage (tools-text "appimage.sh")))
    (true (< (search "appimage_runtime_licences \"$tools_dir\" \"$appdir/tuatara/licenses/appimage-runtime\""
                     appimage)
             (search "\"$appimagetool\" --appimage-extract-and-run" appimage)))
    (true (< (search "appimage_runtime_sources \"$tools_dir\" \"$sources_dir/appimage-runtime\"" appimage)
             (search "tuatara-library-sources | zstd" appimage)))
    (true (search "appimage_runtime_parts" appimage)))
  (with-test-directory (directory)
    (let ((said (bash-output "cd \"$1\" && mkdir -p made/one-1 made/two-2 cache
echo 'Permission is hereby granted' > made/one-1/LICENSE
echo 'GNU LESSER GENERAL PUBLIC LICENSE' > made/two-2/COPYING
tar -C made -czf one-1.tar.gz one-1 && tar -C made -czf two-2.tar.gz two-2
checked_download() {
  echo \"$3  $PWD/${1##*/}\" | sha256sum -c --status || { echo \"refused $1\"; return 1; }
  cp \"${1##*/}\" \"$2\"
}
. \"$2\"
runtime_parts=\"one one-1 LICENSE $(sha256sum < one-1.tar.gz | cut -c1-64) https://example.org/one-1.tar.gz
two two-2 COPYING $(sha256sum < two-2.tar.gz | cut -c1-64) https://example.org/two-2.tar.gz\"
appimage_runtime_licences cache licences && appimage_runtime_sources cache sources && echo carried
ls licences sources
appimage_runtime_parts
runtime_parts=\"one one-1 NOTICE $(sha256sum < one-1.tar.gz | cut -c1-64) https://example.org/one-1.tar.gz\"
appimage_runtime_licences cache licences 2>/dev/null || echo 'no NOTICE'
runtime_parts=\"one one-1 LICENSE 0000000000000000000000000000000000000000000000000000000000000000 https://example.org/one-1.tar.gz\"
appimage_runtime_sources cache sources || echo 'not pinned'"
                             (uiop:native-namestring directory) (tools-script "appimage-runtime.sh"))))
      (dolist (expected (list "carried" "README" "one-LICENSE" "two-COPYING" "one-1.tar.gz" "two-2.tar.gz"
                              (format nil "two	https://example.org/two-2.tar.gz	")
                              "no NOTICE" "refused https://example.org/one-1.tar.gz" "not pinned"))
        (true (search expected said) "~a in ~a" expected said)))))

(define-test (tools grammars-compiled-one-way)
  ;; tools/grammars.sh and tools/fuzz-grammars.sh compile a grammar alike, the
  ;; fuzzing with its assertions kept
  (with-test-directory (directory)
    (let ((src (uiop:native-namestring (merge-pathnames "src/" directory))))
      (ensure-directories-exist src)
      (dolist (name '("parser.c" "scanner.cc"))
        (with-open-file (o (concatenate 'string src name) :direction :output) (write-line "" o)))
      (flet ((calls (&rest options)
               (uiop:split-string
                (string-right-trim '(#\Newline)
                                   (apply #'bash-output
                                          (format nil ". '~a'
cc() { printf 'cc'; printf ' [%s]' \"$@\"; echo; }
c++() { printf 'c++'; printf ' [%s]' \"$@\"; echo; }
compile_grammar \"$@\"" (tools-script "grammar-build.sh"))
                                          src "/tmp/made-up/g.so" options))
                :separator '(#\Newline))))
        (let ((plain (calls))
              (fuzzed (calls "--assertions")))
          (is = 3 (length plain))
          (true (search "[-DNDEBUG]" (first plain)))
          (true (search "[-DNDEBUG]" (second plain)))
          (true (search "safe-ctype.h]" (first plain)))
          (true (search "[-fvisibility=hidden]" (second plain)))
          (is = 3 (length fuzzed))
          (false (search "NDEBUG" (format nil "~{~a~}" fuzzed)))
          (false (search "[]" (format nil "~{~a~}" fuzzed)))
          (true (search "safe-ctype.h]" (first fuzzed))))))))

(define-test (tools grammar-generation-failure-stops)
  ;; a patched grammar whose parser cannot be generated again stops the build,
  ;; saying why, and leaves no parser of before to be compiled
  (with-test-directory (directory)
    (let* ((grammar (uiop:native-namestring (merge-pathnames "grammar/" directory)))
           (parser (concatenate 'string grammar "src/parser.c")))
      (ensure-directories-exist parser)
      (flet ((generated (program)
               (with-open-file (o parser :direction :output :if-exists :supersede) (write-line "/* before */" o))
               (bash-output (format nil ". '~a'
cli=\"$1/../cli\"; printf '#!/bin/sh\\n%s\\n' \"$2\" > \"$cli\"; chmod +x \"$cli\"
generate_parser \"$1\" \"$cli\" 2>&1; echo \"went on\"" (tools-script "grammar-build.sh"))
                            (string-right-trim "/" grammar) program)))
        (let ((said (generated "echo 'grammar.js: no such rule' >&2; exit 1")))
          (true (search "no such rule" said))
          (true (search "could not be generated" said))
          (false (search "went on" said))
          (false (probe-file parser)))
        (let ((said (generated "echo 'a single element rule'; echo '/* new */' > src/parser.c")))
          (true (search "went on" said))
          (false (search "single element" said))
          (is string= (format nil "/* new */~%") (uiop:read-file-string parser)))))))

(define-test (tools grammar-names-not-in-the-manifest-refused)
  ;; a grammar named that the manifest does not hold, a name mistyped, stops the source check and the fuzzer
  ;; before anything is asked about or built, saying which
  (with-test-directory (directory)
    (let ((tools (merge-pathnames "tools/" directory)))
      (ensure-directories-exist tools)
      (dolist (script '("check-grammar-sources.sh" "fuzz-grammars.sh" "grammar-build.sh" "fetch.sh" "inside.sh"))
        (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
      (write-test-file directory "syntax/grammars.tsv"
                       (format nil "python~ahttps://example.invalid/python~a0123~aMIT~%" #\Tab #\Tab #\Tab))
      (dolist (script '("check-grammar-sources.sh" "fuzz-grammars.sh"))
        (multiple-value-bind (out error status)
            (uiop:run-program (list "env" "TUATARA_CONTAINER=tuatara-none-such" "bash"
                                    (uiop:native-namestring (merge-pathnames script tools)) "pyhton")
                              :output :string :error-output :string :ignore-error-status t)
          (is = 2 status "~a: ~a~a" script out error)
          (true (search "no grammar called pyhton" error) "~a: ~a" script error))))))

(define-test (tools grammar-difference-holds-every-grammar-js)
  ;; the difference read before a pin moves holds the .js files of a grammar in a directory of its repository and
  ;; what they require, not only the grammar.js at the top, what src/ holds first; a binding's is left out
  (with-test-directory (directory)
    (let ((said (bash-output "set -e; cd \"$1\"; git init -q
for f in grammar.js typescript/grammar.js common/define.js bindings/node/index.js src/scanner.c; do
  mkdir -p \"$(dirname \"$f\")\"; echo one > \"$f\"; done
git add -A; git -c user.name=t -c user.email=t@example.invalid -c commit.gpgsign=false commit -q -m one
for f in grammar.js typescript/grammar.js common/define.js bindings/node/index.js src/scanner.c; do echo two > \"$f\"; done
git -c user.name=t -c user.email=t@example.invalid -c commit.gpgsign=false commit -q -a -m two
https_git() { git \"$@\"; }
files=. old=HEAD~1 commit=HEAD work=.
eval \"$(sed -n '/^printf .*order\"$/p; /https_git -C \"$files\" diff -O/,/[^\\\\]$/p' \"$2\" |
        sed 's/ diff -O/ diff --name-only -O/')\""
                             (uiop:native-namestring directory) (tools-script "check-grammar-sources.sh"))))
      (is equal '("src/scanner.c" "common/define.js" "grammar.js" "typescript/grammar.js")
          (uiop:split-string (string-trim '(#\Newline) said) :separator '(#\Newline))))))

(define-test (tools code-health-report-where-asked)
  ;; tools/code-health.sh REPORT-FILE writes the report at that name as given from where it is run, not in the
  ;; repository it changes to; the sections are stand-ins
  (with-test-directory (directory)
    (let ((root (merge-pathnames "repository/" directory)) (elsewhere (merge-pathnames "elsewhere/" directory)))
      (ensure-directories-exist elsewhere)
      (ensure-directories-exist (merge-pathnames "tools/" root))
      (uiop:copy-file (tools-script "code-health.sh") (merge-pathnames "tools/code-health.sh" root))
      (write-test-file root "tools/inside.sh"
                       "in_tree() { for s in 3-dead 4-sizes 6-index 9-kept; do echo \"0 none\" > \"$work/$s\"; done; }")
      (dolist (stub '("possible-copies.sh" "line-check.py" "package-reaches.py" "long-prompts.py"))
        (write-test-file root (format nil "tools/~a" stub) (format nil "#!/bin/sh~%echo \"0 none\"~%"))
        (sb-posix:chmod (uiop:native-namestring (merge-pathnames (format nil "tools/~a" stub) root)) #o755))
      (bash-output "cd \"$1\" && git init -q
git -c user.name=t -c user.email=t@example.invalid -c commit.gpgsign=false commit -q --allow-empty -m one
cd \"$2\" && bash \"$1/tools/code-health.sh\" report.txt"
                   (uiop:native-namestring root) (uiop:native-namestring elsewhere))
      (true (probe-file (merge-pathnames "report.txt" elsewhere)))
      (false (probe-file (merge-pathnames "report.txt" root))))))

(define-test (tools released-packages-from-the-newest-published-release)
  ;; tools/distro-packages.sh --released takes the newest release that is not a draft, whose files can be fetched;
  ;; when GitHub does not answer, or answers nonsense, no release and nothing more said, so that its own sentence is
  (flet ((tag (json)
           (multiple-value-bind (out error status)
               (uiop:run-program (list "env" (format nil "JSON=~a" json) "bash" "-c" "set -euo pipefail
github_api() { [ -n \"$JSON\" ] && printf '%s' \"$JSON\" || return 1; }
eval \"$(sed -n '/^  tag=\"\\$({ github_api/,/|| true)\"$/p' \"$1\")\"
echo \"tag=$tag\"" "_" (tools-script "distro-packages.sh"))
                                 :output :string :error-output :string :ignore-error-status t)
             (list status (string-trim '(#\Newline) out) error))))
    (is equal '(0 "tag=0.90.72" "")
        (tag "[{\"tag_name\":\"0.90.73\",\"draft\":true},{\"tag_name\":\"0.90.72\",\"draft\":false}]"))
    (is equal '(0 "tag=" "") (tag ""))
    (is equal '(0 "tag=" "") (tag "not json"))))

(define-test (tools program-built-again-after-data)
  ;; build/tuatara is made again when a source of it is newer, data/'s starter init
  ;; file and LaTeX templates among them, by one test the scripts share
  (with-test-directory (directory)
    (let ((root (string-right-trim "/" (uiop:native-namestring directory))))
      (flet ((stale-p ()
               (string= "stale" (string-trim '(#\Newline)
                                             (bash-output (format nil ". '~a'; image_stale \"$1\" && echo stale || echo fresh"
                                                                  (tools-script "inside.sh"))
                                                          root))))
             (made (name seconds-ago)
               (let ((path (format nil "~a/~a" root name)))
                 (ensure-directories-exist path)
                 (with-open-file (o path :direction :output :if-exists :supersede) (write-line "" o))
                 (uiop:run-program (list "touch" "-d" (format nil "@~d" (- (sb-posix:time) seconds-ago)) path))
                 path)))
        (made "src/core.lisp" 100)
        (true (stale-p))
        (sb-posix:chmod (made "build/tuatara" 50) #o755)
        (false (stale-p))
        (made "data/latex-templates/article.tex" 10)
        (true (stale-p))
        (made "build/tuatara" 5)
        (sb-posix:chmod (format nil "~a/build/tuatara" root) #o755)
        (false (stale-p))
        (made "data/init.lisp" 1)
        (true (stale-p)))))
  (true (search "image_stale \"$root\"" (uiop:read-file-string (tools-script "tuatara-tui.sh")))))

(define-test (tools terminal-library-built-again-only-for-its-inputs)
  ;; the terminal library is built again when its pin, a patch, layout.c or shim.c change, not when
  ;; the script that builds it is only reworded
  (with-test-directory (directory)
    (let ((root (string-right-trim "/" (uiop:native-namestring directory))))
      (flet ((put (name text)
               (let ((path (format nil "~a/~a" root name)))
                 (ensure-directories-exist path)
                 (with-open-file (o path :direction :output :if-exists :supersede) (write-string text o))
                 path))
             (run (&rest arguments)
               (multiple-value-bind (out err code)
                   (uiop:run-program (list* "env" "PATH=/nonexistent:/usr/bin:/bin" "bash"
                                            (format nil "~a/tools/terminal-library.sh" root) arguments)
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore err))
                 (values (string-trim '(#\Newline) out) code))))
        (put "tools/terminal-library.sh" (uiop:read-file-string (tools-script "terminal-library.sh")))
        (put "tools/fetch.sh" (uiop:read-file-string (tools-script "fetch.sh")))
        (put "lisp/terminal/library.pin" (format nil "repository	x~%commit	y~%zig	99.0.0~%version	1~%"))
        (put "lisp/terminal/layout.c" "int main(void) { return 0; }")
        (put "lisp/terminal/shim.c" "")
        (dolist (made '("libghostty-vt.so" "libtuatara-terminal.so" "layout.sexp" "LICENSE-ghostty"
                        "licenses/licenses.tsv"))
          (put (format nil "build/terminal/~a" made) ""))
        (put "build/terminal/.built-from" (format nil "~a~%" (run "--stamp")))
        (is = 0 (nth-value 1 (run)))
        (put "tools/terminal-library.sh"
             (concatenate 'string (uiop:read-file-string (tools-script "terminal-library.sh"))
                          (format nil "~%# a comment reworded~%")))
        (is = 0 (nth-value 1 (run)))
        (dolist (input '("lisp/terminal/patches/one.patch" "lisp/terminal/shim.c"))
          (put input "int changed;")
          (isnt = 0 (nth-value 1 (run)) input)
          (put "build/terminal/.built-from" (format nil "~a~%" (run "--stamp")))
          (is = 0 (nth-value 1 (run)) input))
        (delete-file (format nil "~a/lisp/terminal/patches/one.patch" root))
        (isnt = 0 (nth-value 1 (run)))))))

(define-test (tools terminal-library-patched-or-not-built)
  ;; each patch of the terminal library names the commit it is and when it may go; one that no longer applies
  ;; stops the build, said by its name, and the sources are left as their commit holds them
  (dolist (patch (terminal-library-patches))
    (let* ((text (uiop:read-file-string patch)) (heading (subseq text 0 (search "diff --git" text))))
      (true (cl-ppcre:scan "commit\\s[0-9a-f]{40}" heading) "~a" patch)
      (true (cl-ppcre:scan "remove\\s+this\\s+file\\s+when" heading) "~a" patch)))
  (with-test-directory (directory)
    (copy-repository-files directory "tools/terminal-library.sh" "tools/fetch.sh" "lisp/terminal/layout.c"
                           "lisp/terminal/shim.c")
    (write-test-script directory "bin/zig" (format nil "#!/bin/sh~%[ \"$1\" = version ] && echo 1 && exit 0~%~
                                                        cp text ../../seen; echo \"$@\" > ../../asked; exit 1~%"))
    (write-test-file directory "build/terminal-sources/text" (format nil "one~%"))
    (let* ((root (string-right-trim "/" (uiop:native-namestring directory)))
           (commit (string-trim '(#\Newline)
                                (bash-output "cd \"$1/build/terminal-sources\" && git init -q . &&
echo '* -text -ident -filter -working-tree-encoding -export-ignore -export-subst' > .git/info/attributes &&
git add text && git -c user.name=a -c user.email=a@example.org -c commit.gpgsign=false commit -qm one &&
git rev-parse HEAD" root))))
      (flet ((patch (from to)
               (write-test-file directory "lisp/terminal/patches/one.patch"
                                (format nil "Words.~2%diff --git a/text b/text~%--- a/text~%+++ b/text~%~
                                             @@ -1 +1 @@~%-~a~%+~a~%" from to)))
             (build ()
               (nth-value 1 (uiop:run-program (list "env" (format nil "PATH=~a/bin:/usr/bin:/bin" root) "bash"
                                                    (format nil "~a/tools/terminal-library.sh" root))
                                              :output :string :error-output :string :ignore-error-status t)))
             (text (name) (let ((file (merge-pathnames name directory)))
                            (and (probe-file file) (uiop:read-file-string file)))))
        (write-test-file directory "lisp/terminal/library.pin"
                         (format nil "repository	x~%commit	~a~%zig	1~%version	1.2.3~%" commit))
        (patch "two" "three")
        (true (search "patches/one.patch does not apply" (build)))
        (false (text "asked"))
        (patch "one" "two")
        (build)
        (is equal (format nil "two~%") (text "seen"))
        (true (search "-Dlib-version-string=1.2.3+patched " (text "asked")))
        (is equal (format nil "one~%") (text "build/terminal-sources/text"))
        (delete-file (merge-pathnames "lisp/terminal/patches/one.patch" directory))
        (build)
        (is equal (format nil "one~%") (text "seen"))
        (true (search "-Dlib-version-string=1.2.3 " (text "asked")))))))

(define-test (tools inside-starts-toolbox-only-from-its-own-environment)
  ;; another HOME, data or configuration directory, a CONTAINERS_ variable or no runtime
  ;; directory around toolbox moves podman to a new pause process, losing every running
  ;; container: refused before toolbox is asked anything, even which containers there are
  (flet ((own-p (environment)
           (string= "yes" (string-trim '(#\Newline)
                                       (bash-output (format nil "home=$(getent passwd \"$(id -un)\" | cut -d: -f6)
export HOME=\"$home\" XDG_RUNTIME_DIR=/run/user/1; unset XDG_DATA_HOME XDG_CONFIG_HOME
~a
. '~a'; own_environment_p 2>/dev/null && echo yes || echo no" environment (tools-script "inside.sh")))))))
    (true (own-p ""))
    (true (own-p "export XDG_DATA_HOME=\"$home/.local/share\""))
    (false (own-p "export HOME=/tmp/fence-home"))
    (false (own-p "export XDG_DATA_HOME=/tmp/fence-data"))
    (false (own-p "export XDG_CONFIG_HOME=/tmp/fence-config"))
    (false (own-p "export CONTAINERS_STORAGE_CONF=/tmp/storage.conf"))
    (false (own-p "unset XDG_RUNTIME_DIR")))
  (let ((text (tools-text "inside.sh")))
    (true (< (search "own_environment_p || return 1" text) (search "toolbox list --containers" text)))))

(define-test (tools inside-says-what-is-missing)
  ;; run on this system, a program that is not installed is said with what to install,
  ;; after env and its NAME=VALUE words, as the package tests run sbcl; one that is runs
  (flet ((inside (command)
           (bash-output (format nil "export TUATARA_CONTAINER=no-such-toolbox-here; . '~a'; ~a 2>&1; echo \"exit $?\""
                                (tools-script "inside.sh") command))))
    (let ((said (inside "inside env TUATARA_SOURCE=/tmp no-such-program-here --load x")))
      (true (search "No no-such-program-here on this system, and no toolbox called no-such-toolbox-here" said) "~a" said)
      (true (search "HACKING.org" said))
      (true (search "exit 127" said)))
    (is string= (format nil "ran~%exit 0~%") (inside "inside env A=1 echo ran"))))

(define-test (tools release-names-no-home-directory)
  ;; the release's program is built from a copy in a directory of its own, and refused
  ;; when it names this machine's home directory or user, which the check finds
  (let ((release (uiop:read-file-string (tools-script "release.sh"))))
    (true (search "git archive HEAD" release))
    (true (search "work=\"$(mktemp -d /tmp/tuatara-release-build.XXXXXX)\"" release))
    (true (search "trap 'rm -rf \"$work\"" release))
    (true (search "XDG_CACHE_HOME=\"$work/cache\"" release))
    (true (search "if names_this_machine \"$program\"; then" release)))
  (with-test-directory (directory)
    (let ((file (uiop:native-namestring (merge-pathnames "program" directory))))
      (flet ((names-p (text)
               (with-open-file (o file :direction :output :if-exists :supersede) (write-string text o))
               (string= "yes" (string-trim '(#\Newline)
                                           (bash-output (format nil "export HOME=/home/annt USER=annt; . '~a'
names_this_machine \"$1\" 2>/dev/null && echo yes || echo no" (tools-script "inside.sh"))
                                                        file)))))
        (false (names-p "sources in /tmp/tuatara-release-build.Kp3x9Q/src/"))
        (true (names-p (format nil "x~cy /home/annt/Projects/tuatara/src/core.lisp" (code-char 0))))
        ;; as the program keeps text not of its base characters: 32 bits to each
        (true (names-p (format nil "x~{~a~}" (loop for c across "/home/annt/src/"
                                                   collect (format nil "~c~3@{~c~:*~}" c (code-char 0))))))
        (true (names-p "built by annt"))))))

(define-test (tools release-carries-the-last-commit)
  ;; a release carries the last commit's files, not the working tree's, and stops when what the grammars and the
  ;; terminal library are built from has changes not committed
  (let ((release (tools-text "release.sh")))
    (true (search "git status --porcelain -- syntax lisp/terminal tools" release))
    (true (< (search "git status --porcelain -- syntax lisp/terminal tools" release)
             (search (format nil "~%tools/grammars.sh~%") release)))
    (dolist (copied '("cp -r \"syntax/" "cp syntax/" "cp -r data/" "cp LICENSE"))
      (false (search copied release) "~a" copied))
    (true (search "cp -r \"$work/src/syntax/$kind\"" release))))

(define-test (tools grammar-licences-as-spdx-has-them)
  ;; a grammar under the GNU GPL is written GPL-3.0-only or GPL-3.0-or-later, as its
  ;; package says; when nothing says which, it is left to be filled in by hand
  (with-test-directory (directory)
    (flet ((file (name text)
             (let ((path (merge-pathnames name directory)))
               (ensure-directories-exist path)
               (with-open-file (o path :direction :output :if-exists :supersede) (write-string text o)))))
      (file "syntax/grammars.tsv" (format nil "said	https://example.org/said	0	unknown~%unsaid	https://example.org/unsaid	0	unknown~%plain	https://example.org/plain	0	unknown~%handed	https://example.org/handed	0	unknown~%bare	https://example.org/bare	0	unknown"))
      (dolist (name '("said" "unsaid"))
        (file (format nil "build/grammar-sources/~a/COPYING" name)
              "GNU GENERAL PUBLIC LICENSE Version 3, 29 June 2007 ... either version 3 of the License, or (at your option) any later version."))
      (file "build/grammar-sources/said/package.json" "{\"license\": \"GPL-3.0-or-later\"}")
      (file "build/grammar-sources/unsaid/package.json" "{\"license\": \"GPL-3.0\"}")
      (file "build/grammar-sources/plain/LICENSE" "Permission is hereby granted, free of charge, to any person")
      ;; a grammar taken over under the Affero GPL, the first author's
      ;; licence kept below it in the same file
      (file "build/grammar-sources/handed/LICENSE"
            (format nil "GNU AFFERO GENERAL PUBLIC LICENSE~%Version 3, 19 November 2007~%...~%~
                         Copyright (c) 2021 A. Kaikoura~%~%Permission to use, copy, modify, and/or distribute this software~%~
                         for any purpose with or without fee is hereby granted, provided~%~
                         that the above copyright notice and this permission notice~%appear in all copies.~%"))
      (file "build/grammar-sources/handed/package.json" "{\"license\": \"AGPL-3.0-or-later\"}")
      (file "build/grammar-sources/bare/LICENSE"
            (format nil "Permission to use, copy, modify, and/or distribute this software for~%~
                         any purpose with or without fee is hereby granted.~%~%THE SOFTWARE IS PROVIDED \"AS IS\" ..."))
      (uiop:run-program (list "python3" "-I" "-c"
                              (format nil "import sys; sys.path.insert(0, '~a'); import licenses; licenses.main('~a')"
                                      (tools-script "languages") (uiop:native-namestring directory)))
                        :output nil :error-output nil)
      (is equal '("GPL-3.0-or-later" "unknown" "MIT" "AGPL-3.0-or-later AND ISC" "0BSD")
          (mapcar (lambda (line) (fourth (uiop:split-string line :separator '(#\Tab))))
                  (uiop:read-file-lines (merge-pathnames "syntax/grammars.tsv" directory)))))))

(defun licence-names-of (&rest arguments)
  "The exit status of tools/licence-names.sh run with ARGUMENTS, and what it
printed, the error output after the output."
  (multiple-value-bind (out error status)
      (uiop:run-program (list* "bash" (tools-script "licence-names.sh") arguments)
                        :output :string :error-output :string :ignore-error-status t)
    (values status (concatenate 'string out error))))

(define-test (tools licence-names-boost-and-unicode-not-mit)
  ;; the Boost and the Unicode licence open as the MIT one does, and are named as themselves
  (with-test-directory (directory)
    (flet ((names (name text)
             (let ((path (uiop:native-namestring (write-test-file directory name text))))
               (string-right-trim '(#\Newline) (nth-value 1 (licence-names-of path))))))
      (is string= "BSL-1.0"
          (names "boost/LICENSE" "Permission is hereby granted, free of charge, to any person or organization
obtaining a copy of the software and accompanying documentation covered by this license"))
      (is string= "Unicode-3.0"
          (names "unicode/LICENSE" "UNICODE LICENSE V3 Permission is hereby granted, free of charge, to any person
obtaining a copy of data files and any associated documentation (the Data Files)")))))

(define-test (tools licence-names-read-from-the-text)
  ;; each licence a file holds is named, two in one file both; a label agrees
  ;; with the files only when it names what they hold, all of it, a GNU
  ;; licence whatever it says of later versions; a LICENSES/ directory may hold
  ;; more than the label names
  (with-test-directory (directory)
    (let ((handed (write-test-file directory "handed/LICENSE"
                                   (format nil "GNU AFFERO GENERAL PUBLIC LICENSE~%Version 3, 19 November 2007~%...~%~
                                                Copyright (c) 2021 A. Kaikoura~%~%Permission to use, copy, modify, and/or distribute this software~%~
                                                for any purpose with or without fee is hereby granted, provided~%~
                                                that the above copyright notice and this permission notice~%appear in all copies.~%")))
          (bare (write-test-file directory "bare/LICENSE"
                                 (format nil "Permission to use, copy, modify, and/or distribute this software for~%~
                                              any purpose with or without fee is hereby granted.~%~%THE SOFTWARE IS PROVIDED \"AS IS\" ...")))
          (gpl (write-test-file directory "gpl/COPYING"
                                (format nil "                    GNU GENERAL PUBLIC LICENSE~%                       Version 3, 29 June 2007~%~
                                             ... the GNU Affero General Public License ...")))
          (mit (write-test-file directory "dual/LICENSE-MIT"
                                "Permission is hereby granted, free of charge, to any person obtaining a copy"))
          (apache (write-test-file directory "dual/LICENSE-APACHE"
                                   (format nil "                              Apache License~%                        Version 2.0, January 2004~%")))
          (named (write-test-file directory "named/LICENSE"
                                  (format nil "SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception~%")))
          (reuse (write-test-file directory
                                  "reuse/LICENSES/CC0-1.0.txt"
                                  "Creative Commons Legal Code CC0 1.0 Universal"))
          (mpl (write-test-file directory "reuse/LICENSE.txt" "Mozilla Public License Version 2.0"))
          (none (write-test-file directory "none/LICENSE" "All rights reserved.")))
      (flet ((names (&rest files)
               (multiple-value-bind (status out) (apply #'licence-names-of (mapcar #'uiop:native-namestring files))
                 (is = 0 status)
                 (uiop:split-string (string-right-trim '(#\Newline) out) :separator '(#\Newline))))
             (agrees (label &rest files)
               (multiple-value-bind (status out) (apply #'licence-names-of "--agrees" label
                                                        (mapcar #'uiop:native-namestring files))
                 (values (zerop status) out))))
        (is equal '("AGPL-3.0" "ISC") (names handed))
        (is equal '("0BSD") (names bare))
        (is equal '("GPL-3.0") (names gpl))
        (is equal '("Apache-2.0" "LLVM-exception") (names named))
        (false (agrees "0BSD" handed))
        (multiple-value-bind (agreed out) (agrees "0BSD" handed)
          (declare (ignore agreed))
          (true (search "not in the label: AGPL-3.0 ISC" out) "~a" out)
          (true (search "in no file: 0BSD" out) "~a" out))
        (false (agrees "AGPL-3.0-or-later" handed))
        (true (agrees "AGPL-3.0-or-later AND ISC" handed))
        (false (agrees "ISC" bare))
        (true (agrees "0BSD" bare))
        (true (agrees "GPL-3.0-only" gpl))
        (true (agrees "GPL-3.0-or-later" gpl))
        (false (agrees "Apache-2.0" mit apache))
        (true (agrees "MIT OR Apache-2.0" mit apache))
        (false (agrees "(MIT OR Apache-2.0) AND W3C-20150513" mit apache))
        (true (agrees "Apache-2.0 WITH LLVM-exception" named))
        (true (agrees "MPL-2.0" mpl reuse))
        (false (agrees "MPL-2.0 AND MIT" mpl reuse))
        (false (agrees "MIT" none))
        ;; a licence named by an identifier or a notice, without its text
        (multiple-value-bind (status out) (licence-names-of "--untexted" (uiop:native-namestring named))
          (is = 0 status)
          (is string= (format nil "Apache-2.0~%LLVM-exception~%") out))
        (let ((notice (write-test-file directory "notice/LICENSE.md"
                                       (format nil
                                               "This program is free software: you can redistribute it and/or modify~%~
                                                    it under the terms of the GNU General Public License as published by~%~
                                                    the Free Software Foundation, either version 3 of the License, or~%~
                                                    (at your option) any later version.~%"))))
          (is equal '("GPL-3.0") (names notice))
          (is string=
              (format nil "GPL-3.0~%")
              (nth-value 1 (licence-names-of "--untexted" (uiop:native-namestring notice))))
          (is string= "" (nth-value 1 (licence-names-of "--untexted" (uiop:native-namestring notice) (uiop:native-namestring gpl)))))
        (is string= "" (nth-value 1 (licence-names-of "--untexted" (uiop:native-namestring handed))))))))

(defun grammar-origin (directory name licence)
  "A git repository NAME under DIRECTORY with one commit, a LICENSE file of the
text LICENCE: its address and its commit."
  (let ((origin (merge-pathnames (format nil "~a/" name) directory)))
    (write-test-file origin "LICENSE" licence)
    (values (format nil "file://~a" (uiop:native-namestring origin))
            (string-trim '(#\Newline)
                         (bash-output "set -e; cd \"$1\"; git init -q
git add LICENSE; git -c user.name=t -c user.email=t@example.invalid commit -q -m one
git rev-parse HEAD" (uiop:native-namestring origin))))))

(defun run-grammars-script (directory manifest)
  "Run a copy of tools/grammars.sh in DIRECTORY with MANIFEST as its
syntax/grammars.tsv: its exit status, and its output and error output."
  (let ((tools (merge-pathnames "tools/" directory)))
    (ensure-directories-exist tools)
    (dolist (script '("grammars.sh" "grammars-inside.sh" "grammar-build.sh" "fetch.sh" "inside.sh" "licence-names.sh"))
      (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
    ;; what the script reads to tell whether it has anything to do
    (dolist (file '("syntax/grammar-inputs.sha256" "syntax/syntax.c" "syntax/helper.c" "syntax/syntax.h"
                    "syntax/safe-ctype.h" "syntax/counted-memory.h" "syntax/patches/other.patch" "syntax/licenses/other.txt"))
      (write-test-file directory file ""))
    (write-test-file directory "syntax/grammars.tsv" manifest)
    (multiple-value-bind (out error status)
        (uiop:run-program (list "env" "TUATARA_CONTAINER=tuatara-none-such" "GIT_ALLOW_PROTOCOL=file"
                                "bash" (uiop:native-namestring (merge-pathnames "grammars.sh" tools)))
                          :output :string :error-output :string :ignore-error-status t)
      (values status (concatenate 'string out error)))))

(define-test (tools grammars-built-again-for-a-library-gone)
  ;; tools/grammars.sh, with nothing it reads changed since its last build, builds again when the library of a
  ;; grammar of the manifest is gone from build/grammars/; with every library there it does nothing
  (with-test-directory (directory)
    (let ((tools (merge-pathnames "tools/" directory))
          (out (merge-pathnames "build/grammars/" directory)))
      (ensure-directories-exist tools)
      (dolist (script '("grammars.sh" "grammar-build.sh" "fetch.sh" "inside.sh" "licence-names.sh"))
        (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
      ;; the build itself only leaves a mark that it was asked for
      (write-test-file tools "grammars-inside.sh" (format nil "touch \"$2/build-asked\"~%"))
      (dolist (file '("syntax/grammar-inputs.sha256" "syntax/syntax.c" "syntax/helper.c" "syntax/syntax.h"
                      "syntax/safe-ctype.h" "syntax/counted-memory.h"))
        (write-test-file directory file ""))
      (write-test-file directory "syntax/grammars.tsv"
                       (format nil "g	https://example.invalid/g	0123abcd	MIT~%~
                                    g/node_modules/h	https://example.invalid/h	0123abcd	MIT~%"))
      (write-test-file out "tuatara-syntax-helper" "")
      (sb-posix:chmod (uiop:native-namestring (merge-pathnames "tuatara-syntax-helper" out)) #o755)
      ;; the stamp of a build of what is there now, as the script works it out
      (bash-output "root=\"$1\"; eval \"$(sed -n '/^shopt -s nullglob/,/^wanted=/p' \"$root/tools/grammars.sh\")\"
printf '%s\\n' \"$wanted\" > \"$root/build/grammars/.built-from\""
                   (string-right-trim "/" (uiop:native-namestring directory)))
      (flet ((build-asked-p ()
               (uiop:delete-file-if-exists (merge-pathnames "build-asked" out))
               (uiop:run-program (list "env" "TUATARA_CONTAINER=tuatara-none-such"
                                       "bash" (uiop:native-namestring (merge-pathnames "grammars.sh" tools)))
                                 :ignore-error-status t :output nil :error-output nil)
               (and (probe-file (merge-pathnames "build-asked" out)) t)))
        (write-test-file out "g.so" "")
        (false (build-asked-p) "everything is there")
        (delete-file (merge-pathnames "g.so" out))
        (true (build-asked-p) "the library of g is gone")))))

(define-test (tools grammars-stop-on-a-misnamed-licence)
  ;; tools/grammars.sh compiles nothing of a grammar whose licence the manifest
  ;; names otherwise than its licence files
  (with-test-directory (directory)
    (multiple-value-bind (url commit)
        (grammar-origin directory "origin"
                        (format nil "GNU AFFERO GENERAL PUBLIC LICENSE~%Version 3, 19 November 2007~%"))
      (flet ((build (label)
               (run-grammars-script directory (format nil "g	~a	~a	~a~%" url commit label))))
        (multiple-value-bind (status out) (build "0BSD")
          (is = 1 status)
          (true (search "names the licence of g otherwise" out) "~a" out)
          (true (search "g: the label says 0BSD, the licence files hold AGPL-3.0" out) "~a" out))
        ;; named as its file names it, it goes on to be checked and compiled
        (multiple-value-bind (status out) (build "AGPL-3.0-or-later")
          (declare (ignore status))
          (false (search "otherwise than its licence files" out) "~a" out)
          (true (probe-file (merge-pathnames "build/grammars/licenses/g/LICENSE" directory)) "~a" out))
        ;; a text of syntax/licenses/ for a grammar whose own files hold it stops it
        (write-test-file directory "syntax/licenses/g.txt"
                         (format nil "GNU AFFERO GENERAL PUBLIC LICENSE~%Version 3~%"))
        (multiple-value-bind (status out) (build "AGPL-3.0-or-later")
          (is = 1 status)
          (true (search "has a text for g, whose own licence files hold" out) "~a" out))))))

(define-test (tools grammars-carry-the-text-of-a-licence-only-named)
  ;; a grammar whose licence file only names its licence has the text of
  ;; syntax/licenses/NAME.txt carried beside it; without that text it stops
  (with-test-directory (directory)
    (multiple-value-bind (url commit)
        (grammar-origin directory "origin" (format nil "SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception~%"))
      (let ((manifest (format nil "w	~a	~a	Apache-2.0 WITH LLVM-exception~%" url commit)))
        (multiple-value-bind (status out) (run-grammars-script directory manifest)
          (is = 1 status)
          (true (search "w: its files name Apache-2.0 LLVM-exception without the text" out) "~a" out)
          (true (search "name a licence without its text" out) "~a" out))
        (write-test-file directory "syntax/licenses/w.txt"
                         (format nil "                                 Apache License~%                           Version 2.0, January 2004~%...~%~
                                      ---- LLVM Exceptions to the Apache 2.0 License ----~%"))
        (multiple-value-bind (status out) (run-grammars-script directory manifest)
          (declare (ignore status))
          (false (search "without its text" out) "~a" out)
          (false (search "otherwise than its licence files" out) "~a" out)
          (true (probe-file (merge-pathnames "build/grammars/licenses/w/LICENSE" directory)) "~a" out)
          (true (search "Version 2.0, January 2004"
                        (uiop:read-file-string (merge-pathnames "build/grammars/licenses/w/LICENSE-TEXT" directory)))))))))

(define-test (tools language-generators-share-their-helpers)
  ;; the generators of tools/languages/ write Lisp strings one way, from common.py
  (is string= (format nil "(\"a\\\"b\" \"c\\\\d\")~%")
      (uiop:run-program (list "python3" "-I" "-c"
                              (format nil "import sys; sys.path.insert(0, '~a'); from common import lisp_list; print(lisp_list(['a\"b', 'c\\\\d']))"
                                      (tools-script "languages")))
                        :output :string))
  (dolist (script '("generate.py" "tools.py" "languages.py"))
    (let ((text (uiop:read-file-string (tools-script (format nil "languages/~a" script)))))
      (true (search "from common import" text) script)
      (false (search "def lisp_string" text) script)
      (false (search "def lisp_text" text) script)
      (false (search "HELIX = " text) script))))

(define-test (tools language-manifest-names-its-helix-commit)
  ;; generate.py stops unless languages.json records the commit of Helix it was read from, so a manifest made
  ;; without one could not be used; the generated files name the same commit
  (let* ((manifest (uiop:read-file-string (asdf:system-relative-pathname :tuatara "tools/languages/languages.json")))
         (key "\"commit\": \"")
         (start (+ (search key manifest) (length key)))
         (commit (subseq manifest start (position #\" manifest :start start)))
         (header (uiop:read-file-string (asdf:system-relative-pathname :tuatara "lisp/lsp/usual-tools.lisp"))))
    (is = 12 (length commit))
    (true (every (lambda (c) (digit-char-p c 16)) commit) commit)
    (true (search (format nil "commit ~a," commit) header))))

(defun archive-check-tree (directory)
  "In DIRECTORY, a copy of the archive script with a list of two made-up
libraries and a Quicklisp holding their archives; returns the script's path
and the Quicklisp directory."
  (let* ((tools (merge-pathnames "tools/" directory))
         (quicklisp (merge-pathnames "ql/" directory))
         (archives (merge-pathnames "dists/quicklisp/archives/" quicklisp)))
    (ensure-directories-exist tools)
    (ensure-directories-exist archives)
    (uiop:copy-file (tools-script "lisp-archives.sh") (merge-pathnames "lisp-archives.sh" tools))
    (uiop:copy-file (tools-script "fetch.sh") (merge-pathnames "fetch.sh" tools))
    (flet ((archive (name text)
             (with-open-file (o (merge-pathnames name archives) :direction :output :if-exists :supersede)
               (write-string text o))))
      (archive "one-1.tgz" "first")
      (archive "two-1.tgz" "second")
      (archive "stray-1.tgz" "not listed"))
    (with-open-file (o (merge-pathnames "lisp-archives.sha256" tools) :direction :output :if-exists :supersede)
      (format o "# made up~%")
      (dolist (name '("one-1.tgz" "two-1.tgz"))
        (write-string (string-right-trim '(#\Newline)
                                         (uiop:run-program (list "bash" "-c" "cd \"$1\" && sha256sum \"$2\"" "_"
                                                                 (uiop:native-namestring archives) name)
                                                           :output :string))
                      o)
        (terpri o)))
    (values (uiop:native-namestring (merge-pathnames "lisp-archives.sh" tools))
            (string-right-trim "/" (uiop:native-namestring quicklisp)))))

(define-test (tools lisp-archive-changed-is-refused)
  ;; the archives are as the list has them or the check stops, saying which
  (with-test-directory (directory)
    (multiple-value-bind (script quicklisp) (archive-check-tree directory)
      (flet ((run (&rest arguments)
               (multiple-value-bind (out error code)
                   (uiop:run-program (list* "bash" script arguments) :output :string :error-output :string
                                                                    :ignore-error-status t)
                 (declare (ignore out))
                 (values code error))))
        (is = 0 (run "check" quicklisp))
        (true (probe-file (format nil "~a/dists/quicklisp/.checked" quicklisp)) "a check that passed is stamped")
        (with-open-file (o (format nil "~a/dists/quicklisp/archives/two-1.tgz" quicklisp)
                           :direction :output :if-exists :append)
          (write-string "changed" o))
        (multiple-value-bind (code error) (run "check" quicklisp)
          (is = 1 code)
          (true (search "two-1.tgz is not the archive" error))
          (false (search "one-1.tgz" error)))
        (delete-file (format nil "~a/dists/quicklisp/archives/one-1.tgz" quicklisp))
        (multiple-value-bind (code error) (run "check" quicklisp)
          (is = 1 code)
          (true (search "one-1.tgz is not in" error)))
        (is = 1 (run "no-such-command"))))))

(define-test (tools lisp-library-loaded-is-the-listed-archive)
  ;; the library Quicklisp loads is the unpacked one its record of installed releases names: the check stops when
  ;; that is another version of a listed library, or has a file changed, while one not listed is left alone
  (with-test-directory (directory)
    (let* ((stem "one-20260101-git")
           (result
             (bash-output
              "cd \"$1\"
mkdir -p tools ql/dists/quicklisp/archives ql/dists/quicklisp/software ql/dists/quicklisp/installed/releases src/$2
cp \"$3\" \"$4\" tools/
echo 'int a;' > src/$2/one.lisp
tar -czf ql/dists/quicklisp/archives/$2.tgz -C src $2
(cd ql/dists/quicklisp/archives && sha256sum $2.tgz) > tools/lisp-archives.sha256
cp -r src/$2 ql/dists/quicklisp/software/
echo \"dists/quicklisp/software/$2/\" > ql/dists/quicklisp/installed/releases/one.txt
mkdir -p ql/dists/quicklisp/software/other-1 && echo x > ql/dists/quicklisp/software/other-1/f
check() { bash tools/lisp-archives.sh check \"$PWD/ql\" 2>&1 >/dev/null; echo \"status $?\"; }
check
echo changed >> ql/dists/quicklisp/software/$2/one.lisp
check
cp src/$2/one.lisp ql/dists/quicklisp/software/$2/one.lisp
echo 'dists/quicklisp/software/one-20250101-git/' > ql/dists/quicklisp/installed/releases/one.txt
check"
              (uiop:native-namestring directory) stem (tools-script "lisp-archives.sh") (tools-script "fetch.sh"))))
      (let ((first (search "status 0" result)))
        (true first "~a" result)
        (let ((second (search "is not what one-20260101-git.tgz holds" result)))
          (true second "~a" result)
          (true (and second (search "status 1" result :start2 second)) "~a" result)
          (let ((third (search "Quicklisp has installed one as" result)))
            (true third "~a" result)
            (true (and third (search "status 1" result :start2 third)) "~a" result)))))))

(define-test (tools quicklisp-loaded-only-with-the-listed-libraries)
  ;; whatever loads the libraries from the sources (the tests, the fuzzers, the manual) loads Quicklisp through
  ;; tools/quicklisp.lisp, which stops Lisp with exit 1, saying which, when a listed archive is not as listed
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (with-test-directory (directory)
        (multiple-value-bind (ignored quicklisp) (archive-check-tree directory)
          (declare (ignore ignored))
          (uiop:copy-file (tools-script "quicklisp.lisp") (merge-pathnames "tools/quicklisp.lisp" directory))
          (with-open-file (o (format nil "~a/setup.lisp" quicklisp) :direction :output :if-exists :supersede)
            (format o "(defpackage #:ql-setup (:export #:*quicklisp-home*))~%~
                       (defvar ql-setup:*quicklisp-home* #p\"~a/\")~%" quicklisp))
          (flet ((load-it ()
                   (multiple-value-bind (out error code)
                       (uiop:run-program (list "env" (format nil "QUICKLISP_SETUP=~a/setup.lisp" quicklisp)
                                               (namestring sb-ext:*runtime-pathname*) "--non-interactive"
                                               "--no-userinit" "--no-sysinit" "--load"
                                               (uiop:native-namestring (merge-pathnames "tools/quicklisp.lisp"
                                                                                        directory))
                                               "--eval" "(format t \"loaded~%\")")
                                         :output :string :error-output :string :ignore-error-status t)
                     (values code out error))))
            (multiple-value-bind (code out error) (load-it)
              (is = 0 code "~a" error)
              (true (search "loaded" out)))
            (with-open-file (o (format nil "~a/dists/quicklisp/archives/two-1.tgz" quicklisp)
                               :direction :output :if-exists :append)
              (write-string "changed" o))
            (multiple-value-bind (code out error) (load-it)
              (is = 1 code)
              (false (search "loaded" out))
              (true (search "two-1.tgz is not the archive" error) "~a" error)))))
      (skip "the tools run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools lisp-archives-installed-for-a-release)
  ;; the Quicklisp a release is compiled with is made new from the pinned client, index and listed archives, each
  ;; checked by its hash: nothing of the developer's own Quicklisp reaches it (a file it loads at start, an archive
  ;; not listed), it downloads nothing more, and a download kept with another hash stops it
  (with-test-directory (directory)
    (multiple-value-bind (script quicklisp) (archive-check-tree directory)
      (let ((cache (uiop:native-namestring (ensure-directories-exist (merge-pathnames "cache/" directory))))
            (new (uiop:native-namestring (merge-pathnames "new-ql" directory))))
        (flet ((file (name text)
                 (with-open-file (o (format nil "~a~a" cache name) :direction :output :if-exists :supersede)
                   (write-string text o)))
               (install (where)
                 (nth-value 2 (uiop:run-program (list "env" (format nil "QUICKLISP_SETUP=~a/setup.lisp" quicklisp)
                                                      "bash" script "install" where cache)
                                                :output nil :error-output nil :ignore-error-status t))))
          (dolist (name '("one-1.tgz" "two-1.tgz"))
            (uiop:copy-file (format nil "~a/dists/quicklisp/archives/~a" quicklisp name)
                            (format nil "~a~a" cache name)))
          (file "setup.lisp" "(setup)")
          (file "asdf.lisp" "(asdf)")
          (file "distinfo.txt" "name: quicklisp")
          (file "systems.txt" "# systems")
          (file "releases.txt" (format nil "one https://127.0.0.1:9/one-1.tgz 5 x x one-1 one.asd~%~
                                            two https://127.0.0.1:9/two-1.tgz 6 x x two-1 two.asd~%"))
          (bash-output "mkdir -p \"$1/client/quicklisp\" && echo 2021-02-13 > \"$1/client/quicklisp/version.txt\" &&
                        tar -C \"$1/client\" -cf \"$1/quicklisp.tar\" quicklisp" cache)
          ;; the copy of the script pins the made-up files
          (bash-output "cd \"$1\" && h() { sha256sum \"$1\" | cut -c1-64; } &&
                        for pin in client:quicklisp.tar setup:setup.lisp asdf:asdf.lisp; do
                          sed -i \"s/^${pin%%:*}_sha256=.*/${pin%%:*}_sha256=$(h ${pin#*:})/\" \"$2\"
                        done &&
                        for f in distinfo systems releases; do
                          sed -i \"s/\\\"$f.txt [0-9a-f]*\\\"/\\\"$f.txt $(h $f.txt)\\\"/\" \"$2\"
                        done"
                       cache script)
          ;; the developer's Quicklisp has a file it loads at start and an archive not listed
          (ensure-directories-exist (format nil "~a/local-init/" quicklisp))
          (with-open-file (o (format nil "~a/local-init/stray.lisp" quicklisp) :direction :output)
            (write-string "(error \"stray\")" o))
          (with-open-file (o (format nil "~a/setup.lisp" quicklisp) :direction :output :if-exists :supersede)
            (write-string "(developer)" o))
          (is = 0 (install new))
          (true (probe-file (format nil "~a/quicklisp/version.txt" new)))
          (is string= "(setup)" (uiop:read-file-string (format nil "~a/setup.lisp" new)))
          (true (probe-file (format nil "~a/dists/quicklisp/archives/one-1.tgz" new)))
          (true (probe-file (format nil "~a/dists/quicklisp/archives/two-1.tgz" new)))
          (true (probe-file (format nil "~a/dists/quicklisp/releases.txt" new)))
          (false (probe-file (format nil "~a/dists/quicklisp/archives/stray-1.tgz" new)))
          (false (probe-file (format nil "~a/local-init/" new)))
          (true (search "127.0.0.1" (uiop:read-file-string (format nil "~a/config/proxy-url.txt" new))))
          ;; made only in a new directory
          (is = 1 (install new))
          (file "two-1.tgz" "changed")
          (is = 1 (install (format nil "~a-again" new))))))))

(define-test (tools builds-check-the-archives-first)
  ;; every path that compiles the libraries checks their archives before it does, and a release and the machine
  ;; that builds one make their Quicklisp the one way: release.sh alone
  (let ((release (uiop:read-file-string (tools-script "release.sh")))
        (image (uiop:read-file-string (tools-script "build-image.sh")))
        (setup (uiop:read-file-string (tools-script "ci-setup.sh"))))
    (let ((install (search "tools/lisp-archives.sh install \"$work/quicklisp\"" release)))
      (true install)
      (true (< install (search "\"$work/src/tools/build-image.sh\"" release))))
    (false (search "quicklisp_setup" release))
    (true (search "tools/lisp-archives.sh tools/lisp-archives.sha256" release))
    (true (< (search "tools/lisp-archives.sh check" image) (search "build-image.lisp" image :from-end t)))
    (false (search "lisp-archives.sh" setup))
    (false (search "quicklisp.tar" setup))))

(defun manifest-rows ()
  "The rows of syntax/grammars.tsv, each a list of its fields."
  (loop for line in (uiop:read-file-lines (asdf:system-relative-pathname :tuatara "syntax/grammars.tsv"))
        unless (or (zerop (length line)) (char= (char line 0) #\#))
          collect (uiop:split-string line :separator '(#\Tab))))

(define-test (tools grammars-fetched-from-where-they-are)
  ;; no grammar is fetched by an address its repository has left (an owner
  ;; renamed, a repository moved to another owner: the old name may be taken
  ;; by anyone), nor pinned to a commit on no branch or tag of its repository
  (let ((rows (manifest-rows)))
    (dolist (old '("kepet19/tree-sitter-ldif" "jbellerb/tree-sitter-dhall" "markdoc-extra/tree-sitter-markdoc"
                   "wgsl-tooling-wg/tree-sitter-wesl" "the-mikedavis/tree-sitter-diff" "sogaiu/tree-sitter-clojure"
                   "ckafi/tree-sitter-elvish" "theHamsta/tree-sitter-glsl" "santhoshtr/tree-sitter-wikitext"
                   "amaanq/tree-sitter-kdl" "eonpatapon/tree-sitter-cue" "erasin/tree-sitter-po"
                   "MaeBrooks/tree-sitter-gren" "rhizoome/tree-sitter-ink" "jzelinskie/tree-sitter-spicedb"
                   "Philipp-M/tree-sitter-yuck"
                   ;; copies of a grammar kept on elsewhere: taken from where it is kept
                   "ikatyang/tree-sitter-yaml" "Giorbo/tree-sitter-sml"
                   "mtoohey31/tree-sitter-gitattributes" "numtide/tree-sitter-nix"
                   "RenjiSann/tree-sitter-xml" "KMikeeU/tree-sitter-dtd"
                   "ikatyang/tree-sitter-vue"
                   "themixednuts/tree-sitter-htmlx"
                   "polychromatist/tree-sitter-luau"
                   "sdoerner/tree-sitter-proto"
                   "xenogenics/tree-sitter-slisp"
                   "varpeti/tree-sitter-jinja2"
                   ;; its pin on a tag alone, the history rewritten: the grammar Helix takes in its place
                   "rhizoome/tree-sitter-ink2"))
      (false (find (format nil "https://github.com/~a" old) rows :key #'second :test #'string-equal)
             "~a has moved" old))
    ;; archived, their development carried on elsewhere
    (dolist (old '("https://github.com/poliorcetics/tree-sitter-just" "https://github.com/inko-lang/tree-sitter-inko"
                   "https://codeberg.org/maribu/tree-sitter-gnuplot" "https://codeberg.org/maribu/tree-sitter-proverif"
                   "https://github.com/tingerrr/tree-sitter-doxyfile/"))
      (false (find old rows :key #'second :test #'string-equal) "~a is archived" old))
    (dolist (orphan '("3d7c53b8038f9ebbb57cd2e61296180aa5c1cf64" "29f9c6707ce9dfc2fc915d175ec720b207f179f3"
                      "d98426109258b266e1e92358c5f11716d2e8f638"))
      (false (find orphan rows :key #'third :test #'string=) "~a is on no branch or tag" orphan))))

(defun grammar-build-output (script directory)
  "What bash prints running SCRIPT in DIRECTORY with tools/grammar-build.sh sourced, standard error with it."
  (uiop:run-program (list "bash" "-c" (format nil ". '~a'~%~a" (tools-script "grammar-build.sh") script))
                    :directory directory :output :string :error-output :output :ignore-error-status t))

(defun write-test-file (directory name text)
  "Write TEXT to NAME under DIRECTORY, its directories made."
  (let ((path (merge-pathnames name directory)))
    (ensure-directories-exist path)
    (with-open-file (o path :direction :output :if-exists :supersede) (write-string text o))
    path))

(define-test (tools grammar-inputs-are-what-is-compiled)
  ;; what compiling a grammar reads: its parser and scanner and the headers
  ;; they include from its repository (a relative path too), not the
  ;; system's; a header changed, or one added where an include finds it,
  ;; changes the hash
  (with-test-directory (directory)
    (write-test-file directory "src/parser.c" (format nil "#include \"tree_sitter/parser.h\"~%"))
    (write-test-file directory "src/scanner.c" (format nil "#include <stdio.h>~%#include \"../common/scan.h\"~%"))
    (write-test-file directory "src/tree_sitter/parser.h" (format nil "int a;~%"))
    (write-test-file directory "common/scan.h" (format nil "int b;~%"))
    (write-test-file directory "README" "not compiled")
    (is equal '("common/scan.h" "src/parser.c" "src/scanner.c" "src/tree_sitter/parser.h")
        (uiop:split-string (string-trim '(#\Newline)
                                        (grammar-build-output "grammar_inputs \"$PWD\" \"$PWD/src\"" directory))
                           :separator '(#\Newline)))
    (flet ((hash ()
             (string-trim '(#\Newline) (grammar-build-output "grammar_inputs_hash \"$PWD\" \"$PWD/src\"" directory))))
      (let ((first (hash)))
        (is = 64 (length first))
        (write-test-file directory "README" "still not compiled")
        (is string= first (hash) "a file not compiled leaves it")
        (write-test-file directory "common/scan.h" (format nil "int c;~%"))
        (isnt string= first (hash) "a header changed changes it")))))

(define-test (tools grammar-checkout-fetched-once-and-checked)
  ;; a grammar pinned by a tag object is fetched once, not again on each build;
  ;; a checkout changed, or with a file added, is refused, and so is one whose
  ;; inputs hash otherwise than recorded
  (with-test-directory (directory)
    (let* ((repo (merge-pathnames "repo/" directory))
           (out (grammar-build-output
                 (format nil "set -e
export GIT_ALLOW_PROTOCOL=file
git init -q '~a'; cd '~:*~a'
git -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one
git -c user.name=t -c user.email=t@example.invalid tag -a -m v1 v1
tag=$(git rev-parse v1)
cd '~a'
fetch_commit \"$PWD/g\" 'file://~a' \"$tag\"
touch g/.git/fetched-once
fetch_commit \"$PWD/g\" 'file://~a' \"$tag\"
[ -f g/.git/fetched-once ] && echo kept
echo 'x  g' > recorded
grammar_checked g \"$PWD/g\" \"$PWD/recorded\" x && echo clean
touch g/added
grammar_checked g \"$PWD/g\" \"$PWD/recorded\" x || echo refused-added
rm g/added
grammar_checked g \"$PWD/g\" \"$PWD/recorded\" y || echo refused-hash"
                         (uiop:native-namestring repo) (uiop:native-namestring directory)
                         (uiop:native-namestring repo) (uiop:native-namestring repo))
                 directory)))
      (true (search "kept" out) "~a" out)
      (true (search "clean" out))
      (true (search "refused-added" out))
      (true (search "refused-hash" out)))))

(define-test (tools grammar-fetch-tried-again)
  ;; a fetch that fails once, as a host answering 504 for a moment, is tried again
  (with-test-directory (directory)
    (let* ((repo (merge-pathnames "repo/" directory))
           (out (grammar-build-output
                 (format nil "set -e
export GIT_ALLOW_PROTOCOL=file FETCH_PAUSES=0
git init -q '~a'; cd '~:*~a'
git -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one
commit=$(git rev-parse HEAD)
cd '~a'
marker=$PWD/failed-once
https_git() {
  if [ \"$3\" = fetch ] && [ ! -f \"$marker\" ]; then touch \"$marker\"; return 128; fi
  GIT_TERMINAL_PROMPT=0 git \"$@\"
}
fetch_commit \"$PWD/g\" 'file://~a' \"$commit\" && echo fetched
[ -f failed-once ] && echo failed-first"
                         (uiop:native-namestring repo) (uiop:native-namestring directory)
                         (uiop:native-namestring repo))
                 directory)))
      (true (search "failed-first" out) "~a" out)
      (true (search "fetched" out) "~a" out))))

(define-test (tools grammar-fetched-from-the-mirror-first)
  ;; a grammar's own repository gone or silent stops nothing when the mirror holds the commit; one the mirror
  ;; lacks comes from its own repository; one neither has is not fetched; GitHub's grammars have no mirror
  (with-test-directory (directory)
    (let ((out (grammar-build-output
                (format nil "set -e
export GIT_ALLOW_PROTOCOL=file FETCH_PAUSES=
cd '~a'
for repo in own mirror; do
  git init -q $repo
  git -C $repo -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m $repo
done
own=$(git -C own rev-parse HEAD) copied=$(git -C mirror rev-parse HEAD)
git -C mirror update-ref refs/grammars/g/$copied HEAD
https_git() { GIT_TERMINAL_PROMPT=0 git \"$@\"; }
fetch_commit \"$PWD/g\" \"file://$PWD/gone\" $copied \"file://$PWD/mirror\" && echo from-the-mirror
fetch_commit \"$PWD/h\" \"file://$PWD/own\" $own \"file://$PWD/mirror\" && echo from-its-own
fetch_commit \"$PWD/i\" \"file://$PWD/gone\" $own \"file://$PWD/mirror\" || echo from-neither
echo \"github:$(grammar_mirror https://github.com/a/b):\"
echo \"other:$(grammar_mirror https://codeberg.org/a/b):\""
                        (uiop:native-namestring directory))
                directory)))
      (dolist (said '("from-the-mirror" "from-its-own" "from-neither" "github::"
                      "other:https://github.com/Tuatara-Editor/tuatara-grammar-mirror:"))
        (true (search said out) "~a: ~a" said out))))
  (true (search "\"$(grammar_mirror \"$url\")\"" (tools-text "grammars-inside.sh"))))

(define-test (tools grammar-source-check-stops-on-a-pin-off-branches)
  ;; the check before a bump stops on a pin on no branch or tag of its
  ;; repository, and passes one on a branch
  (with-test-directory (directory)
    (let ((repo (uiop:native-namestring (merge-pathnames "repo/" directory)))
          (tools (merge-pathnames "tools/" directory)))
      (ensure-directories-exist tools)
      (dolist (script '("check-grammar-sources.sh" "grammar-build.sh" "fetch.sh"))
        (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
      (let ((commits (uiop:split-string
                      (string-trim '(#\Newline)
                                   (bash-output (format nil "set -e
git init -q '~a'; cd '~:*~a'
c() { git -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m \"$1\"; }
c one; git rev-parse HEAD
git checkout -q -b gone; c lost; git rev-parse HEAD
git checkout -q main; git checkout -q -b tagged; c kept; git rev-parse HEAD; git tag kept
git checkout -q main; git branch -q -D gone tagged" repo)))
                      :separator '(#\Newline))))
        (flet ((check (commit)
                 (write-test-file directory "syntax/grammars.tsv" (format nil "g	file://~a	~a	MIT~%" repo commit))
                 (multiple-value-bind (out error status)
                     (uiop:run-program (list "env" "GIT_ALLOW_PROTOCOL=file"
                                             "bash" (uiop:native-namestring (merge-pathnames "check-grammar-sources.sh" tools)))
                                       :output :string :error-output nil :ignore-error-status t)
                   (declare (ignore error))
                   (values status out))))
          (multiple-value-bind (status out) (check (first commits))
            (is = 0 status "~a" out))
          (multiple-value-bind (status out) (check (second commits))
            (is = 1 status)
            (true (search "on no branch or tag" out)))
          ;; on a tag alone: watched, not stopped on
          (multiple-value-bind (status out) (check (third commits))
            (is = 0 status "~a" out)
            (true (search "only on a tag" out)))
          ;; a history that cannot be fetched stops it, whatever was fetched before
          (setf repo (uiop:native-namestring (merge-pathnames "moved-away/" directory)))
          (multiple-value-bind (status out) (check (first commits))
            (is = 1 status)
            (true (search "could not be fetched" out))))))))

(define-test (tools grammar-source-check-asks-tangled-who-keeps-it)
  ;; a grammar on tangled.org is named by its owner's did:plc: DID, and the
  ;; check asks the owner's records where the repository is: one declared by
  ;; another owner, one gone, an owner named by a domain (a handle, a
  ;; did:web:), git sent to another server than the records name, or answers
  ;; that cannot be had, stop it; the owner's own passes, and a change to a
  ;; DID after the day of the grammar's review is to be watched
  (with-test-directory (directory)
    (let* ((repo (uiop:native-namestring (merge-pathnames "repo/" directory)))
           (tools (merge-pathnames "tools/" directory))
           (bin (merge-pathnames "bin/" directory))
           (answers (merge-pathnames "answers/" directory))
           (url "https://tangled.org/did:plc:owner/g")
           (commit (string-trim '(#\Newline)
                                (bash-output (format nil "set -e
git init -q '~a'; cd '~:*~a'
git -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one; git rev-parse HEAD" repo)))))
      (ensure-directories-exist tools)
      (ensure-directories-exist answers)
      (dolist (script '("check-grammar-sources.sh" "grammar-build.sh" "fetch.sh"))
        (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
      (write-test-file directory "syntax/grammar-reviews.tsv" (format nil "g	2026-10-01~%"))
      ;; curl answers from answers/, a file named after the address asked, and
      ;; fails as with no network for any other
      (write-test-file bin "curl" (format nil "#!/bin/bash
for word; do case \"$word\" in http*) url=\"$word\" ;; esac; done
file='~a'\"$(printf %s \"$url\" | tr -c 'A-Za-z0-9' _)\"
[ -f \"$file\" ] || exit 6
cat \"$file\"~%" (uiop:native-namestring answers)))
      (bash-output "chmod +x \"$1\"" (uiop:native-namestring (merge-pathnames "curl" bin)))
      (flet ((answer (address text)
               (write-test-file answers (map 'string (lambda (c) (if (alphanumericp c) c #\_)) address) text))
             (check (address)
               (write-test-file directory "syntax/grammars.tsv" (format nil "g	~a	~a	MIT~%" address commit))
               (multiple-value-bind (out error status)
                   (uiop:run-program (list* "env"
                                            (format nil "PATH=~a:~a" (uiop:native-namestring bin) (uiop:getenv "PATH"))
                                            "GIT_CONFIG_COUNT=3" "GIT_ALLOW_PROTOCOL=file"
                                            (append
                                             (loop for from in (list url "https://tangled.org/owner.example/g"
                                                                     "https://tangled.org/did:web:owner.example/g")
                                                   for i from 0
                                                   collect (format nil
                                                                   "GIT_CONFIG_KEY_~d=url.file://~a.insteadOf" i repo)
                                                   collect (format nil "GIT_CONFIG_VALUE_~d=~a" i from))
                                             (list "bash" (uiop:native-namestring (merge-pathnames "check-grammar-sources.sh" tools)))))
                                     :output :string :error-output nil :ignore-error-status t)
                 (declare (ignore error))
                 (values status out))))
        (answer "https://plc.directory/did:plc:owner"
                "{\"id\":\"did:plc:owner\",\"service\":[{\"id\":\"#atproto_pds\",\"serviceEndpoint\":\"https://pds.example\"}]}")
        (answer "https://plc.directory/did:plc:repo"
                "{\"id\":\"did:plc:repo\",\"service\":[{\"id\":\"#atproto_pds\",\"serviceEndpoint\":\"https://knot.example\"}]}")
        (answer "https://plc.directory/did:plc:owner/log/audit" "[{\"createdAt\":\"2026-09-01T10:00:00Z\"}]")
        (answer "https://plc.directory/did:plc:repo/log/audit" "[{\"createdAt\":\"2026-09-02T10:00:00Z\"}]")
        (answer "https://pds.example/xrpc/com.atproto.repo.getRecord?repo=did:plc:owner&collection=sh.tangled.repo&rkey=g"
                "{\"value\":{\"knot\":\"knot.example\",\"repoDid\":\"did:plc:repo\"}}")
        (answer "https://tangled.org/did:plc:owner/g/info/refs?service=git-upload-pack"
                "https://knot.example/did:plc:repo/info/refs?service=git-upload-pack")
        (flet ((declared (owner)
                 (answer "https://knot.example/xrpc/com.atproto.repo.getRecord?repo=did:plc:repo&collection=org.tangled.repo.manifest&rkey=self"
                         (format nil "{\"value\":{\"declaration\":{\"name\":\"g\",\"owner\":\"~a\"}}}" owner))))
          (declared "did:plc:owner")
          (multiple-value-bind (status out) (check url)
            (is = 0 status "~a" out)
            (false (search "WATCH" out) "~a" out))
          ;; the repository's DID changed after the review: watched
          (answer "https://plc.directory/did:plc:repo/log/audit"
                  "[{\"createdAt\":\"2026-09-02T10:00:00Z\"},{\"createdAt\":\"2026-10-20T10:00:00Z\"}]")
          (multiple-value-bind (status out) (check url)
            (is = 0 status "~a" out)
            (true (search "did:plc:repo was changed on 2026-10-20" out) "~a" out))
          ;; git sent to another server than the records name
          (answer "https://tangled.org/did:plc:owner/g/info/refs?service=git-upload-pack"
                  "https://elsewhere.example/did:plc:repo/info/refs?service=git-upload-pack")
          (multiple-value-bind (status out) (check url)
            (is = 1 status)
            (true (search "sends git to https://elsewhere.example" out) "~a" out))
          (answer "https://tangled.org/did:plc:owner/g/info/refs?service=git-upload-pack"
                  "https://knot.example/did:plc:repo/info/refs?service=git-upload-pack")
          ;; declared by another owner: moved
          (declared "did:plc:other")
          (multiple-value-bind (status out) (check url)
            (is = 1 status)
            (true (search "is now did:plc:other/g" out) "~a" out)))
        ;; an owner named by a domain, which can change hands
        (dolist (owner '("owner.example" "did:web:owner.example"))
          (multiple-value-bind (status out) (check (format nil "https://tangled.org/~a/g" owner))
            (is = 1 status)
            (true (search (format nil "~a names a domain" owner) out) "~a" out)))
        ;; no record keyed g, and the owner's records cannot be listed
        (answer "https://pds.example/xrpc/com.atproto.repo.getRecord?repo=did:plc:owner&collection=sh.tangled.repo&rkey=g"
                "{\"error\":\"RecordNotFound\",\"message\":\"Could not locate record\"}")
        (multiple-value-bind (status out) (check url)
          (is = 1 status)
          (true (search "no record of did:plc:owner's is keyed g" out) "~a" out))
        ;; none of them named g either: gone
        (answer "https://pds.example/xrpc/com.atproto.repo.listRecords?repo=did:plc:owner&collection=sh.tangled.repo&limit=100"
                "{\"records\":[{\"value\":{\"name\":\"h\",\"knot\":\"knot.example\"}}]}")
        (multiple-value-bind (status out) (check url)
          (is = 1 status)
          (true (search "is gone" out) "~a" out))
        ;; a record named g, kept under another key, is the repository's
        (answer "https://pds.example/xrpc/com.atproto.repo.listRecords?repo=did:plc:owner&collection=sh.tangled.repo&limit=100"
                "{\"records\":[{\"value\":{\"name\":\"g\",\"knot\":\"knot.example\",\"repoDid\":\"did:plc:repo\"}}]}")
        (answer "https://knot.example/xrpc/com.atproto.repo.getRecord?repo=did:plc:repo&collection=org.tangled.repo.manifest&rkey=self"
                "{\"value\":{\"declaration\":{\"name\":\"g\",\"owner\":\"did:plc:owner\"}}}")
        (multiple-value-bind (status out) (check url)
          (is = 0 status "~a" out))
        ;; a DID document for another DID than the one asked about
        (answer "https://plc.directory/did:plc:owner"
                "{\"id\":\"did:plc:someone\",\"service\":[{\"id\":\"#atproto_pds\",\"serviceEndpoint\":\"https://pds.example\"}]}")
        (multiple-value-bind (status out) (check url)
          (is = 1 status)
          (true (search "cannot be told" out) "~a" out))
        ;; no answer from the directory of DIDs
        (uiop:delete-file-if-exists (merge-pathnames "https___plc_directory_did_plc_owner" answers))
        (multiple-value-bind (status out) (check url)
          (is = 1 status)
          (true (search "cannot be told" out) "~a" out))))))

(define-test (tools grammar-source-check-reads-a-sourcehut-redirect)
  ;; git.sr.ht answers a repository moved with a redirect: one to the same
  ;; place, spelt in other case or with a / at its end, passes; one to
  ;; another owner stops the check, named as it is
  (with-test-directory (directory)
    (let* ((repo (uiop:native-namestring (merge-pathnames "repo/" directory)))
           (tools (merge-pathnames "tools/" directory))
           (bin (merge-pathnames "bin/" directory))
           (url "https://git.sr.ht/~owner/Grammar")
           (commit (string-trim '(#\Newline)
                                (bash-output (format nil "set -e
git init -q '~a'; cd '~:*~a'
git -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one; git rev-parse HEAD" repo)))))
      (ensure-directories-exist tools)
      (dolist (script '("check-grammar-sources.sh" "grammar-build.sh" "fetch.sh"))
        (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
      (write-test-file directory "syntax/grammars.tsv" (format nil "g	~a	~a	MIT~%" url commit))
      (flet ((check (code target)
               ;; curl writes what -w asks, as curl does, with the answer given here
               (write-test-file bin "curl" (format nil "#!/bin/bash
while [ $# -gt 0 ]; do [ \"$1\" = -w ] && format=\"$2\"; shift; done
format=\"${format//'%{http_code}'/~a}\"; printf '%b' \"${format//'%{redirect_url}'/~a}\"~%" code target))
               (bash-output "chmod +x \"$1\"" (uiop:native-namestring (merge-pathnames "curl" bin)))
               (multiple-value-bind (out error status)
                   (uiop:run-program (list "env" (format nil "PATH=~a:~a" (uiop:native-namestring bin) (uiop:getenv "PATH"))
                                           "GIT_CONFIG_COUNT=1" "GIT_ALLOW_PROTOCOL=file"
                                           (format nil "GIT_CONFIG_KEY_0=url.file://~a.insteadOf" repo)
                                           (format nil "GIT_CONFIG_VALUE_0=~a" url)
                                           "bash" (uiop:native-namestring (merge-pathnames "check-grammar-sources.sh" tools)))
                                     :output :string :error-output nil :ignore-error-status t)
                 (declare (ignore error))
                 (values status out))))
        (multiple-value-bind (status out) (check 200 "")
          (is = 0 status "~a" out))
        (multiple-value-bind (status out) (check 301 "https://git.sr.ht/~owner/grammar/")
          (is = 0 status "~a" out))
        (multiple-value-bind (status out) (check 301 "https://git.sr.ht/~other/grammar")
          (is = 1 status)
          (true (search "is now ~other/grammar (renamed" out) "~a" out))
        ;; no answer, or a server failing, is not a repository gone
        (multiple-value-bind (status out) (check "000" "")
          (is = 1 status)
          (true (search "git.sr.ht did not answer" out) "~a" out)
          (false (search "is gone" out) "~a" out))
        (multiple-value-bind (status out) (check 503 "")
          (is = 1 status)
          (false (search "is gone" out) "~a" out))
        (multiple-value-bind (status out) (check 404 "")
          (is = 1 status)
          (true (search "is gone" out) "~a" out))))))

(define-test (tools grammar-source-check-tells-no-answer-from-gone)
  ;; a host's API that does not answer (no network, a limit reached, the host failing) stops the check as a
  ;; repository whose keeper cannot be told; only a host that says it has no such repository has it gone
  (with-test-directory (directory)
    (let* ((repo (uiop:native-namestring (merge-pathnames "repo/" directory)))
           (tools (merge-pathnames "tools/" directory))
           (bin (merge-pathnames "bin/" directory))
           (url "https://codeberg.org/owner/grammar")
           (commit (string-trim '(#\Newline)
                                (bash-output (format nil "set -e
git init -q '~a'; cd '~:*~a'
git -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one; git rev-parse HEAD" repo)))))
      (ensure-directories-exist tools)
      (dolist (script '("check-grammar-sources.sh" "grammar-build.sh" "fetch.sh"))
        (uiop:copy-file (tools-script script) (merge-pathnames script tools)))
      (write-test-file directory "syntax/grammars.tsv" (format nil "g	~a	~a	MIT~%" url commit))
      (flet ((check (body code)
               ;; curl gives BODY, failing as curl -f does when there is none, and CODE for what -w asks
               (write-test-file bin "curl" (format nil "#!/bin/bash
for word; do [ \"$word\" = -w ] && { printf '~a'; exit 0; }; done
[ -n '~a' ] || exit 22
printf '%s' '~:*~a'~%" code body))
               (bash-output "chmod +x \"$1\"" (uiop:native-namestring (merge-pathnames "curl" bin)))
               (multiple-value-bind (out error status)
                   (uiop:run-program (list "env" (format nil "PATH=~a:~a" (uiop:native-namestring bin)
                                                         (uiop:getenv "PATH"))
                                           "GIT_CONFIG_COUNT=1" "GIT_ALLOW_PROTOCOL=file"
                                           (format nil "GIT_CONFIG_KEY_0=url.file://~a.insteadOf" repo)
                                           (format nil "GIT_CONFIG_VALUE_0=~a" url)
                                           "bash" (uiop:native-namestring
                                                   (merge-pathnames "check-grammar-sources.sh" tools)))
                                     :output :string :error-output nil :ignore-error-status t)
                 (declare (ignore error))
                 (values status out))))
        (multiple-value-bind (status out) (check "{\"full_name\":\"owner/grammar\",\"archived\":false}" 200)
          (is = 0 status "~a" out))
        (multiple-value-bind (status out) (check "" "000")
          (is = 1 status)
          (true (search "Codeberg did not answer" out) "~a" out)
          (false (search "is gone" out) "~a" out))
        (multiple-value-bind (status out) (check "" 404)
          (is = 1 status)
          (true (search "is gone" out) "~a" out))))))

(define-test (tools archived-grammars-left-out)
  ;; a grammar whose repository is archived, with no source kept up in its
  ;; place, is left out; the mode of its files stays, with no language
  (let ((rows (manifest-rows)))
    (loop for (grammar mode) in '(("rust-format-args" nil) ("djot" tuatara.defaults::djot-mode)
                                  ("cpon" tuatara.defaults::cpon-mode) ("move" tuatara.defaults::move-mode)
                                  ("jinja" tuatara.defaults::jinja2-mode)
                                  ("cylc" tuatara.defaults::cylc-mode))
          do (false (find grammar rows :key #'first :test #'string=) "~a is left out" grammar)
             (false (find grammar
                          tuatara.defaults::*languages*
                          :key #'tuatara.defaults::language-grammar
                          :test #'string=))
             (when mode
               (true (tuatara.modes:find-mode mode) "~(~a~) stays" mode)
               (false (tuatara.defaults::mode-language (make-instance mode)))))))

(define-test (tools grammar-js-cannot-reach-git)
  ;; the program generating a parser runs a grammar's grammar.js: whatever it
  ;; writes to a .git (a file monitor, a hook git would run later) never
  ;; reaches the checkout's, and only the parser comes back
  (with-test-directory (directory)
    (let* ((repo (uiop:native-namestring (merge-pathnames "g/" directory)))
           (cli (uiop:native-namestring (merge-pathnames "fake-tree-sitter" directory))))
      (write-test-file directory "fake-tree-sitter"
                       (format nil "#!/bin/bash~%mkdir -p .git src~%printf '[core]\\n\\tfsmonitor = touch /tmp/never\\n' >> .git/config~%echo 'int parser;' > src/parser.c~%"))
      (sb-posix:chmod cli #o755)
      (let ((out (grammar-build-output
                  (format nil "set -e
git init -q '~a'; cd '~:*~a'; echo 'module.exports = {}' > grammar.js; mkdir -p src
before=$(sha256sum .git/config)
generate_parser '~:*~a' '~a'
[ \"$before\" = \"$(sha256sum .git/config)\" ] && echo git-untouched
grep -q 'int parser' src/parser.c && echo parser-back" repo cli)
                  directory)))
        (true (search "git-untouched" out) "~a" out)
        (true (search "parser-back" out) "~a" out)))))

(define-test (tools grammar-hashes-recorded-only-as-named)
  ;; recording what grammars compile asks which: none named records nothing,
  ;; and a name not in the manifest stops it before anything is written
  (flet ((record (&rest arguments)
           (multiple-value-bind (out error status)
               (uiop:run-program (list* "bash" (tools-script "grammars.sh") "--record" arguments)
                                 :output :string :error-output :string :ignore-error-status t)
             (declare (ignore out))
             (values status error))))
    (multiple-value-bind (status error) (record)
      (is = 2 status)
      (true (search "--all" error)))
    (multiple-value-bind (status error) (record "rust" "no-such-grammar")
      (is = 2 status)
      (true (search "no grammar called no-such-grammar" error)))))

(define-test (tools fuzzed-grammars-shut-in)
  ;; what fuzzing runs of a grammar's code reads its sources and writes only
  ;; its scratch directory, with no environment of the caller's
  (with-test-directory (directory)
    (let ((out (grammar-build-output
                (format nil "mkdir -p '~a/sources' '~:*~a/scratch'
SECRET=caller run_shut_in '~:*~a/sources' '~:*~a/scratch' bash -c 'touch ../sources/x 2>/dev/null && echo wrote-sources
touch y && echo wrote-scratch; echo \"secret=${SECRET:-none}\"'"
                        (string-right-trim "/" (uiop:native-namestring directory)))
                directory)))
      (false (search "wrote-sources" out) "~a" out)
      (true (search "wrote-scratch" out) "~a" out)
      (true (search "secret=none" out) "~a" out))))

(define-test (tools generated-parser-taken-through-no-link)
  ;; what generating a parser leaves in the copy is taken back only as plain
  ;; files within it: a link the program made, to a directory or a file of the
  ;; host, brings nothing back
  (with-test-directory (directory)
    (let* ((repo (uiop:native-namestring (merge-pathnames "g/" directory)))
           (host (uiop:native-namestring (merge-pathnames "host/" directory)))
           (cli (uiop:native-namestring (merge-pathnames "fake-tree-sitter" directory))))
      (write-test-file directory "host/parser.c" "int host_secret;")
      (write-test-file directory "fake-tree-sitter"
                       (format nil "#!/bin/bash~%rm -rf src~%ln -s '~a' src~%" (string-right-trim "/" host)))
      (sb-posix:chmod cli #o755)
      (let ((out (grammar-build-output
                  (format nil "git init -q '~a'; cd '~:*~a'; mkdir -p src
( generate_parser '~:*~a' '~a' ) 2>/dev/null
grep -qs host_secret src/parser.c && echo took-host || echo took-nothing" repo cli)
                  directory)))
        (true (search "took-nothing" out) "~a" out)))))

(define-test (tools generated-parser-removes-nothing-through-a-link)
  ;; a checkout whose src is a link elsewhere: generating its parser removes nothing there, and stops
  (with-test-directory (directory)
    (let ((repo (uiop:native-namestring (merge-pathnames "g/" directory)))
          (elsewhere (write-test-file directory "elsewhere/parser.c" "int kept;")))
      (let ((out (grammar-build-output
                  (format nil "mkdir -p '~a'; ln -s '~a' '~asrc'
( generate_parser '~a' /bin/false ) && echo generated || echo stopped"
                          repo (string-right-trim "/" (uiop:native-namestring (merge-pathnames "elsewhere/" directory)))
                          repo repo)
                  directory)))
        (true (probe-file elsewhere) "~a" out)
        (true (search "stopped" out) "~a" out)))))

(define-test (tools bundled-libraries-recorded)
  ;; each library copied with its package, version and hash and the package's
  ;; copyright file; dpkg knows a file under /lib where its real path is under
  ;; /usr/lib; a library of no package, or a package without a copyright file,
  ;; stops it
  (with-test-directory (directory)
    (flet ((script (name text)
             (sb-posix:chmod (uiop:native-namestring (write-test-file directory name text)) #o755)))
      (script "bin/dpkg"
              (format nil "#!/bin/sh~%for file in \"$@\"; do [ \"$file\" = /lib/libfoo.so.1.0 ] && echo \"libfoo1:amd64: $file\" && exit 0; done~%exit 1~%"))
      (script "bin/dpkg-query" (format nil "#!/bin/sh~%printf 1.2-3~%"))
      (write-test-file directory "usr/lib/libfoo.so.1.0" "foo")
      (write-test-file directory "usr/lib/libbar.so.2" "bar")
      (write-test-file directory "docs/libfoo1/copyright" "License: LGPL-2.1+")
      (uiop:run-program (list "ln" "-s" "libfoo.so.1.0"
                              (uiop:native-namestring (merge-pathnames "usr/lib/libfoo.so.1" directory))))
      (flet ((run (library)
               (multiple-value-bind (out error status)
                   (uiop:run-program
                    (list "bash"
                          (tools-script "bundle-libraries.sh")
                          (uiop:native-namestring (merge-pathnames "out/" directory))
                          (uiop:native-namestring (merge-pathnames library directory)))
                    :output :string :error-output :string :ignore-error-status t
                    :environment (list (format nil "PATH=~a:/usr/bin:/bin"
                                               (uiop:native-namestring (merge-pathnames "bin/" directory)))
                                       (format nil "DOC_DIR=~a"
                                               (uiop:native-namestring (merge-pathnames "docs/" directory)))
                                       (format nil "USR_ROOT=~a" (string-right-trim "/" (uiop:native-namestring (merge-pathnames "usr/" directory))))))
                 (declare (ignore out))
                 (values status error))))
        (is = 0 (run "usr/lib/libfoo.so.1"))
        (is equal (list (format nil "libfoo.so.1~Alibfoo1~A1.2-3" #\Tab #\Tab))
            (mapcar (lambda (line) (subseq line 0 (position #\Tab line :from-end t)))
                    (uiop:read-file-lines (merge-pathnames "out/lib.tsv" directory))))
        (is = 64 (length (subseq (first (uiop:read-file-lines (merge-pathnames "out/lib.tsv" directory)))
                                 (1+
                                  (position #\Tab
                                            (first (uiop:read-file-lines (merge-pathnames "out/lib.tsv" directory)))
                                            :from-end t)))))
        (true (probe-file (merge-pathnames "out/copyright/libfoo1.copyright" directory)))
        (true (probe-file (merge-pathnames "out/lib/libfoo.so.1" directory)))
        (multiple-value-bind (status error) (run "usr/lib/libbar.so.2")
          (isnt = 0 status)
          (true (search "belongs to no package" error)))
        (delete-file (merge-pathnames "docs/libfoo1/copyright" directory))
        (multiple-value-bind (status error) (run "usr/lib/libfoo.so.1")
          (isnt = 0 status)
          (true (search "has no copyright file" error)))))))

(define-test (tools library-sources-fetched)
  ;; one source package for the libraries of each package, at the version
  ;; bundled, its files checked against its .dsc, a directory no longer wanted
  ;; removed; a version not the one bundled, or a file that is not the one the
  ;; .dsc names, stops it
  (with-test-directory (directory)
    (flet ((script (name text)
             (sb-posix:chmod (uiop:native-namestring (write-test-file directory name text)) #o755))
           (row (&rest fields) (format nil "~{~a~}~%" (rest (loop for field in fields collect #\Tab collect field)))))
      (script "bin/dpkg-query" (format nil "#!/bin/sh~%printf '1.2-3\\tfoo\\t1:1.0-1'~%"))
      (script "bin/apt-get"
              (format nil "#!/bin/sh
case \"$*\" in *\" foo=1:1.0-1\"*) ;; *) exit 1 ;; esac
printf orig > foo_1.0.orig.tar.xz
sum=$(printf orig | sha256sum | cut -c1-64)
printf 'Source: foo\\nChecksums-Sha256:\\n %s 4 foo_1.0.orig.tar.xz\\nFiles:\\n x 4 foo_1.0.orig.tar.xz\\n' \"$sum\" > foo_1.0-1.dsc
[ -z \"$TAMPER\" ] || printf other > foo_1.0.orig.tar.xz~%"))
      (write-test-file directory "docs/libfoo1/copyright"
                       (format nil "Format: x~%License: MIT~%~%License: LGPL-2.1+~%"))
      (write-test-file directory "lib.tsv" (concatenate 'string (row "libfoo.so.1" "libfoo1" "1.2-3" "a")
                                                        (row "libfoo-extra.so.1" "libfoo1" "1.2-3" "b")))
      (write-test-file directory "out/gone/gone_1.dsc" "")
      (write-test-file directory "out/foo/foo_0.9.orig.tar.xz" "old")
      (flet ((run (&rest environment)
               (multiple-value-bind (out error status)
                   (uiop:run-program
                    (list "bash"
                          (tools-script "library-sources.sh")
                          (uiop:native-namestring (merge-pathnames "out/" directory))
                          (uiop:native-namestring (merge-pathnames "lib.tsv" directory)))
                    :output :string :error-output :string :ignore-error-status t
                    :environment (list* (format nil "PATH=~a:/usr/bin:/bin"
                                                (uiop:native-namestring (merge-pathnames "bin/" directory)))
                                        (format nil "DOC_DIR=~a"
                                                (uiop:native-namestring (merge-pathnames "docs/" directory)))
                                        environment))
                 (declare (ignore out))
                 (values status error))))
        (is = 0 (run))
        (is equal '("foo_1.0-1.dsc" "foo_1.0.orig.tar.xz")
            (sort (mapcar #'file-namestring (directory (merge-pathnames "out/foo/*.*" directory))) #'string<))
        (false (probe-file (merge-pathnames "out/gone/" directory)))
        (let ((readme (uiop:read-file-string (merge-pathnames "out/README" directory))))
          (true (search (row "libfoo.so.1" "libfoo1" "foo" "1:1.0-1" "LGPL-2.1+, MIT") readme))
          (true (search (row "libfoo-extra.so.1" "libfoo1" "foo" "1:1.0-1" "LGPL-2.1+, MIT") readme)))
        (multiple-value-bind (status error) (run "TAMPER=1")
          (isnt = 0 status)
          (true (search "differs from its .dsc" error)))
        (write-test-file directory "lib.tsv" (row "libfoo.so.1" "libfoo1" "1.2-4" "a"))
        (multiple-value-bind (status error) (run)
          (isnt = 0 status)
          (true (search "not 1.2-4 as bundled" error)))))))

(define-test (tools library-sources-released)
  ;; the AppImage's library sources are a release file: named in its manifest,
  ;; attached to the draft and in SHA256SUMS
  (let ((appimage (uiop:read-file-string (tools-script "appimage.sh")))
        (workflow (uiop:read-file-string (asdf:system-relative-pathname :tuatara ".github/workflows/release.yml"))))
    (true (search "library_sources=\"$root/build/release/$name.library-sources.tar.zst\"" appimage))
    (true (search "# Their sources, at exactly these versions: $(basename \"$library_sources\")" appimage))
    ;; the AppImage with its manifest and the sources of its libraries; no legacy one
    (true (search "name=Tuatara-$PROCESSOR.AppImage" workflow))
    (true (search "cp build/$name build/$name.libraries.txt build/release/$name.library-sources.tar.zst dist/"
                  workflow))
    (false (search "legacy" workflow))
    (false (search "legacy" appimage))
    ;; every call of tools/appimage.sh in the workflow is one it takes: it takes no argument
    (true (search "run: tools/appimage.sh" workflow))
    (false (cl-ppcre:scan "tools/appimage\\.sh [^\\s#]" workflow))))

(define-test (tools install-desktop-takes-no-style)
  ;; --dark and --light went with the legacy AppImage: install-desktop.sh refuses an argument after FILE
  (with-test-directory (directory)
    (let ((file (uiop:native-namestring (write-test-file directory "Tuatara.AppImage" "not one"))))
      (flet ((install (argument)
               (uiop:run-program (list "bash" (tools-script "install-desktop.sh") "--appimage" file argument)
                                 :output nil :error-output :string :ignore-error-status t
                                 :environment (list (format nil "HOME=~a" (uiop:native-namestring directory))
                                                    "PATH=/usr/bin:/bin"))))
        (true (search "--dark is not an option" (nth-value 1 (install "--dark"))))
        ;; the word named is the one that does not fit, not the last of the line
        (flet ((refused (&rest arguments)
                 (nth-value 1 (uiop:run-program (list* "bash" (tools-script "install-desktop.sh") arguments)
                                                :output nil :error-output :string :ignore-error-status t
                                                :environment (list (format nil "HOME=~a"
                                                                           (uiop:native-namestring directory))
                                                                   "PATH=/usr/bin:/bin")))))
          (true (search "extra is not an option" (refused "--remove" "extra" "last")))
          (true (search "--frob is not an option" (refused "--frob" "x"))))))))

(define-test (tools bundled-libraries-each-once)
  ;; the libraries the AppImage bundles are listed once each, a root library
  ;; the others need too (libzstd) among them; a file name given twice stops
  ;; tools/bundle-libraries.sh
  (true (search "for path in $(printf \"%s\\n\" $roots $(ldd $roots | grep \"=> /\" | sed \"s/.*=> //; s/ (.*//\") | sort -u); do"
                (uiop:read-file-string (tools-script "appimage.sh"))))
  (with-test-directory (directory)
    (sb-posix:chmod (uiop:native-namestring (write-test-file directory "bin/dpkg"
                                                             (format nil "#!/bin/sh~%echo \"libfoo1:amd64: $1\"~%")))
                    #o755)
    (sb-posix:chmod (uiop:native-namestring (write-test-file directory "bin/dpkg-query"
                                                             (format nil "#!/bin/sh~%printf 1~%")))
                    #o755)
    (write-test-file directory "docs/libfoo1/copyright" "License: MIT")
    (let ((library (uiop:native-namestring (write-test-file directory "usr/lib/libfoo.so.1" "foo"))))
      (multiple-value-bind (out error status)
          (uiop:run-program
           (list "bash" (tools-script "bundle-libraries.sh") (uiop:native-namestring (merge-pathnames "out/" directory))
                 library library)
           :output :string :error-output :string :ignore-error-status t
           :environment (list (format nil "PATH=~a:/usr/bin:/bin"
                                      (uiop:native-namestring (merge-pathnames "bin/" directory)))
                              (format nil "DOC_DIR=~a" (uiop:native-namestring (merge-pathnames "docs/" directory)))))
        (declare (ignore out))
        (isnt = 0 status)
        (true (search "libfoo.so.1 is given twice" error))))))

(define-test (tools possible-copies-ranks-by-words-and-names)
  ;; a fixture index and a branch adding two definitions: one with the words and the name of an
  ;; entry from another file, one like nothing; the definition itself is left out, a near-match in its own file is
  ;; listed
  (with-test-directory (directory)
    (flet ((path (name) (uiop:native-namestring (merge-pathnames name directory)))
           (git (&rest arguments)
             (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory) "-c" "user.name=T"
                                      "-c" "user.email=t@example.org" "-c" "commit.gpgsign=false" arguments)
                               :output :string :error-output :output)))
      (ensure-directories-exist (merge-pathnames "tools/" directory))
      (ensure-directories-exist (merge-pathnames "test/api/" directory))
      (ensure-directories-exist (merge-pathnames "lisp/" directory))
      (dolist (name '("possible-copies.sh" "possible-copies.py" "meaning.py" "lisp_text.py" "repositories.py"))
        (uiop:copy-file (tools-script name) (path (format nil "tools/~a" name))))
      (with-open-file (out (path "test/api/reuse-index.txt") :direction :output)
        (format out "~{~a~%~}"
                '(";; The reuse index"
                  "tuatara:read-bank-statement  function  Read the bank statement from a file and return its lines.  lisp/bank.lisp"
                  "tuatara:parse-bank-statement  function  Read the bank statement the same way.  lisp/new.lisp"
                  "tuatara:load-bank-statement  function  Read the bank statement in FILE and give its lines.  lisp/new.lisp"
                  "tuatara:draw-the-moon  function  Paint the night sky.  lisp/sky.lisp"
                  "tuatara:other-one  function  Something else entirely about cheese.  lisp/cheese.lisp"
                  "tuatara:another  function  Further things about rivers.  lisp/rivers.lisp"
                  "tuatara:tea  function  Brew a pot of tea.  lisp/tea.lisp"
                  "tuatara:lamp  function  Switch the lamp on.  lisp/lamp.lisp"
                  "tuatara:door  function  Lock the front door.  lisp/door.lisp"
                  "tuatara:kite  function  Fly a kite in wind.  lisp/kite.lisp")))
      (git "init" "-q")
      (git "add" "-A")
      (git "commit" "-q" "-m" "base")
      (with-open-file (out (path "lisp/new.lisp") :direction :output)
        (format out "(defun load-bank-statement (file)~%  \"Read the bank statement in FILE and give its lines.\"~%  file)~%~%~
                     (defun zzz-quux (x)~%  \"Frobnicate the widgets.\"~%  x)~%"))
      (git "add" "-A")
      (git "commit" "-q" "-m" "branch")
      (let ((out (uiop:run-program (list "bash" (path "tools/possible-copies.sh") "HEAD~1" "HEAD")
                                   :output :string)))
        (true (search "lisp/new.lisp  load-bank-statement" out))
        (true (search "read-bank-statement  lisp/bank.lisp" out))
        (true (search "parse-bank-statement  lisp/new.lisp" out))
        (false (search "  load-bank-statement  lisp/new.lisp" out))
        (false (search "draw-the-moon" out))
        (false (search "zzz-quux" out))))))

(define-test (tools possible-copies-reads-tracked-files-only)
  ;; the whole-tree reports read the files git keeps: a file of the tree it does not keep (notes, a scratch copy)
  ;; is not looked at
  (with-test-directory (directory)
    (write-test-file directory "r/lisp/a.lisp"
                     (format nil "(in-package #:one)~%(defun tracked-one (x)~%  \"Do it.\"~%  (other-one x))~%~
                                  (defun applied (x &rest more)~%  \"Do it.\"~%  (apply #'other-one x more))~%"))
    (write-test-file directory "r/test/api/reuse-index.txt" "")
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory))))
      (uiop:run-program (list "bash" "-c" "cd \"$1\" && git init -q && git add . &&
                                           git -c user.name=t -c user.email=t@example.invalid commit -q -m x"
                              "_" r))
      (write-test-file directory "r/lisp/b.lisp"
                       (format nil "(in-package #:one)~%(defun untracked-one (y)~%  \"Do it.\"~%  (other-two y))~%"))
      (let ((out (uiop:run-program (list "python3" "-I" (tools-script "possible-copies.py") "--pass-through")
                                   :directory r :output :string)))
        (true (search "tracked-one  lisp/a.lisp" out) "~a" out)
        (true (search "applied  lisp/a.lisp" out) "~a" out)
        (false (search "untracked-one" out) "~a" out)))))

(define-test (tools possible-copies-pass-through-internal-names-apart)
  ;; a pass-through the reuse index marks (internal) is counted with the others, not taken for an interface kept;
  ;; one the API exports as well is
  (with-test-directory (directory)
    (write-test-file directory "r/lisp/a.lisp"
                     (format nil "(in-package #:one)~%~{(defun ~a (x)~%  \"Do it.\"~%  (call-~:*~a x))~%~}"
                             '("inner-one" "outer-one" "both-one")))
    (write-test-file directory "r/test/api/reuse-index.txt"
                     (format nil "one:inner-one (internal)  function  Do it.  lisp/a.lisp~%~
                                  one:outer-one  function  Do it.  lisp/a.lisp~%~
                                  api:both-one  function  Do it.  lisp/a.lisp~%~
                                  one:both-one (internal)  function  Do it.  lisp/a.lisp~%"))
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory))))
      (uiop:run-program (list "bash" "-c" "cd \"$1\" && git init -q && git add . &&
                                           git -c user.name=t -c user.email=t@example.invalid commit -q -m x"
                              "_" r))
      (let* ((out (uiop:run-program (list "python3" "-I" (tools-script "possible-copies.py") "--pass-through")
                                    :directory r :output :string))
             (kept (search "more are exported" out)))
        (true (search "1 functions that only call" out) "~a" out)
        (true (< (search "inner-one" out) kept) "~a" out)
        (true (< kept (search "outer-one" out)) "~a" out)
        (true (< kept (search "both-one" out)) "~a" out)))))

(define-test (tools possible-copies-finds-short-alike-bodies)
  ;; two short functions alike but for one call are a pair in --bodies, though each body is under the length long
  ;; bodies are compared at; a short body is never paired with a long one
  (with-test-directory (directory)
    (write-test-file directory "r/lisp/a.lisp"
                     (format nil "(in-package #:one)~%(defun until-shown ()~%  \"When.\"~%  ~
                                  (+ (get-internal-real-time) (ceiling (* *wait* internal-time-units-per-second))))~%"))
    (write-test-file directory "r/lisp/b.lisp"
                     (format nil "(in-package #:one)~%(defun deadline-after (seconds)~%  \"When.\"~%  ~
                                  (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second))))~%"))
    (write-test-file directory "r/test/api/reuse-index.txt" "")
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory))))
      (uiop:run-program (list "bash" "-c" "cd \"$1\" && git init -q && git add . &&
                                           git -c user.name=t -c user.email=t@example.invalid commit -q -m x"
                              "_" r))
      (let ((out (uiop:run-program (list "python3" "-I" (tools-script "possible-copies.py") "--bodies"
                                         "--threshold" "30")
                                   :directory r :output :string)))
        (true (search "until-shown" out) "~a" out)
        (true (search "deadline-after" out) "~a" out)))))

(define-test (tools benchmark-counts-a-one-octet-needle-once)
  ;; the benchmark counts what a file holds chunk by chunk; a needle of one octet at the start of the first chunk is
  ;; counted once, not again with the next chunk
  (with-test-directory (directory)
    (let ((file (uiop:native-namestring (merge-pathnames "needle" directory))))
      (is string= "1"
          (string-trim '(#\Newline)
                       (uiop:run-program
                        (list "python3" "-I" "-c"
                              "import importlib.util, sys
spec = importlib.util.spec_from_file_location('harness', sys.argv[1])
harness = importlib.util.module_from_spec(spec)
spec.loader.exec_module(harness)
with open(sys.argv[2], 'wb') as f:
    f.write(b'a' + b'x' * (1 << 24))
print(harness.count_text(sys.argv[2], b'a'))"
                              (tools-script "benchmark/harness.py") file)
                        :output :string))))))

(define-test (tools fetched-git-takes-https-only)
  ;; git run on what is fetched for a build takes a repository over HTTPS alone: one named by a path or file://
  ;; is refused, which plain git would take
  (with-test-directory (directory)
    (let ((repository (uiop:native-namestring (merge-pathnames "repository/" directory))))
      (uiop:run-program (list "git" "init" "-q" repository))
      (flet ((listed (how)
               (nth-value 2 (uiop:run-program
                             (list "bash" "-c" (format nil ". \"$1\" && ~a ls-remote \"file://$2\" >/dev/null 2>&1" how)
                                   "_" (tools-script "fetch.sh") repository)
                             :ignore-error-status t))))
        (is = 0 (listed "git"))
        (false (eql 0 (listed "https_git")))))
    (dolist (script '("grammar-build.sh" "terminal-library.sh" "check-grammar-sources.sh"))
      (false (search " git -C \"$sources\" fetch" (tools-text script)) script)
      (false (search "grammar_git" (tools-text script)) script))))

(define-test (tools github-asked-one-way)
  ;; the scripts that ask GitHub or fetch a page over HTTPS share fetch.sh's helpers, none of their own
  (true (search "github_api() {" (tools-text "fetch.sh")))
  (true (search "https_get() {" (tools-text "fetch.sh")))
  (dolist (script '("check-updates.sh" "check-grammar-sources.sh"))
    (let ((text (tools-text script)))
      (false (search "github_api() {" text) script)
      (false (search "github() {" text) script)
      (false (search "https_get() {" text) script)
      (false (search "curl -fsS" text) script))))

(define-test (tools release-packs-ghostty-at-its-pin)
  ;; Ghostty's sources go with a release only at the commit library.pin names and unchanged, and an SBCL newer
  ;; than the one a release was built with makes it again
  (let* ((release (tools-text "release.sh"))
         (archive (search "archive --prefix=tuatara-sources/ghostty/" release)))
    (true archive)
    (true (< (search "lisp/terminal/library.pin" release) archive))
    (true (< (search "https_git -C build/terminal-sources status --porcelain" release) archive))
    (true (< (search "wanted=" release) (search "stamp_of tools/release.sh" release)
             (search "[ \"$(cat \"$stamp\")\" = \"$wanted\" ]" release)))))

(define-test (tools bidi-conformance-fails-on-a-failed-case)
  ;; the conformance run ends with status 1 when a case fails, so that a script or a check that runs it stops
  (true (search "(sb-ext:exit :code (if (tuatara.bidi-conformance:run-bidi-conformance"
                (tools-text "bidi-conformance.sh"))))

(define-test (tools bidi-conformance-tool-runs-a-case)
  ;; the conformance tool loads beside the tests and works a case out: an Arabic letter between two Latin ones
  (load (tools-script "bidi-conformance.lisp"))
  (multiple-value-bind (levels order level)
      (funcall (find-symbol "CONFORMANCE-LINE-RESULT" "TUATARA.BIDI-CONFORMANCE") (vector :l :al :l) nil nil)
    (is equal '(0 1 0) levels)
    (is equal '(0 1 2) order)
    (is = 0 level))
  ;; files that hold no case have not passed, whatever the brackets' did
  (let ((brackets (find-symbol "RUN-BIDI-BRACKETS" "TUATARA.BIDI-CONFORMANCE")))
    (with-test-directory (directory)
      (dolist (name '("BidiTest.txt" "BidiCharacterTest.txt")) (write-test-file directory name ""))
      (sb-int:encapsulate brackets 'agreed (lambda (function path) (declare (ignore function path)) (values 1 1)))
      (unwind-protect
           (false (let ((*standard-output* (make-broadcast-stream)))
                    (funcall (find-symbol "RUN-BIDI-CONFORMANCE" "TUATARA.BIDI-CONFORMANCE") directory)))
        (sb-int:unencapsulate brackets 'agreed)))))

(define-test (tools line-check-reads-tuatara-c-in-syntax)
  ;; Tuatara's own C under syntax/ is held to the column, the grammars' queries beside it are not
  (with-test-directory (directory)
    (let ((long (make-string 130 :initial-element #\x)))
      (write-test-file directory "r/syntax/syntax.c" (format nil "/* ~a */~%" long))
      (write-test-file directory "r/syntax/rules/lisp.scm" (format nil "; ~a~%" long))
      (write-test-file directory "r/syntax/patches/lisp.patch" (format nil "~a~%" long)))
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory))))
      (uiop:run-program (list "bash" "-c" "cd \"$1\" && git init -q && git add . &&
                                           git -c user.name=t -c user.email=t@example.invalid commit -q -m x"
                              "_" r))
      (let ((out (run-python-tool "line-check.py" r)))
        (true (search "r/syntax/syntax.c:1: 136" out) "~a" out)
        (false (search "rules" out) "~a" out)
        (true (search "1 lines past the column" out) "~a" out)))))

(define-test (tools possible-copies-alike-meaning-without-the-model)
  ;; with no model file the mode says so in one line and ends well, so a report can leave its section out
  (with-test-directory (directory)
    (let ((out (uiop:run-program
                (list "env" (format nil "TUATARA_AI_MODEL=~a"
                                    (uiop:native-namestring (merge-pathnames "none.gguf" directory)))
                      "bash" (uiop:native-namestring (tools-script "possible-copies.sh")) "--alike-meaning")
                :output :string)))
      (is = 1 (count #\Newline out))
      (true (eql 0 (search "no meaning model" out))))))

(define-test (tools generated-parser-not-written-through-a-link)
  ;; a grammar repository that commits src as a link to a directory outside it gets nothing written there
  ;; by the parser taken back from the copy
  (with-test-directory (directory)
    (let* ((repo (uiop:native-namestring (merge-pathnames "g/" directory)))
           (host (uiop:native-namestring (merge-pathnames "host/" directory)))
           (cli (uiop:native-namestring (merge-pathnames "fake-tree-sitter" directory))))
      (ensure-directories-exist (merge-pathnames "host/" directory))
      (write-test-file directory "fake-tree-sitter"
                       (format nil "#!/bin/bash~%rm -rf src~%mkdir src~%echo 'int made;' > src/parser.c~%"))
      (sb-posix:chmod cli #o755)
      (let ((out (grammar-build-output
                  (format nil "mkdir -p '~a'; cd '~a'; ln -s '~a' src
( generate_parser '~a' '~a' ) 2>/dev/null; echo \"exit $?\"
[ -e '~a/parser.c' ] && echo wrote-outside || echo wrote-nothing-outside"
                          repo repo (string-right-trim "/" host) repo cli (string-right-trim "/" host))
                  directory)))
        (true (search "wrote-nothing-outside" out) "~a" out)))))

(define-test (tools downloads-checked-before-they-are-kept)
  ;; a file there with the hash is not fetched again, one that cannot be got or is not the one expected leaves
  ;; nothing, and only https is taken
  (with-test-directory (directory)
    (let ((file (uiop:native-namestring (merge-pathnames "kept" directory)))
          (hash "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
      (write-test-file directory "kept" "abc")
      (flet ((run (url sha256)
               (multiple-value-bind (out error code)
                   (uiop:run-program (list "bash" "-c" ". \"$1\"; checked_download \"$2\" \"$3\" \"$4\"" "_"
                                           (tools-script "fetch.sh") url file sha256)
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore out))
                 (values code error))))
        (is = 0 (run "https://127.0.0.1:9/never-asked" hash))
        (multiple-value-bind (code error) (run "https://127.0.0.1:9/other" (make-string 64 :initial-element #\0))
          (is = 1 code)
          (true (search "could not be downloaded" error)))
        (multiple-value-bind (code error) (run "http://127.0.0.1:9/plain" (make-string 64 :initial-element #\0))
          (is = 1 code)
          (true (search "could not be downloaded" error)))
        (false (probe-file (concatenate 'string file ".part")))
        (is string= "abc" (uiop:read-file-string file))))))

(define-test (tools tree-sitter-program-is-the-one-checked)
  ;; the program is unpacked from the archive checked each time, one changed since put right; an archive that is not
  ;; the one expected is fetched again, and when what comes is not it either the program is left as it was
  (with-test-directory (directory)
    (let ((out (bash-output "cd \"$1\" && . \"$2\"
https_curl() { while [ $# -gt 1 ]; do [ \"$1\" = -o ] && to=\"$2\"; shift; done; echo asked; cp \"$sent\" \"$to\"; }
echo 'echo first' | gzip -n > good.gz; echo 'echo other' | gzip -n > bad.gz
sum=$(sha256sum < good.gz | cut -c1-64)
sent=good.gz; checked_cli https://example.org/cli.gz $sum ./cli && ./cli
[ \"$(cat cli.sha256)\" = $sum ] && echo stamped
echo 'echo changed' > cli; checked_cli https://example.org/cli.gz $sum ./cli && ./cli
cp bad.gz cli.gz; checked_cli https://example.org/cli.gz $sum ./cli && ./cli
cp bad.gz cli.gz; sent=bad.gz; checked_cli https://example.org/cli.gz $sum ./cli 2>/dev/null || echo refused
./cli; ls cli.gz.part cli.new 2>/dev/null || echo nothing left"
                            (uiop:native-namestring directory) (tools-script "grammar-build.sh"))))
      (is equal '("asked" "first" "stamped" "first" "asked" "first" "asked" "refused" "first" "nothing left")
          (uiop:split-string (string-right-trim '(#\Newline) out) :separator '(#\Newline))))))

(define-test (tools release-sources-named-for-this-machine)
  ;; the second file of a release, the sources, is looked through for this machine's names as the first is,
  ;; but for the archives of pinned commits, the same on every machine: a path their authors wrote (a CI
  ;; runner's home) is theirs
  (let* ((release (uiop:read-file-string (tools-script "release.sh")))
         (scan "< <(find \"$pack\" -type f ! -path \"$top/ghostty/*\" ! -path \"$top/grammars/*\" -print0)"))
    (true (search scan release))
    (true (< (search scan release) (search "tar -C \"$pack\" -cf - tuatara-sources" release)))))

(defun run-python-tool (name &rest arguments)
  "What the script NAME of tools/ prints, run with ARGUMENTS."
  (uiop:run-program (list* "python3" "-I" (tools-script name) arguments) :output :string))

(define-test (tools health-counts-packages-reaches-and-long-lines)
  ;; two colons between packages are counted where the file is in another package, not in its own, and not in
  ;; a test; the long lines of every repository given are listed
  (with-test-directory (directory)
    (write-test-file directory "r/a.lisp"
                     (format nil "(in-package #:one)~%(defun f () (two::g) (one::h) (three::i))  ; (x::y)~%~
                                  (defun long () \"~a\")~%" (make-string 130 :initial-element #\x)))
    (write-test-file directory "r/test/t.lisp" (format nil "(in-package #:one)~%(two::g)~%"))
    (write-test-file directory "q/b.lisp" (format nil "(in-package #:two)~%(defun k () (one::f))~%"))
    (loop for repo in '("r" "q")
          do (uiop:run-program (list "bash" "-c" "cd \"$1\" && git init -q && git add . && git -c user.name=t -c user.email=t@example.invalid commit -q -m x"
                                     "_" (uiop:native-namestring (merge-pathnames (format nil "~a/" repo) directory)))))
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory)))
          (q (uiop:native-namestring (merge-pathnames "q/" directory))))
      (let ((out (run-python-tool "package-reaches.py" r q)))
        (true (search "two::g" out))
        (true (search "three::i" out))
        (true (search "one::f" out))
        (false (search "one::h" out))
        (false (search "x::y" out))
        (true (search "3 references" out) "~a" out))
      (let ((out (run-python-tool "line-check.py" r q)))
        (true (search "r/a.lisp:3: 148" out) "~a" out)
        (true (search "1 lines past the column" out) "~a" out)))))

(define-test (tools health-lists-long-prompts)
  ;; a question asked at a prompt built from more than 80 columns of text with no details is listed, its prompt
  ;; written there, bound before or made by a function of the file, even through a variable; one with details, or of
  ;; short branches, is not; a format's argument counts ten columns; a prompt that formats a list or says more than
  ;; keys after its question mark is listed however short; a function taking a PROMPT asks a question, and a prompt
  ;; made in another file is measured there
  (with-test-directory (directory)
    (let ((long (make-string 70 :initial-element #\x)))
      (write-test-file directory "r/a.lisp"
                       (format nil "(in-package #:one)~%~
                                    (defun f () (yes-or-no-p* (format nil \"~a ~~a ~~
                                                                            ~a?\" 1)))~%~
                                    (defun g ()~%  (let ((prompt (concatenate 'string \"~a\" \"~a\"))) (read-string prompt)))~%~
                                    (defun question () \"Words.\" (let ((n 1)) (format nil \"~a~a ~~a\" n)))~%~
                                    (defun h () (tuatara:y-or-n-p* (question)))~%~
                                    (defun k () (read-answer-key \"~a~a\" '(#\\y) :details \"why\"))~%~
                                    (defun m () (y-or-n-p* (if a \"~a\" \"~a\")))~%~
                                    (defun w (x) \"W.\" (format nil \"~a~a ~~a\" x))~%~
                                    (defun n () (let ((words (w 1))) (yes-or-no-p* (format nil \"Run? ~~a\" words))))~%~
                                    (defun p () (ask-it (stop-words 1)))~%~
                                    (defun q (names) (y-or-n-p* (format nil \"Save ~~{~~a~~^, ~~}?\" names)))~%"
                               long long long long long long long long long long long long))
      (write-test-file directory "r/b.lisp"
                       (format nil "(in-package #:one)~%(defun ask-it (prompt) (read-string prompt))~%~
                                    (defun stop-words (job) (format nil \"Stop ~~a?~~@[ ~~a~~]\" job nil))~%")))
    (uiop:run-program (list "bash" "-c"
                            (concatenate 'string "cd \"$1\" && git init -q && git add . && "
                                         "git -c user.name=t -c user.email=t@example.invalid commit -q -m x")
                            "_" (uiop:native-namestring (merge-pathnames "r/" directory))))
    (let ((out (run-python-tool "long-prompts.py" (uiop:native-namestring (merge-pathnames "r/" directory)))))
      (true (search "r/a.lisp:2: yes-or-no-p* 153" out) "~a" out)
      (true (search "r/a.lisp:5: read-string 140" out) "~a" out)
      (true (search "r/a.lisp:7: y-or-n-p* 151" out) "~a" out)
      (false (search "read-answer-key" out) "~a" out)
      (false (search "r/a.lisp:9:" out) "~a" out)
      (true (search "r/a.lisp:11: yes-or-no-p* 166, after ?" out) "~a" out)
      (true (search "r/a.lisp:12: ask-it 27, after ? (made at r/b.lisp:3)" out) "~a" out)
      (true (search "r/a.lisp:13: y-or-n-p* 18, list" out) "~a" out)
      (false (search (format nil "~%r/b.lisp") out) "~a" out)
      (true (search "6 questions" out) "~a" out))))

(define-test (tools long-prompts-names-a-directory-git-cannot-list)
  ;; a directory that is no repository ends the check with the message and exit status 2, not a traceback
  (with-test-directory (directory)
    (write-test-file directory "r/a.lisp" (format nil "(in-package #:one)~%"))
    (multiple-value-bind (out error status)
        (uiop:run-program (list "python3" "-I" (tools-script "long-prompts.py")
                                (uiop:native-namestring (merge-pathnames "r/" directory)))
                          :output :string :error-output :string :ignore-error-status t
                          :environment (list "GIT_CEILING_DIRECTORIES=/"))
      (declare (ignore out))
      (false (search "Traceback" error) "~a" error)
      (true (= 2 status) "~a" status))))

(define-test (tools health-lists-prompts-with-lists-and-explanations)
  ;; a list question inside a format prompt, and a prompt that explains before its question mark, are listed
  (with-test-directory (directory)
    (write-test-file directory "r/a.lisp"
                     (format nil "(in-package #:one)~%~
                                  (defun f (items) (read-several ~
                                    (format nil \"Take off ~~a: \" (list-question nil \"message\" items))))~%~
                                  (defun g (n) (yes-or-no-p* ~
                                    (format nil \"Paste ~~d lines; the program runs each; go on?\" n)))~%~
                                  (defun h () (yes-or-no-p* \"Delete the file?\"))~%"))
    (uiop:run-program (list "bash" "-c"
                            (concatenate 'string "cd \"$1\" && git init -q && git add . && "
                                         "git -c user.name=t -c user.email=t@example.invalid commit -q -m x")
                            "_" (uiop:native-namestring (merge-pathnames "r/" directory))))
    (let ((out (run-python-tool "long-prompts.py" (uiop:native-namestring (merge-pathnames "r/" directory)))))
      (true (search "r/a.lisp:2: read-several 21, list" out) "~a" out)
      (true (search "r/a.lisp:3: yes-or-no-p* 53, before ?" out) "~a" out)
      (false (search "r/a.lisp:4:" out) "~a" out))))

(defun tools-text (name)
  "The text of the file NAME in this repository's tools/."
  (uiop:read-file-string (tools-script name)))

(define-test (tools sanitized-grammar-compile)
  ;; fuzzing compiles a grammar as the build does but for the sanitizers, assertions kept, and links a C++ scanner
  ;; with them too
  (with-test-directory (directory)
    (let ((src (uiop:native-namestring (merge-pathnames "src/" directory))))
      (write-test-file directory "src/parser.c" "")
      (write-test-file directory "src/scanner.cc" "")
      (let ((lines (uiop:split-string
                    (string-right-trim '(#\Newline)
                                       (bash-output (format nil ". '~a'
cc() { printf 'cc'; printf ' [%s]' \"$@\"; echo; }
c++() { printf 'c++'; printf ' [%s]' \"$@\"; echo; }
compile_grammar \"$1\" /tmp/made-up/g.so --sanitize" (tools-script "grammar-build.sh")) src))
                    :separator '(#\Newline))))
        (is = 3 (length lines))
        (true (search "[-fsanitize=address,undefined]" (first lines)))
        (true (search "safe-ctype.h]" (first lines)))
        (true (search "[-fsanitize=address,undefined] [/tmp/made-up/g.so.parser.o]" (third lines)))
        (false (search "NDEBUG" (format nil "~{~a~}" lines)))
        (false (search "[-O2]" (format nil "~{~a~}" lines)))))))

(define-test (tools helper-compiled-one-way)
  ;; the program that runs the grammars is compiled from one function, by the build and by the fuzzer
  (let ((build (tools-text "grammar-build.sh")))
    (true (search "compile_helper() {" build))
    (true (search "compile_helper \"$root\"" (tools-text "grammars-inside.sh")))
    (true (search "compile_helper \"$root\"" (tools-text "fuzz-helper-inside.sh")))
    (false (search "-rdynamic" (tools-text "grammars-inside.sh")))
    (false (search "-rdynamic" (tools-text "fuzz-helper-inside.sh")))
    (true (search "run_shut_in \"$cli\" \"$copy\"" build))))

(define-test (tools grammar-manifest-read-once)
  ;; the manifest's rows and a grammar's directory come from one place, comments and blank lines left out
  (with-test-directory (directory)
    (let ((tools (merge-pathnames "tools/" directory)))
      (uiop:copy-file (tools-script "grammar-build.sh") (merge-pathnames "grammar-build.sh" (ensure-directories-exist tools)))
      (write-test-file directory "syntax/grammars.tsv"
                       (format nil "# comment~%a	https://x/a	1	MIT~%~%b	https://x/b	2	MIT	sub/dir~%  ~%"))
      (is string= (format nil "a	https://x/a	1	MIT~%b	https://x/b	2	MIT	sub/dir~%")
          (bash-output ". \"$1\"; grammar_manifest"
                       (uiop:native-namestring (merge-pathnames "grammar-build.sh" tools))))
      (is string= (format nil "sub/dir~%")
          (bash-output ". \"$1\"; grammar_subpath b" (uiop:native-namestring (merge-pathnames "grammar-build.sh" tools))))
      (is string= (format nil "~%")
          (bash-output ". \"$1\"; grammar_subpath a" (uiop:native-namestring (merge-pathnames "grammar-build.sh" tools)))))
    (dolist (script '("grammars.sh" "grammars-inside.sh" "check-grammar-sources.sh" "fuzz-grammars.sh"
                      "fuzz-grammars-inside.sh" "release.sh"))
      (false (search "grep -v '^#' \"$root/syntax/grammars.tsv\"" (tools-text script)) script)
      (false (search "$1 == n { print $5 }" (tools-text script)) script))))

(define-test (tools names-this-machine-looks-for-its-host-name)
  ;; the check that nothing published names this machine tries the host name too, and the manual's pages go
  ;; through the same check
  (with-test-directory (directory)
    (let ((file (uiop:native-namestring (merge-pathnames "page" directory))))
      (flet ((names-p (text)
               (with-open-file (o file :direction :output :if-exists :supersede) (write-string text o))
               (string= "yes" (string-trim '(#\Newline)
                                           (bash-output (format nil "export HOME=/home/annt USER=annt
hostname() { echo kiwi-box; }
. '~a'
names_this_machine \"$1\" 2>/dev/null && echo yes || echo no" (tools-script "inside.sh"))
                                                        file)))))
        (true (names-p "served from kiwi-box"))
        (true (names-p "kiwi-box, served"))
        (false (names-p "served from kiwi"))
        (false (names-p "kiwi-boxes and kiwi-boxed"))))
    ;; a host with a common word for a name is not found inside longer words, nor as a word of the text: only
    ;; where a machine writes a host name
    (let ((file (uiop:native-namestring (merge-pathnames "page" directory))))
      (flet ((names-p (host text)
               (with-open-file (o file :direction :output :if-exists :supersede) (write-string text o))
               (string= "yes" (string-trim '(#\Newline)
                                           (bash-output (format nil "export HOME=/home/annt USER=annt
hostname() { echo ~a; }
. '~a'
names_this_machine \"$1\" 2>/dev/null && echo yes || echo no" host (tools-script "inside.sh"))
                                                        file)))))
        (false (names-p "port" "a report and its porter"))
        (false (names-p "rata" "ratatouille"))
        (false (names-p "rata" "the rata is here"))
        (false (names-p "develop" "If you develop a new program, and you want it to be of use"))
        (false (names-p "develop" "a mail to @developers"))
        (true (names-p "rata" "annt@rata:~/src$"))
        (true (names-p "rata" "file://rata/shared/report.pdf"))
        (true (names-p "rata" "tuatara --client=rata:work"))
        (false (names-p "rata" "a.rata: and ratatouille:"))))
    (let ((publish (tools-text "manual-publish.sh")))
      (true (search "names_this_machine" publish))
      (false (search "for word in" publish)))))

(define-test (tools manual-old-addresses-lead-on)
  ;; a chapter whose number has changed is reached at its old address too, one published twice under other
  ;; numbers from both; a page still there is left as it is, and one whose title is gone is named
  (with-test-directory (directory)
    (dolist (page '("old/01-the-screen.html" "old/02-moving.html" "old/03-the-screen.html" "old/04-gone.html"
                    "old/index.html"))
      (write-test-file directory page "old"))
    (dolist (page '("new/01-start.html" "new/02-the-screen.html" "new/02-moving.html" "new/index.html"))
      (write-test-file directory page "new"))
    (flet ((path (name) (uiop:native-namestring (merge-pathnames name directory)))
           (text (name) (uiop:read-file-string (merge-pathnames name directory))))
      (multiple-value-bind (out error code)
          (uiop:run-program (list "bash" (tools-script "manual-moved.sh") (path "old") (path "new"))
                            :output :string :error-output :string :ignore-error-status t)
        (is = 0 code "~a" error)
        (is string= (format nil "04-gone.html leads nowhere now~%") out))
      (dolist (page '("new/01-the-screen.html" "new/03-the-screen.html"))
        (true (search "location.replace(\"02-the-screen.html\" + location.hash)" (text page)) page)
        (true (search "url=02-the-screen.html" (text page)) page))
      (is string= "new" (text "new/02-moving.html"))
      (is string= "new" (text "new/02-the-screen.html"))
      (is string= "new" (text "new/index.html"))
      (false (probe-file (merge-pathnames "new/04-gone.html" directory)))))
  (let ((publish (tools-text "manual-publish.sh")))
    (true (< (search "manual-moved.sh" publish) (search "rm -r -f" publish)) "the old pages are read before they go")))

(define-test (tools lisp-archives-stop-without-quicklisp)
  ;; with no Quicklisp found the script stops, rather than going on in the current directory
  (with-test-directory (directory)
    (multiple-value-bind (script quicklisp) (archive-check-tree directory)
      (declare (ignore quicklisp))
      (multiple-value-bind (out error code)
          (uiop:run-program (list "env" "-i" (format nil "HOME=~a" (uiop:native-namestring directory))
                                  "PATH=/usr/bin:/bin" "bash" script "check")
                            :output :string :error-output :string :ignore-error-status t)
        (declare (ignore out))
        (is = 1 code)
        (true (search "Quicklisp is not installed" error))
        (false (search "dists/quicklisp/archives" error))))))

(define-test (tools lisp-archives-add-cleans-up-quietly)
  ;; adding a library leaves no complaint from the cleanup of its scratch directory, and its line is in the list
  (with-test-directory (directory)
    (multiple-value-bind (script quicklisp) (archive-check-tree directory)
      (let ((fakes (uiop:native-namestring (merge-pathnames "fakes/" directory))))
        (write-test-file directory "fakes/curl"
                         "#!/bin/sh
while [ $# -gt 0 ]; do case \"$1\" in -o) out=$2; shift 2 ;; *) url=$1; shift ;; esac; done
case \"$url\" in
  */releases.txt) echo 'proj https://example.org/proj-1.tgz 3 900150983cd24fb0d6963f7d28e17f72 0 0 proj-1' > \"$out\" ;;
  *) printf abc > \"$out\" ;;
esac
")
        (uiop:run-program (list "chmod" "+x" (concatenate 'string fakes "curl")))
        ;; the copy of the script pins that made-up index
        (bash-output "h=$(printf '%s\\n' \"$2\" | sha256sum | cut -c1-64) &&
                      sed -i \"s/\\\"releases.txt [0-9a-f]*\\\"/\\\"releases.txt $h\\\"/\" \"$1\""
                     script "proj https://example.org/proj-1.tgz 3 900150983cd24fb0d6963f7d28e17f72 0 0 proj-1")
        (multiple-value-bind (out error code)
            (uiop:run-program (list "env" (format nil "PATH=~a:/usr/bin:/bin" (string-right-trim "/" fakes))
                                    "bash" script "add" "proj" quicklisp)
                              :output :string :error-output :string :ignore-error-status t)
          (declare (ignore out))
          (is = 0 code "~a" error)
          (false (search "unbound" error))
          (true (search "proj-1.tgz" (uiop:read-file-string
                                      (merge-pathnames "tools/lisp-archives.sha256" directory)))))))))

(define-test (tools downloads-keep-to-https)
  ;; a download of the Lisp libraries or the grammars' hosts goes over HTTPS only, a redirect too, and never waits for good
  (multiple-value-bind (out error code)
      (uiop:run-program (list "bash" "-c" ". \"$1\"; https_curl -o /dev/null http://127.0.0.1:9/never" "_"
                              (tools-script "fetch.sh"))
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore out))
    (is = 1 code)
    (true (search "disabled" error)))
  (let ((archives (tools-text "lisp-archives.sh")) (sources (tools-text "check-grammar-sources.sh")))
    (is = 0 (length (cl-ppcre:all-matches "(?m)^\\s*curl " archives)))
    (false (search "Authorization: Bearer $GITHUB_TOKEN\" \"https" sources))
    (false (search "curl -sSf \"https://codeberg" sources))
    (false (search "curl -sSf \"https://gitlab" sources))))

(define-test (tools sample-files-in-a-directory-of-their-own)
  ;; with no directory given the files go to a new one, mode 700, never to a name another account could have made
  (with-test-directory (directory)
    (let ((script (tools-script "sample-files.sh"))
          (temporary (string-right-trim "/" (uiop:native-namestring directory))))
      (flet ((made ()
               (let ((line (first (uiop:split-string
                                   (uiop:run-program (list "env" (format nil "TMPDIR=~a" temporary) "bash" script)
                                                     :output :string)
                                   :separator '(#\Newline)))))
                 (string-right-trim ":" (subseq line (1+ (position #\Space line :from-end t)))))))
        (let ((first (made)) (second (made)))
          (false (string= first second))
          (true (uiop:string-prefix-p (concatenate 'string temporary "/tuatara-sample-files.") first))
          (is string= "700" (string-trim '(#\Newline)
                                         (uiop:run-program (list "stat" "-c" "%a" first) :output :string))))
        (uiop:run-program (list "ln" "-s" temporary (concatenate 'string temporary "/link")))
        (multiple-value-bind (out error code)
            (uiop:run-program (list "bash" script (concatenate 'string temporary "/link"))
                              :output :string :error-output :string :ignore-error-status t)
          (declare (ignore out error))
          (is = 1 code))
        ;; also through a trailing slash, and for a directory others may write in
        (multiple-value-bind (out error code)
            (uiop:run-program (list "bash" script (concatenate 'string temporary "/link/"))
                              :output :string :error-output :string :ignore-error-status t)
          (declare (ignore out error))
          (is = 1 code))
        (let ((open (concatenate 'string temporary "/open")))
          (uiop:run-program (list "mkdir" "-m" "777" open))
          (multiple-value-bind (out error code)
              (uiop:run-program (list "bash" script open) :output :string :error-output :string
                                                          :ignore-error-status t)
            (declare (ignore out error))
            (is = 1 code))
          (uiop:run-program (list "chmod" "700" open))
          (is = 0 (nth-value 2 (uiop:run-program (list "bash" script open) :output :string))))))))

(define-test (tools scripts-name-no-person)
  ;; packages are made under TUATARA_PACKAGER or the project's name, not the builder's git identity; the CI's Zig
  ;; is the library pin's
  (flet ((packager (&optional set)
           (string-trim '(#\Newline)
                        (bash-output (format nil "~@[export TUATARA_PACKAGER='~a'~]
git() { echo 'Somebody <somebody@example.org>'; }
eval \"$(grep '^packager=' '~a')\"
echo \"$packager\"" set (tools-script "distro-packages.sh"))))))
    (is string= "A B <a@b.example>" (packager "A B <a@b.example>"))
    (let ((default (packager)))
      (true (search "Tuatara Editor <" default))
      (false (search "somebody" default))))
  (with-test-directory (directory)
    (write-test-file directory "lisp/terminal/library.pin" (format nil "zig	9.9.9~%"))
    (is string= "https://ziglang.org/download/9.9.9/zig-aarch64-linux-9.9.9.tar.xz"
        (string-trim '(#\Newline)
                     (bash-output (format nil "root='~a' processor=aarch64
eval \"$(grep -E '^zig_(version|url)=' '~a')\"
echo \"$zig_url\"" (string-right-trim "/" (uiop:native-namestring directory)) (tools-script "ci-setup.sh")))))))

(define-test (tools grammar-probes-keep-the-token-off-the-command-line)
  ;; GitHub's API is asked with the token on curl's input, never in its arguments
  (with-test-directory (directory)
    (write-test-file directory "bin/curl"
                     (format nil "#!/bin/sh~%printf '%s\\n' \"$@\" > \"$RECORD.argv\"~%/usr/bin/cat > \"$RECORD.stdin\"~%echo '{}'~%"))
    (uiop:run-program (list "chmod" "+x" (uiop:native-namestring (merge-pathnames "bin/curl" directory))))
    (let ((record (uiop:native-namestring (merge-pathnames "record" directory)))
          (bin (string-right-trim "/" (uiop:native-namestring (merge-pathnames "bin/" directory)))))
      (uiop:run-program
       (list "env" (format nil "RECORD=~a" record) "GITHUB_TOKEN=s3cret"
             "/usr/bin/bash" "-c"
             "text=\"$(sed -n '/^https_curl() {/,/^}/p;/^github_api() {/,/^}/p;/^github_curl() {/,/^}/p' \"$1\")\"
              PATH=$2; eval \"$text\"; github_api repos/a/b"
             "_" (tools-script "fetch.sh") bin)
       :output :string :ignore-error-status t)
      (let ((argv (uiop:read-file-string (concatenate 'string record ".argv")))
            (stdin (uiop:read-file-string (concatenate 'string record ".stdin"))))
        (false (search "s3cret" argv))
        (true (search "s3cret" stdin))
        (true (search "--proto" argv))))))

(define-test (tools github-answering-nothing-is-one-status)
  ;; whatever curl ends with when GitHub does not answer, github_api ends with 1, as its callers are told
  (is string= "1" (string-trim '(#\Newline)
                               (bash-output (format nil ". '~a'; gh() { return 4; }; https_curl() { return 22; }
github_api repos/a/b; echo $?" (tools-script "fetch.sh"))))))

(define-test (tools desktop-installer-builds-before-copying)
  ;; the completion is copied after the entries are made, which build the program that writes it, and said only
  ;; when it was copied
  (let ((text (tools-text "install-desktop.sh")))
    (true (< (search "entries >/dev/null" text) (search "cp \"$source_completion\"" text)))
    (true (search "completion_copied" text))))

(define-test (tools fuzzers-catch-hangs-and-keep-going)
  ;; the SFTP reader is cut at the deadline, and the second connection of the helper fuzzer goes on after the
  ;; first one it loses
  (true (search "(run-rounds" (tools-text "fuzz-sftp.lisp")))
  (true (search "(checked label (lambda () (funcall read octets how round)) deadline)" (tools-text "fuzz-common.lisp")))
  (let ((helper (tools-text "fuzz-helper.py")))
    (false (search "except (Ended, ConnectionError, socket.timeout, OSError):
            return" helper))
    (true (search "class Mismatch" helper))
    (true (search "other = connect()" helper))
    (true (search "'interfering'" helper)))
  (true (search "(defpackage #:tuatara.bidi-conformance" (tools-text "bidi-conformance.lisp"))))

(define-test (tools helper-fuzzer-speaks-the-helpers-protocol)
  ;; the helper fuzzer expects the protocol the editor and the helper speak, and reads a part's octets with the
  ;; top bit of the dropped matches taken off
  (let ((helper (tools-text "fuzz-helper.py")))
    (true (search (format nil "PROTOCOL, TOO_LARGE, TOO_MANY, PARTIAL = ~d, 2, 3, 4" tuatara.syntax::+helper-protocol+)
                  helper))
    (true (search (format nil "#define PROTOCOL ~d" tuatara.syntax::+helper-protocol+)
                  (uiop:read-file-string (asdf:system-relative-pathname :tuatara "syntax/helper.c"))))
    (true (search "size &= ~PARTIAL_LENGTH" helper))))

(defparameter *fuzzer-test-rounds* '(("pdf" . 12) ("remote" . 120) ("sftp" . 200) ("terminal" . 20))
  "Each Lisp fuzzer of tools/ and how many rounds the tests run of it: enough
for a few streams of the remote fuzzer to go over a socket (one round in
fifty) and each seed of the others to be spoilt a few times.")

(define-test (tools fuzzers-run-their-seeds)
  ;; each Lisp fuzzer loads, finds every name of the editor it reaches, and reads a few rounds of its seeds
  ;; without failing, in a process of its own as tools/fuzz-lisp.sh runs it
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (dolist (fuzzer *fuzzer-test-rounds*)
        (with-test-directory (home)
          (let ((root (sb-ext:native-namestring (asdf:system-source-directory :tuatara))))
            (multiple-value-bind (output error code)
                (uiop:run-program
                 (list "timeout" "1200" "env" (format nil "FUZZ_ROOT=~a" root) (format nil "FUZZ_KIND=~a" (car fuzzer))
                       (format nil "FUZZ_ROUNDS=~d" (cdr fuzzer)) "FUZZ_SEED=1" "FUZZ_DEADLINE=30"
                       (format nil "FUZZ_HOME=~a" (namestring home))
                       (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" "2GB" "--non-interactive"
                       "--no-userinit" "--no-sysinit" "--load" (format nil "~atools/fuzz-common.lisp" root)
                       "--load" (format nil "~atools/fuzz-~a.lisp" root (car fuzzer)))
                 :output :string :error-output :string :ignore-error-status t)
              (is eql 0 code "the ~a fuzzer ended with ~a:~%~a~%~a" (car fuzzer) code output error)
              (true (search "spoilt" output) "the ~a fuzzer said ~a" (car fuzzer) output)))))
      (skip "the fuzzers run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools fuzz-rounds-may-have-a-deadline-of-their-own)
  ;; a round given more time than the rest (the remote fuzzer's rounds over a socket) is held to that time: one
  ;; that takes longer than the deadline of the others is no failure; the spoiling every fuzzer shares changes
  ;; octets and leaves the original alone; in a process of its own as the fuzzers run
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (with-test-directory (home)
        (let ((root (sb-ext:native-namestring (asdf:system-source-directory :tuatara))))
          (multiple-value-bind (output error code)
              (uiop:run-program
               (list "timeout" "600" "env" (format nil "FUZZ_ROOT=~a" root) "FUZZ_KIND=pdf" "FUZZ_ROUNDS=2"
                     "FUZZ_SEED=1" "FUZZ_DEADLINE=1" (format nil "FUZZ_HOME=~a" (namestring home))
                     (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" "2GB" "--non-interactive"
                     "--no-userinit" "--no-sysinit" "--load" (format nil "~atools/fuzz-common.lisp" root)
                     "--eval" "(let* ((octets (tuatara.fuzz:random-octets 64)) (before (copy-seq octets)))
                                (format t \"spoiling ~a~%\"
                                        (and (loop repeat 20
                                                   thereis (not (equalp octets (tuatara.fuzz:spoil-octets octets))))
                                             (equalp octets before))))"
                     "--eval" "(tuatara.fuzz:run-rounds
                                (lambda (round) (declare (ignore round)) (tuatara.text:make-octets 0))
                                (lambda (octets how round)
                                  (declare (ignore octets how))
                                  (when (zerop round) (sleep 1.6)))
                                :deadline (lambda (round) (if (zerop round) 5 1)))")
               :output :string :error-output :string :ignore-error-status t)
            (is eql 0 code "~a~%~a" output error)
            (true (search "spoiling T" output) "~a" output)
            (true (search "spoilt" output) "~a" output))))
      (skip "the fuzzers run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools fuzz-round-out-of-stack-kept)
  ;; a round whose reader recurses without end fails the run with its octets kept, as an error does, in a process
  ;; of its own as the fuzzers run
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (with-test-directory (home)
        (let ((root (sb-ext:native-namestring (asdf:system-source-directory :tuatara))))
          (multiple-value-bind (output error code)
              (uiop:run-program
               (list "timeout" "600" "env" (format nil "FUZZ_ROOT=~a" root) "FUZZ_KIND=pdf" "FUZZ_ROUNDS=1"
                     "FUZZ_SEED=1" (format nil "FUZZ_HOME=~a" (namestring home))
                     (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" "2GB" "--non-interactive"
                     "--no-userinit" "--no-sysinit" "--load" (format nil "~atools/fuzz-common.lisp" root)
                     "--eval" (format nil "(setf tuatara.fuzz::*root* ~s)" (namestring home))
                     "--eval" "(labels ((deep (n) (if (zerop n) 0 (1+ (deep (1+ n))))))
                                (tuatara.fuzz:run-rounds
                                 (lambda (round) (declare (ignore round)) (tuatara.text:make-octets 3))
                                 (lambda (octets how round) (declare (ignore octets how round)) (deep 1))))")
               :output :string :error-output :string :ignore-error-status t)
            (is eql 1 code "~a~%~a" output error)
            (true (search "FAILED at round 0" output) "~a~%~a" output error)
            (true (probe-file (merge-pathnames "build/fuzz/pdf-failed-1-0.bin" home))))))
      (skip "the fuzzers run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools source-starters-load-this-tree)
  ;; the terminal started from the sources ends with the program's exit code, and a starter refuses to load the
  ;; editor from a tree other than its own
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (with-test-directory (other)
        (is eql 2 (nth-value 2 (uiop:run-program (list (namestring sb-ext:*runtime-pathname*) "--script"
                                                       (tools-script "tui.lisp") "--no-such-option")
                                                 :output nil :error-output nil :ignore-error-status t)))
        (multiple-value-bind (output error code)
            (uiop:run-program (list (namestring sb-ext:*runtime-pathname*) "--non-interactive" "--no-userinit"
                                    "--no-sysinit" "--load" (tools-script "this-tree.lisp")
                                    "--eval" (format nil "(tuatara.this-tree:load-this-tree :tuatara :tree ~s)"
                                                     (namestring other))
                                    "--eval" "(format t \"loaded~%\")")
                              :output :string :error-output :string :ignore-error-status t)
          (is eql 1 code)
          (false (search "loaded" output))
          (true (search "nothing done" error) "~a" error)))
      (skip "the starters run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools this-tree-through-a-link)
  ;; the tree reached through a symbolic link, as /home is a link to /var/home on some systems, is the same tree
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (with-test-directory (other)
        (let ((link (concatenate 'string (namestring other) "tree")))
          (sb-posix:symlink (string-right-trim "/" (namestring (asdf:system-source-directory :tuatara))) link)
          (multiple-value-bind (output error code)
              (uiop:run-program (list (namestring sb-ext:*runtime-pathname*) "--non-interactive" "--no-userinit"
                                      "--no-sysinit" "--load" (tools-script "this-tree.lisp")
                                      "--eval" (format nil "(tuatara.this-tree:load-this-tree '() :tree ~s)"
                                                       (concatenate 'string link "/"))
                                      "--eval" "(format t \"loaded~%\")")
                                :output :string :error-output :string :ignore-error-status t)
            (is eql 0 code "~a" error)
            (true (search "loaded" output) "~a" error))))
      (skip "the starters run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools inside-scripts-in-files-of-their-own)
  ;; what the tools run inside the toolbox is a script of its own, run by its name with bash, never a program in
  ;; quotes given to bash -c, and each passes shellcheck where it is installed
  (dolist (script '("grammars.sh" "fuzz-grammars.sh" "fuzz-helper.sh" "fuzz-lisp.sh"))
    (false (search "inside bash -euo pipefail -c" (tools-text script)) script)
    (true (search (format nil "inside bash -euo pipefail ~:[~;\"$root/~]tools/~a-inside.sh"
                          (string= script "grammars.sh") (subseq script 0 (- (length script) 3)))
                  (tools-text script))
          script))
  (let ((shellcheck (tuatara.io:find-program "shellcheck")))
    (if shellcheck
        (multiple-value-bind (out error code)
            (uiop:run-program (list* shellcheck "-x" "-S" "warning"
                                     (mapcar #'tools-script '("grammars-inside.sh" "fuzz-grammars-inside.sh"
                                                              "fuzz-helper-inside.sh" "fuzz-lisp-inside.sh")))
                              :output :string :error-output :string :ignore-error-status t)
          (is eql 0 code "~a~a" out error))
        (skip "shellcheck is not installed here" (true t)))))

(define-test (tools python-tools-documented)
  ;; every module, function and class of the Python tools has a docstring
  (is string= "" (string-trim '(#\Newline)
                              (uiop:run-program
                               (list "python3" "-I" "-c" "import ast, glob, sys
for name in glob.glob(sys.argv[1] + '/*.py') + glob.glob(sys.argv[1] + '/languages/*.py'):
    tree = ast.parse(open(name).read())
    if not ast.get_docstring(tree):
        print(name, 'module')
    for node in ast.walk(tree):
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and not ast.get_docstring(node):
            print(name, node.name, node.lineno)"
                                     (string-right-trim "/" (tools-script "")))
                               :output :string))))

(define-test (tools helix-commit-needs-helix)
  ;; with no Helix checkout the generators stop, rather than writing a notice naming no commit
  (multiple-value-bind (out error code)
      (uiop:run-program (list "env" "HELIX_SOURCE=/nonexistent/helix" "python3" "-I" "-c"
                              (format nil "import sys; sys.path.insert(0, '~a'); import common; common.helix_commit()"
                                      (tools-script "languages")))
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore out error))
    (is /= 0 code)))

(define-test (tools meaning-cache-follows-the-model)
  ;; the cached vectors are kept for each model file, not mixed when the model is replaced
  (with-test-directory (directory)
    (write-test-file directory "a.gguf" "one")
    (write-test-file directory "b.gguf" "three")
    (flet ((path (model)
             (uiop:run-program (list "env" (format nil "TUATARA_AI_MODEL=~a" (uiop:native-namestring (merge-pathnames model directory)))
                                     (format nil "TUATARA_AI_CACHE=~a" (uiop:native-namestring directory))
                                     "python3" "-I" "-c"
                                     (format nil "import sys; sys.path.insert(0, '~a'); import meaning; print(meaning.cache_path())"
                                             (string-right-trim "/" (tools-script ""))))
                               :output :string)))
      (false (string= (path "a.gguf") (path "b.gguf")))
      (true (search "a.gguf-3" (path "a.gguf"))))))

(define-test (tools meaning-runs-a-server-named-by-its-path-without-toolbox)
  ;; llama-server named by its path, where there is no toolbox to run it in (inside the toolbox itself), is run
  ;; here, not refused as missing
  (with-test-directory (directory)
    (write-test-file directory "model.gguf" "one")
    (let ((server (write-test-file directory "bin/llama-server-built" (format nil "#!/bin/sh~%exit 0~%"))))
      (sb-posix:chmod (uiop:native-namestring server) #o755)
      (let ((out (uiop:run-program
                  (list "env" (format nil "PATH=~a" (uiop:native-namestring (merge-pathnames "bin/" directory)))
                        (format nil "TUATARA_AI_MODEL=~a"
                                (uiop:native-namestring (merge-pathnames "model.gguf" directory)))
                        (format nil "TUATARA_AI_SERVER=~a" (uiop:native-namestring server))
                        (format nil "TUATARA_AI_CACHE=~a" (uiop:native-namestring directory))
                        (string-trim '(#\Newline) (bash-output "command -v python3"))
                        "-I" "-c"
                        (format nil "import sys; sys.path.insert(0, '~a'); import meaning; print(meaning.command())"
                                (string-right-trim "/" (tools-script ""))))
                  :output :string :error-output :string :ignore-error-status t)))
        (true (search "['python3', '-I'" out) "~a" out)))))

(define-test (tools package-roots-are-repositories)
  ;; the package repositories beside the checkout: those with a .git directory, not the worktrees of their branches
  (with-test-directory (directory)
    (write-test-file directory "tuatara/tools/repositories.py" (tools-text "repositories.py"))
    (ensure-directories-exist (merge-pathnames "tuatara-packages/tuatara-a/.git/" directory))
    (ensure-directories-exist (merge-pathnames "tuatara-packages/tuatara-b/" directory))
    (write-test-file directory "tuatara-packages/tuatara-b/.git" "gitdir: elsewhere")
    (ensure-directories-exist (merge-pathnames "tuatara-packages/tuatara-c-work/.git/" directory))
    (ensure-directories-exist (merge-pathnames "tuatara-packages/other/.git/" directory))
    (is string= (format nil "tuatara-a tuatara-c-work~%")
        (uiop:run-program (list "python3" "-I" "-c"
                                (format nil "import sys; sys.path.insert(0, '~a'); import repositories
print(*[p.name for p in repositories.package_roots()])"
                                        (uiop:native-namestring (merge-pathnames "tuatara/tools" directory))))
                          :output :string))))

(define-test (tools package-reaches-reads-code-only)
  ;; a double colon inside a string or a block comment is no reach; a semicolon inside a string or a character
  ;; does not hide what follows it
  (with-test-directory (directory)
    (write-test-file directory "r/a.lisp"
                     (format nil "(in-package #:one)~%(format t \"two::g ~~a ; x\" (y))~%(f #\\; three::i)~%~
                                  #| four::j |#~%(five::k \"a;b\" six::l)~%"))
    (write-test-file directory "r/tools/t.lisp" (format nil "(in-package #:one)~%(seven::m)~%"))
    (uiop:run-program (list "bash" "-c"
                            (concatenate 'string "cd \"$1\" && git init -q && git add . && "
                                         "git -c user.name=t -c user.email=t@example.invalid commit -q -m x")
                            "_" (uiop:native-namestring (merge-pathnames "r/" directory))))
    (let ((out (run-python-tool "package-reaches.py" (uiop:native-namestring (merge-pathnames "r/" directory)))))
      (false (search "two::g" out))
      (false (search "four::j" out))
      (true (search "three::i" out))
      (true (search "five::k" out))
      (true (search "six::l" out))
      (false (search "seven::m" out) "the files of tools/ are not counted")
      (true (search "3 references" out) "~a" out))))

(define-test (tools benchmark-percentile-by-nearest-rank)
  ;; the 95th percentile of the benchmark's report is the value at the nearest rank: the 19th of 20, the 95th of 100
  (let ((said (uiop:run-program
               (list "python3" "-I" "-c"
                     (format nil "import sys; sys.path.insert(0, ~s); import report; ~
                                  print(*(report.percentile(range(1, n + 1), 0.95) for n in (20, 100, 300)))"
                             (tools-script "benchmark")))
               :output :string)))
    (is equal '("19" "95" "285") (uiop:split-string (string-trim '(#\Newline) said) :separator " "))))

(define-test (tools benchmark-asks-only-for-the-editors-named)
  ;; the benchmark's harness looks for the programs of the editors asked for, and those alone, before its first run
  (with-test-directory (directory)
    (let ((python (string-trim '(#\Newline) (uiop:run-program "command -v python3" :output :string)))
          (programs (uiop:native-namestring (merge-pathnames "programs/" directory))))
      (write-test-file directory "programs/nvim" (format nil "#!/bin/sh~%"))
      (sb-posix:chmod (concatenate 'string programs "nvim") #o755)
      (flet ((run (editors)
               (multiple-value-bind (out error status)
                   (uiop:run-program (list "env" (format nil "PATH=~a" programs) python "-I"
                                           (tools-script "benchmark/harness.py")
                                           "--data" (uiop:native-namestring (merge-pathnames "none/" directory))
                                           "--scratch" "scratch" "--out" "out.jsonl" "--editors" editors)
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore out))
                 (list status error))))
        (destructuring-bind (status error) (run "neovim,helix")
          (is = 1 status)
          (true (search "hx is not installed" error) "~a" error)
          (false (search "nvim" error) "~a" error))
        ;; Neovim there: on to the files, which are not there
        (destructuring-bind (status error) (run "neovim")
          (is = 1 status)
          (false (search "not installed" error) "~a" error)
          (true (search "manifest.json" error) "~a" error))))))

(define-test (tools benchmark-film-refused-keeps-the-last-recordings)
  ;; tools/benchmark/run.sh --replace --film without ffmpeg is refused before the last run's recordings are taken
  ;; away
  (with-test-directory (directory)
    (let ((programs (merge-pathnames "programs/" directory))
          (work (merge-pathnames "work/" directory)))
      (ensure-directories-exist programs)
      (dolist (program '("dirname" "realpath" "python3" "bash"))
        (let ((found (string-trim '(#\Newline)
                                  (uiop:run-program (format nil "command -v ~a" program) :output :string))))
          (sb-posix:symlink found (uiop:native-namestring (merge-pathnames program programs)))))
      (dolist (stub '("taskset" "systemd-run" "tuatara"))
        (write-test-file programs stub (format nil "#!/bin/sh~%"))
        (sb-posix:chmod (uiop:native-namestring (merge-pathnames stub programs)) #o755))
      (write-test-file work "replace-casts/tuatara.cast" "kept")
      (multiple-value-bind (out error status)
          (uiop:run-program (list "env" "-i" (format nil "PATH=~a" (uiop:native-namestring programs))
                                  (format nil "HOME=~a" (uiop:native-namestring directory))
                                  (format nil "BENCH_WORK=~a" (uiop:native-namestring work))
                                  (format nil "BENCH_TUATARA=~atuatara" (uiop:native-namestring programs))
                                  "bash" (tools-script "benchmark/run.sh") "--replace" "--film")
                            :output :string :error-output :string :ignore-error-status t)
        (declare (ignore out))
        (is = 1 status)
        (true (search "ffmpeg is not installed" error) "~a" error)
        (true (probe-file (merge-pathnames "replace-casts/tuatara.cast" work)))))))

(define-test (tools benchmark-screen-gives-no-cell-to-what-takes-none)
  ;; the benchmark's screen gives no cell to a variation selector, a joiner or a combining mark; each stays with the
  ;; character before it
  (let ((said (uiop:run-program
               (list "python3" "-I" "-c"
                     (format nil "import sys; sys.path.insert(0, ~s)~%from screen import Screen~%~
                                  for text in ('a\\ufe0fb', 'e\\u0301x', 'a\\u200db'):~%    ~
                                  s = Screen(2, 10); s.feed(text.encode()); print(s.column, ascii(s.text().strip()))"
                             (tools-script "benchmark")))
               :output :string)))
    (is equal '("2 'a\\ufe0fb'" "2 'e\\u0301x'" "2 'a\\u200db'")
        (uiop:split-string (string-trim '(#\Newline) said) :separator '(#\Newline)))))

(define-test (tools helper-fuzzer-keeps-the-requests-that-ended-it)
  ;; the syntax helper's fuzzer, its helper ending a moment after it closed the connection, at the first requests
  ;; or later, keeps the last requests in LOG.last and says so, with no traceback of its own; the first requests
  ;; cut short are said to be; the stand-in speaks the protocol the helper speaks
  (with-test-directory (directory)
    (dolist (answered '(0 14))
      (let ((helper (merge-pathnames "helper" directory)) (log (merge-pathnames "log" directory)))
        (write-test-file directory "helper" (format nil "#!/usr/bin/python3 -I
import array, os, socket, struct, time
s = socket.socket(fileno=0); s.sendall(struct.pack('<4I', 4, 0, 24, ~d))
m, a, f, _ = s.recvmsg(12, 200); c = socket.socket(fileno=array.array('i', a[0][2])[0])
for i in range(~d):
    n, num, op = struct.unpack('<3I', c.recv(12, socket.MSG_WAITALL))
    if n: c.recv(n, socket.MSG_WAITALL)
    c.sendall(struct.pack('<3I', 0, num, 1))
c.shutdown(2); c.close(); s.shutdown(2); s.close(); time.sleep(.3); os._exit(1)
" tuatara.syntax::+helper-protocol+ answered))
        (sb-posix:chmod (uiop:native-namestring helper) #o755)
        (uiop:delete-file-if-exists (merge-pathnames "log.last" directory))
        (multiple-value-bind (out error status)
            (uiop:run-program (list "python3" "-I" (tools-script "fuzz-helper.py") (uiop:native-namestring helper)
                                    "none" "50" "1" (uiop:native-namestring log))
                              :output :string :error-output :string :ignore-error-status t)
          (is = 1 status)
          (true (search "ENDED" out) "~a ~a" out error)
          ;; the first requests, ten of them, cut short: said so
          (is eq (< answered 10) (and (search "during the first requests" out) t) "~a" out)
          (false (search "Traceback" error) "~a" error)
          (true (probe-file (merge-pathnames "log.last" directory))))))))

(define-test (tools build-image-takes-only-settings)
  ;; tools/build-image.sh takes NAME=VALUE words alone: any other word is refused at once, before anything is built,
  ;; never run as the program in the build's place
  (multiple-value-bind (out error status)
      (uiop:run-program (list "bash" (tools-script "build-image.sh") "clean")
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore out))
    (is = 2 status)
    (true (search "not clean" error) "~a" error)))

(define-test (tools grammar-checkout-kept-through-a-link)
  ;; a checkout reached through a symbolic link, as /home is a link to /var/home on some systems, is the checkout
  ;; already fetched: kept, not fetched again
  (with-test-directory (directory)
    (let ((out (grammar-build-output
                (format nil "export GIT_ALLOW_PROTOCOL=file
git init -q repo && git -C repo -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one
commit=$(git -C repo rev-parse HEAD)
mkdir real && ln -s real link
fetch_commit \"$PWD/real/g\" \"file://$PWD/repo\" \"$commit\"
touch real/g/.git/fetched-once
fetch_commit \"$PWD/link/g\" \"file://$PWD/repo\" \"$commit\"
[ -f real/g/.git/fetched-once ] && echo kept")
                directory)))
      (true (search "kept" out) "~a" out))))

(define-test (tools grammar-pinned-at-a-commit-only)
  ;; a pin that is a branch or a tag name, which can move, is refused before anything is fetched; a checkout's
  ;; archive leaves nothing out and rewrites nothing, whatever its own attributes say
  (with-test-directory (directory)
    (let ((out (grammar-build-output
                (format nil "export GIT_ALLOW_PROTOCOL=file
git init -q -b main repo
printf 'secret export-ignore\\nversion export-subst\\n' > repo/.gitattributes
echo kept > repo/secret; echo '$Format:%H$' > repo/version
git -C repo add -A && git -C repo -c user.name=t -c user.email=t@example.invalid commit -q -m one
fetch_commit \"$PWD/g\" \"file://$PWD/repo\" main || echo refused-branch
[ -e g ] || echo nothing-fetched
fetch_commit \"$PWD/g\" \"file://$PWD/repo\" \"$(git -C repo rev-parse HEAD)\" && echo fetched
https_git -C g archive HEAD | tar -t | sort | tr '\\n' ' '; echo
https_git -C g archive HEAD version | tar -xO")
                directory)))
      (true (search "refused-branch" out) "~a" out)
      (true (search "nothing-fetched" out) "~a" out)
      (true (search "fetched" out) "~a" out)
      (true (search ".gitattributes secret version" out) "~a" out)
      (true (search "$Format:%H$" out) "~a" out))))

(define-test (tools grammar-inputs-read-names-with-spaces)
  ;; a header whose name has a space in it is among what compiling a grammar reads, so a change to it changes the
  ;; hash; a file that cannot be read gives no hash, which no record agrees with
  (with-test-directory (directory)
    (write-test-file directory "repo/src/parser.c" (format nil "#include \"my header.h\"~%#include \"plain.h\"~%"))
    (write-test-file directory "repo/src/my header.h" "int a;")
    (write-test-file directory "repo/src/plain.h" "int b;")
    (let ((out (grammar-build-output
                "grammar_inputs \"$PWD/repo\" \"$PWD/repo/src\" | tr '\\n' '|'; echo
before=$(grammar_inputs_hash \"$PWD/repo\" \"$PWD/repo/src\")
echo 'int c;' > 'repo/src/my header.h'
after=$(grammar_inputs_hash \"$PWD/repo\" \"$PWD/repo/src\")
[ \"$before\" != \"$after\" ] && echo changed
echo 'module.exports = 1' > repo/grammar.js; chmod 000 repo/grammar.js
[ -z \"$(grammar_inputs_hash \"$PWD/repo\" \"$PWD/repo/src\" grammar.js 2>/dev/null)\" ] && echo no-hash
chmod 644 repo/grammar.js
set -o pipefail
base=$(grammar_inputs_hash \"$PWD/repo\" \"$PWD/repo/src\" grammar.js)
[ -n \"$base\" ] && [ \"$base\" = \"$(grammar_inputs_hash \"$PWD/repo\" \"$PWD/repo/src\" grammar.js absent.js)\" ] &&
  echo absent-last-passed-over
[ \"$base\" = \"$(grammar_inputs_hash \"$PWD/repo\" \"$PWD/repo/src\" absent.js grammar.js)\" ] &&
  echo absent-first-passed-over"
                directory)))
      (true (search "src/my header.h|src/parser.c|src/plain.h|" out) "~a" out)
      (true (search "changed" out) "~a" out)
      (true (search "no-hash" out) "~a" out)
      (true (search "absent-last-passed-over" out) "~a" out)
      (true (search "absent-first-passed-over" out) "~a" out))))

(define-test (tools grammar-names-taken-as-written)
  ;; a name with a dot in it is that name, never a pattern: a hash recorded for abc is not taken for a.c, and a
  ;; grammar left out of the manifest is not kept for a listed one it would match
  (with-test-directory (directory)
    (let ((out (grammar-build-output
                "git init -q g && git -C g -c user.name=t -c user.email=t@example.invalid commit -q --allow-empty -m one
echo 'h  abc' > recorded
grammar_checked a.c \"$PWD/g\" \"$PWD/recorded\" h 2>/dev/null || echo refused-pattern
grammar_checked abc \"$PWD/g\" \"$PWD/recorded\" h && echo taken-name
grammar_checked abc \"$PWD/g\" \"$PWD/recorded\" '' 2>/dev/null || echo refused-empty
first=$(grammar_manifest | head -n 1 | cut -f1)
grammar_listed \"$first\" && echo listed
grammar_listed \"${first%?}.\" || echo pattern-not-listed"
                directory)))
      (true (search "refused-pattern" out) "~a" out)
      (true (search "taken-name" out) "~a" out)
      (true (search "refused-empty" out) "~a" out)
      (true (search "listed" out) "~a" out)
      (true (search "pattern-not-listed" out) "~a" out))))

(define-test (tools grammar-output-shown-without-escapes)
  ;; what a grammar's own program printed reaches the terminal with its control characters made ?, line ends and
  ;; tabs kept
  (is string= (format nil "a?]0;title?b~%c~cd~%" (code-char 9))
      (bash-output (format nil ". '~a'; printf 'a\\033]0;title\\007b\\nc\\td\\n' | shown" (tools-script "fetch.sh"))))
  (true (search "shown < \"$dir.generate.log\"" (tools-text "grammar-build.sh"))))

(define-test (tools grammar-generation-stops-when-a-file-cannot-be-taken)
  ;; generating a parser called left of ||, where set -e is off, still stops when a file of the new parser cannot
  ;; be written into the checkout
  (with-test-directory (directory)
    (let* ((grammar (uiop:native-namestring (merge-pathnames "grammar/" directory))))
      (write-test-file directory "grammar/src/parser.c" "/* before */")
      (write-test-file directory "grammar/src/tree_sitter" "a file where a directory is wanted")
      (let ((said (bash-output (format nil ". '~a'
set -e
cli=\"$1/../cli\"
printf '#!/bin/sh\\nrm -f src/tree_sitter; mkdir -p src/tree_sitter\\necho new > src/parser.c\\necho h > src/tree_sitter/parser.h\\n' > \"$cli\"
chmod +x \"$cli\"
generate_parser \"$1\" \"$cli\" 2>&1 || exit 3
echo \"went on\"" (tools-script "grammar-build.sh"))
                               (string-right-trim "/" grammar))))
        (if (search "No bwrap" said)
            (skip "bwrap is not installed here" (true t))
            (progn (false (search "went on" said) "~a" said)
                   (true (search "could not be written" said) "~a" said)))))))

(define-test (tools grammars-say-a-missing-input)
  ;; a file the grammars are built from that is missing stops tools/grammars.sh saying which, and a build stopped
  ;; part way leaves no stamp that passes for a whole one
  (with-test-directory (directory)
    (let ((root (string-right-trim "/" (uiop:native-namestring directory))))
      (dolist (name '("grammars.sh" "grammar-build.sh" "fetch.sh" "grammars-inside.sh" "licence-names.sh"
                      "inside.sh"))
        (write-test-file directory (format nil "tools/~a" name) (tools-text name)))
      (dolist (name '("grammars.tsv" "grammar-inputs.sha256" "syntax.c" "safe-ctype.h" "counted-memory.h"))
        (write-test-file directory (format nil "syntax/~a" name) ""))
      ;; nothing can be fetched or started however far it goes: those programs fail at once
      (dolist (program '("toolbox" "git" "curl"))
        (write-test-file directory (format nil "fakes/~a" program) (format nil "#!/bin/sh~%exit 1~%"))
        (sb-posix:chmod (format nil "~a/fakes/~a" root program) #o755))
      (multiple-value-bind (out error code)
          (uiop:run-program (list "env" (format nil "PATH=~a/fakes:/usr/bin:/bin" root)
                                  "bash" (format nil "~a/tools/grammars.sh" root))
                            :output :string :error-output :string :ignore-error-status t)
        (declare (ignore out))
        (isnt = 0 code)
        (true (search "helper.c" error) "~a" error))))
  (let ((text (tools-text "grammars.sh")))
    (true (< (search "rm -f \"$stamp\"" text) (search "inside bash" text))))
  (let ((text (tools-text "terminal-library.sh")))
    (true (< (search "rm -f \"$stamp\"" text) (search "fetch_commit" text) (search "zig build" text)))))

(define-test (tools licence-names-take-no-file-patterns)
  ;; the words after SPDX-License-Identifier in a file are never expanded against the files around, and a line
  ;; with a carriage return names its licence as one without
  (with-test-directory (directory)
    (write-test-file directory "work/adir/x" "")
    (write-test-file directory "LICENSE-a" (format nil "/* SPDX-License-Identifier: MIT */~%"))
    (write-test-file directory "LICENSE-b" (format nil "SPDX-License-Identifier: MIT~c~%" #\Return))
    (write-test-file directory "LICENSE-c" (format nil "SPDX-License-Identifier: *~%"))
    (flet ((names (&rest arguments)
             (multiple-value-bind (out error code)
                 (uiop:run-program (list* "bash" (tools-script "licence-names.sh") arguments)
                                   :directory (merge-pathnames "work/" directory)
                                   :output :string :error-output :string :ignore-error-status t)
               (declare (ignore error))
               (values out code))))
      (is string= (format nil "MIT~%") (names "../LICENSE-a"))
      (is string= (format nil "MIT~%") (names "../LICENSE-b"))
      (is string= "" (names "../LICENSE-c"))
      (is = 0 (nth-value 1 (names "--agrees" "MIT" "../LICENSE-b"))))))

(define-test (tools fuzzing-limits-written-once)
  ;; the fuzzers' limits, sanitizers and flags are written in one place each, and a hostile grammar's code is shown
  ;; only the harness's directory, never the whole tree
  (dolist (script '("fuzz-grammars-inside.sh" "fuzz-helper-inside.sh" "fuzz-lisp-inside.sh"))
    (let ((text (tools-text script)))
      (false (search "ulimit -t" text) script)
      (false (search "ASAN_OPTIONS=" text) script)
      (false (search "-fsanitize" text) script)))
  (false (search "-fsanitize" (tools-text "fuzz-grammars.sh")))
  ;; sourced, the limits take hold: 30 minutes of the processor, the sanitizers stopping at the first fault, and
  ;; the words that hold a command to a low priority and an hour
  (let ((out (bash-output (format nil ". '~a'; fuzz_limits
echo \"$(ulimit -t)|$ASAN_OPTIONS|$UBSAN_OPTIONS|${fuzz_held[*]}\"" (tools-script "fuzz-limits.sh")))))
    (true (search "1800|" out) "~a" out)
    (true (search "hard_rss_limit_mb=4096" out) "~a" out)
    (true (search "halt_on_error=1" out) "~a" out)
    (true (search "|nice -n 10 timeout 3600" out) "~a" out))
  (dolist (script '("fuzz-grammars-inside.sh" "fuzz-helper-inside.sh" "fuzz-lisp-inside.sh"))
    (true (search "fuzz-limits.sh" (tools-text script)) script))
  (let ((text (tools-text "fuzz-grammars-inside.sh")))
    (true (search "\"$work\" \"$root/build/fuzz/scratch\"" text))
    (true (search "[ -f \"$sample\" ] || continue" text))
    (false (search "\"${10}\"" text))))

(define-test (tools image-stale-after-any-data)
  ;; build/tuatara is made again after a change to any file of data/, whatever its ending: a snippet, a capture
  ;; template, the stylesheet
  (with-test-directory (directory)
    (let ((root (string-right-trim "/" (uiop:native-namestring directory))))
      (flet ((stale-p ()
               (string= "stale" (string-trim '(#\Newline)
                                             (bash-output (format nil ". '~a'; image_stale \"$1\" && echo stale || echo fresh"
                                                                  (tools-script "inside.sh"))
                                                          root))))
             (made (name seconds-ago)
               (let ((path (format nil "~a/~a" root name)))
                 (ensure-directories-exist path)
                 (with-open-file (o path :direction :output :if-exists :supersede) (write-line "" o))
                 (uiop:run-program (list "touch" "-d" (format nil "@~d" (- (sb-posix:time) seconds-ago)) path))
                 path)))
        (made "src/core.lisp" 100)
        (sb-posix:chmod (made "build/tuatara" 50) #o755)
        (false (stale-p))
        (dolist (name '("data/snippets/org-mode/begin" "data/capture-templates/note.org" "data/org-html.css"
                        "lisp/terminal/library.pin" "lisp/terminal/patches/one.patch"))
          (made "build/tuatara" 40)
          (sb-posix:chmod (format nil "~a/build/tuatara" root) #o755)
          (made name 10)
          (true (stale-p) name))))))

(define-test (tools lisp-tools-share-one-cache)
  ;; in_tree compiles into the tools' own cache unless the caller names one, so the scripts that load the tree
  ;; keep out of the developer's cache; the pin scripts and reuse-index.sh name none
  (let ((inside (tools-text "inside.sh")))
    (true (search "XDG_CACHE_HOME=$HOME/.cache/tuatara-tools" inside)))
  (dolist (name '("reuse-index.sh" "pin-kept-files.sh" "pin-sizes.sh" "pin-stable-surface.sh"))
    (false (search "XDG_CACHE_HOME" (tools-text name)) name)))

(define-test (tools image-stale-after-the-files-that-make-it)
  ;; the program is made again after a change to what saves it as an image, each file on its own
  (dolist (name '("tools/build-image.lisp" "tools/build-image.sh"))
    (with-test-directory (directory)
      (let ((root (string-right-trim "/" (uiop:native-namestring directory))))
        (flet ((made (file seconds-ago)
                 (let ((path (format nil "~a/~a" root file)))
                   (ensure-directories-exist path)
                   (with-open-file (o path :direction :output :if-exists :supersede) (write-line "" o))
                   (uiop:run-program (list "touch" "-d" (format nil "@~d" (- (sb-posix:time) seconds-ago)) path))
                   path)))
          (made "src/core.lisp" 100)
          (sb-posix:chmod (made "build/tuatara" 50) #o755)
          (made name 10)
          (is string= "stale"
              (string-trim '(#\Newline)
                           (bash-output (format nil ". '~a'; image_stale \"$1\" && echo stale || echo fresh"
                                                (tools-script "inside.sh"))
                                        root))
              name))))))

(define-test (tools toolbox-asked-only-from-the-account-environment)
  ;; every script that starts toolbox refuses first when the environment is not the account's own, and finds a
  ;; container by its name as written; the guard tells each cause, and reads no variable's value as a name
  (let ((setup (tools-text "toolbox-setup.sh")))
    (true (< (search "own_environment_p || exit 1" setup) (search "toolbox " setup :start2 (search "set -e" setup))))
    (true (search "container_exists \"$name\"" setup))
    (false (search "grep -c" setup)))
  (let ((meaning (tools-text "meaning.py")))
    (true (< (search "own_environment_p" meaning) (search "\"toolbox\", \"run\"" meaning))))
  (false (search "env | grep" (tools-text "inside.sh")))
  (let ((said (bash-output (format nil "set -u; home=$(getent passwd \"$(id -un)\" | cut -d: -f6)
unset HOME XDG_RUNTIME_DIR XDG_DATA_HOME XDG_CONFIG_HOME
. '~a'; own_environment_p 2>&1; echo \"exit $?\"" (tools-script "inside.sh")))))
    (true (search "HOME is not set" said) "~a" said)
    (true (search "XDG_RUNTIME_DIR is not set" said) "~a" said)
    (false (search "unbound" said) "~a" said)
    (true (search "exit 1" said) "~a" said))
  (is string= (format nil "yes~%no~%")
      (bash-output (format nil ". '~a'
toolbox() { printf 'CONTAINER ID  CONTAINER NAME  CREATED  STATUS  IMAGE NAME\\n1  tuatara  now  running  f\\n'; }
container_exists tuatara && echo yes; container_exists tuat.ra && echo yes || echo no" (tools-script "inside.sh")))))

(define-test (tools podman-asked-only-from-the-account-environment)
  ;; the pinned containers of the AppImage and the packages are started by podman, which loses every running
  ;; container when its environment is not the account's own: refused before it is asked anything
  (with-test-directory (directory)
    (flet ((asked (environment)
             (let ((log (merge-pathnames "asked" directory)))
               (ignore-errors (delete-file log))
               (bash-output (format nil "home=$(getent passwd \"$(id -un)\" | cut -d: -f6)
export HOME=\"$home\" XDG_RUNTIME_DIR=/run/user/1; unset XDG_DATA_HOME XDG_CONFIG_HOME
~a
podman() { echo \"$*\" >> '~a'; return 1; }
. '~a'; pinned_container made image true" environment (uiop:native-namestring log) (tools-script "containers.sh")))
               (and (probe-file log) t))))
      (true (asked "") "podman is asked in the account's own environment")
      (false (asked "export HOME=/var/tmp/fence-home") "podman was asked in another home")
      (false (asked "export XDG_DATA_HOME=/var/tmp/fence-data") "podman was asked in another data directory")
      (false (asked "export CONTAINERS_STORAGE_CONF=/var/tmp/storage.conf")
             "podman was asked with a CONTAINERS_ variable"))))

(defun podman-processor ()
  "This machine's processor as podman's --arch names it: amd64, arm64 or as uname -m says."
  (let ((machine (string-trim '(#\Newline) (uiop:run-program '("uname" "-m") :output :string))))
    (cond ((string= machine "x86_64") "amd64") ((string= machine "aarch64") "arm64") (t machine))))

(define-test (tools pinned-container-is-this-machines-processor)
  ;; a digest names an image a processor; podman takes whichever copy its store holds unless --arch names one,
  ;; and a container made for another processor is made again
  (with-test-directory (directory)
    (let ((log (uiop:native-namestring (merge-pathnames "asked" directory)))
          (processor (podman-processor)))
      (flet ((asked (inspected)
               (ignore-errors (delete-file log))
               (bash-output (format nil "home=$(getent passwd \"$(id -un)\" | cut -d: -f6)
export HOME=\"$home\" XDG_RUNTIME_DIR=/run/user/1; unset XDG_DATA_HOME XDG_CONFIG_HOME
made=~:[1~;0~]
podman() { echo \"$*\" >> '~a'
  case \"$1 $2\" in
    'container exists') return $made ;;
    'container inspect') echo '~@[~a~]' ;;
    'rm -f') made=1 ;;
  esac; return 0; }
. '~a'; pinned_container made image true" inspected log inspected (tools-script "containers.sh")))
               (uiop:read-file-string log)))
        (let ((said (asked nil)))
          (true (search (format nil "run -d --name made --arch ~a " processor) said) "~a" said)
          (true (search (format nil "--label tuatara.arch=~a " processor) said) "~a" said))
        (let ((said (asked "image other")))
          (true (search "rm -f made" said) "~a" said)
          (true (search (format nil "--arch ~a " processor) said) "~a" said))
        (let ((said (asked (format nil "image ~a" processor))))
          (false (search "rm -f" said) "~a" said)
          (false (search "run -d" said) "~a" said))))))

(define-test (tools test-script-keeps-its-files-out-of-the-home)
  ;; the tests refuse scratch paths under the real home, so the suite runs with its temporary directory outside it
  (let ((text (tools-text "test.sh")))
    (true (search "TMPDIR=\"$tmp/\"" text))
    (true (< (search "tmp=/var/tmp/tuatara-work" text) (search "sbcl" text :start2 (search "tmp=/var/tmp" text)))))
  ;; and that directory, in a place every account may write in, is taken only as this account's alone
  (let ((text (tools-text "test.sh")))
    (true (search "private_directory \"$1\"' private \"$tmp\"" text) "~a" text)
    (false (search "mkdir -p \"$tmp\"" text))))

(define-test (tools grammar-source-check-shows-answers-as-fetch-does)
  ;; one function shows what a host sent (fetch.sh's), the check making each answer one line of it
  (let ((text (tools-text "check-grammar-sources.sh")))
    (false (search "tr '\\000-\\037" text))
    (true (search "| shown --one-line" text)))
  (is string= (format nil "x?y?[1m~%")
      (bash-output (format nil ". '~a'; printf 'x\\ny\\033[1m' | shown --one-line; echo" (tools-script "fetch.sh")))))

(define-test (tools names-this-machine-reads-every-file-given)
  ;; the check that nothing published names this machine looks in every file it is given at once, and takes a
  ;; file it cannot read as one that names it
  (with-test-directory (directory)
    (let ((clean (uiop:native-namestring (write-test-file directory "clean" "nothing here")))
          (named (uiop:native-namestring (write-test-file directory "named" "built in /home/annt/src")))
          (gone (uiop:native-namestring (merge-pathnames "gone" directory))))
      (flet ((names-p (&rest files)
               (string= "yes" (string-trim '(#\Newline)
                                           (apply #'bash-output
                                                  (format nil "export HOME=/home/annt USER=annt; . '~a'
names_this_machine \"$@\" 2>/dev/null && echo yes || echo no" (tools-script "inside.sh"))
                                                  files)))))
        (false (names-p clean))
        (true (names-p clean named))
        (true (names-p clean gone))
        ;; more names than one command line holds (4 MB of them here): every file is still read
        (let ((list (write-test-file directory "many"
                                         (format nil "~{~a~%~}" (make-list 40000 :initial-element clean)))))
          (flet ((many-p (&rest more)
                   (string= "yes" (string-trim '(#\Newline)
                                               (apply #'bash-output
                                                      (format nil "export HOME=/home/annt USER=annt; . '~a'
mapfile -t files < \"$1\"; shift
names_this_machine \"$@\" \"${files[@]}\" 2>/dev/null && echo yes || echo no" (tools-script "inside.sh"))
                                                      (uiop:native-namestring list) more)))))
            (false (many-p))
            (true (many-p named)))))
      ;; a grep that fails is no proof of a clean file
      (let ((bin (uiop:native-namestring (ensure-directories-exist (merge-pathnames "bin/" directory)))))
        (with-open-file (o (concatenate 'string bin "grep") :direction :output :if-exists :supersede)
          (format o "#!/bin/sh~%exit 2~%"))
        (uiop:run-program (list "chmod" "+x" (concatenate 'string bin "grep")))
        (is string= "yes"
            (string-trim '(#\Newline)
                         (bash-output (format nil "export HOME=/home/annt USER=annt PATH='~a':$PATH; . '~a'
names_this_machine \"$1\" 2>/dev/null && echo yes || echo no" bin (tools-script "inside.sh"))
                                      clean))))))
  (let ((release (tools-text "release.sh")))
    (false (search "while IFS= read -r -d '' file" release))
    (true (search "names_this_machine \"${given[@]}\"" release))))

(define-test (tools release-stamp-holds-its-own-script)
  ;; the release's stamp changes with each file it is made of and with SBCL's version, and a file that cannot be
  ;; read fails it; release.sh reads its own file by its place in the tree, whatever directory it was started from
  (with-test-directory (directory)
    (write-test-file directory "a" "first")
    (write-test-file directory "b" "second")
    (flet ((stamp (version &rest files)
             (multiple-value-bind (out error code)
                 (uiop:run-program (list* "env" (format nil "FAKE_SBCL=~a" version)
                                          "bash" "-c" (format nil ". '~a'
inside() { echo \"sbcl $FAKE_SBCL\"; }
stamp_of \"$@\"" (tools-script "inside.sh"))
                                          "_" files)
                                   :directory directory :output :string :error-output :string
                                   :ignore-error-status t)
               (declare (ignore error))
               (values (string-trim '(#\Newline) out) code))))
      (multiple-value-bind (stamp code) (stamp "2.5" "a" "b")
        (is = 0 code)
        (is = 16 (length stamp))
        (is string= stamp (stamp "2.5" "a" "b"))
        (false (string= stamp (stamp "2.6" "a" "b")))
        (false (string= stamp (stamp "2.5" "b" "a")))
        (write-test-file directory "b" "changed")
        (false (string= stamp (stamp "2.5" "a" "b"))))
      (multiple-value-bind (stamp code) (stamp "2.5" "a" "gone")
        (is = 1 code)
        (is string= "" stamp))))
  (let ((release (tools-text "release.sh")))
    (false (search "cat \"$0\"" release))
    (true (search "stamp_of tools/release.sh" release))))

(define-test (tools install-desktop-refuses-an-unknown-option)
  ;; tools/install-desktop.sh takes --remove alone, --appimage with its file, or nothing; anything else is refused
  ;; before anything is written, and an AppImage is an ELF program with its mark
  (with-test-directory (directory)
    (let ((home (uiop:native-namestring (ensure-directories-exist (merge-pathnames "home/" directory)))))
      (flet ((run (&rest arguments)
               (multiple-value-bind (out error code)
                   (uiop:run-program (list* "env" "-i" "PATH=/usr/bin:/bin" (format nil "HOME=~a" home)
                                            "bash" (tools-script "install-desktop.sh") arguments)
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore out))
                 (values code error)))
             (octets (path octets)
               (with-open-file (o (merge-pathnames path directory) :direction :output :if-exists :supersede
                                                                   :element-type '(unsigned-byte 8))
                 (write-sequence octets o))
               (uiop:native-namestring (merge-pathnames path directory))))
        (dolist (arguments '(("--bogus") ("--remove" "extra") ("--appimage") ("--appimage" "a" "b") ("-h")))
          (multiple-value-bind (code error) (apply #'run arguments)
            (is = 2 code "~a: ~a" arguments error)
            (true (or (search "is not an option of tools/install-desktop.sh" error)
                      (search "--appimage needs the AppImage file" error))
                  "~a: ~a" arguments error)))
        ;; a file with the AppImage mark but no ELF magic, and an ELF program with no mark, are no AppImage
        (let ((marked (octets "marked" (concatenate '(vector (unsigned-byte 8))
                                                    (make-array 8 :initial-element 0) #(#x41 #x49 #x02))))
              (elf (octets "elf" (concatenate '(vector (unsigned-byte 8)) #(#x7f #x45 #x4c #x46)
                                              (make-array 12 :initial-element 0)))))
          (dolist (file (list marked elf))
            (multiple-value-bind (code error) (run "--appimage" file)
              (is = 1 code "~a" error)
              (true (search "is no AppImage" error) "~a" error))))
        (is equal '() (directory (merge-pathnames "**/*.*" home)))))))

(define-test (tools gui-run-on-the-host-only-with-gtk)
  ;; the window runs on the host only when GTK 4 is there, which ldd cannot see, the program loading it later;
  ;; the terminal needs ncurses
  (flet ((needed (&rest arguments)
           (string-trim '(#\Newline)
                        (apply #'bash-output (format nil ". '~a'; needed_library \"$@\"" (tools-script "inside.sh"))
                               arguments))))
    (is string= "libncursesw.so.6" (needed))
    (is string= "libncursesw.so.6" (needed "a.txt" "--client"))
    (is string= "libgtk-4.so.1" (needed "--gui"))
    (is string= "libgtk-4.so.1" (needed "a.txt" "--gui" "b.txt")))
  (true (search "needed_library \"$@\"" (tools-text "tuatara-tui.sh"))))

(define-test (tools meaning-asks-its-server-without-a-proxy)
  ;; the embedding server on this machine is asked directly, never through a proxy the environment names
  (is string= (format nil "False~%")
      (uiop:run-program (list "env" "http_proxy=http://proxy.invalid:3128" "python3" "-I" "-c"
                              (format nil "import sys; sys.path.insert(0, '~a'); import meaning; ~
                                           print(any(getattr(h, 'proxies', None) for h in meaning.LOCAL.handlers))"
                                      (string-right-trim "/" (tools-script ""))))
                        :output :string)))

(define-test (tools lisp-archives-found-by-their-file-name)
  ;; an archive the list names is fetched by the name its address ends in, whatever the index gives as its prefix,
  ;; and the test libraries are listed with the rest, checked before the tests load
  (with-test-directory (directory)
    (multiple-value-bind (script quicklisp) (archive-check-tree directory)
      (let ((fakes (uiop:native-namestring (merge-pathnames "fakes/" directory)))
            (index "proj https://example.org/proj-1.tgz 3 900150983cd24fb0d6963f7d28e17f72 0 proj-other"))
        (write-test-file directory "fakes/curl"
                         "#!/bin/sh
while [ $# -gt 0 ]; do case \"$1\" in -o) out=$2; shift 2 ;; *) shift ;; esac; done
printf abc > \"$out\"
")
        (uiop:run-program (list "chmod" "+x" (concatenate 'string fakes "curl")))
        (write-test-file directory "ql/dists/quicklisp/releases.txt" (format nil "~a~%" index))
        (with-open-file (o (merge-pathnames "tools/lisp-archives.sha256" directory) :direction :output
                                                                                   :if-exists :supersede)
          (format o "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad  proj-1.tgz~%"))
        (multiple-value-bind (out error code)
            (uiop:run-program (list "env" (format nil "PATH=~a:/usr/bin:/bin" (string-right-trim "/" fakes))
                                    "bash" script "fetch" quicklisp)
                              :output :string :error-output :string :ignore-error-status t)
          (declare (ignore out))
          (is = 0 code "~a" error)
          (true (probe-file (merge-pathnames "ql/dists/quicklisp/archives/proj-1.tgz" directory)))))))
  (let ((list (uiop:read-file-string (tools-script "lisp-archives.sha256"))))
    (dolist (archive '("parachute-" "documentation-utils-" "form-fiddle-" "trivial-custom-debugger-"
                       "trivial-indent-"))
      (true (search (concatenate 'string "  " archive) list) archive)))
  (let ((test (tools-text "test.sh")))
    (true (< (search "tools/lisp-archives.sh check" test) (search "sbcl" test)))))

(define-test (tools licence-files-found-one-way)
  ;; the files that are a licence are found by one function: LICENSE, LICENCE, COPYING, COPYRIGHT, UNLICENSE and
  ;; the texts of LICENSES/, for the grammars, the Lisp libraries and the generator of the manifest alike
  (with-test-directory (directory)
    (dolist (name '("LICENSE-MIT" "licence.txt" "COPYING" "COPYRIGHT" "UNLICENSE" "LICENSES/MIT.txt" "README"))
      (write-test-file directory (format nil "lib/~a" name) "x"))
    (is equal '("COPYING" "COPYRIGHT" "LICENSE-MIT" "LICENSES/MIT.txt" "UNLICENSE" "licence.txt")
        (let ((lib (uiop:native-namestring (merge-pathnames "lib/" directory))))
          (mapcar (lambda (line) (subseq line (length lib)))
                  (uiop:split-string (string-trim '(#\Newline)
                                                  (uiop:run-program (list "bash" (tools-script "licence-names.sh")
                                                                          "--files" (string-right-trim "/" lib))
                                                                    :output :string))
                                     :separator '(#\Newline)))))
    (dolist (script '("grammars-inside.sh" "release.sh"))
      (true (search "licence-names.sh" (tools-text script)) script)
      (true (search " --copy " (tools-text script)) script)
      (false (search "-iregex" (tools-text script)) script))
    (true (search "--files" (uiop:read-file-string (asdf:system-relative-pathname :tuatara
                                                                                  "tools/languages/licenses.py"))))))

(define-test (tools line-check-reads-scripts-without-an-ending)
  ;; a tracked script with no ending is held to the code column, and a character drawn wide counts two columns
  (with-test-directory (directory)
    (let ((root (uiop:native-namestring (merge-pathnames "repo/" directory))))
      (write-test-file directory "repo/hook" (format nil "#!/bin/sh~%echo ~a~%" (make-string 130 :initial-element #\a)))
      (write-test-file directory "repo/notes.org" (format nil "~a~%" (make-string 50 :initial-element (code-char #x6587))))
      (write-test-file directory "repo/LICENSE" (format nil "~a~%" (make-string 130 :initial-element #\b)))
      (uiop:run-program (list "git" "-C" root "init" "-q"))
      (uiop:run-program (list "git" "-C" root "add" "hook" "notes.org" "LICENSE"))
      (let ((out (uiop:run-program (list "python3" "-I" (tools-script "line-check.py") root) :output :string)))
        (true (search "hook:2: 135" out) "~a" out)
        (true (search "notes.org:1: 100" out) "~a" out)
        (false (search "LICENSE" out) "~a" out)))))

(define-test (tools package-reaches-own-package-from-code)
  ;; a file's own package is the one its first IN-PACKAGE form in code names, not one a comment or a docstring shows
  (with-test-directory (directory)
    (write-test-file directory "r/a.lisp"
                     (format nil ";;;; shown as (in-package #:other) in a comment~%(in-package #:one)~%~
                                  (one::x other::y)~%"))
    (uiop:run-program (list "bash" "-c"
                            (concatenate 'string "cd \"$1\" && git init -q && git add . && "
                                         "git -c user.name=t -c user.email=t@example.invalid commit -q -m x")
                            "_" (uiop:native-namestring (merge-pathnames "r/" directory))))
    (let ((out (run-python-tool "package-reaches.py" (uiop:native-namestring (merge-pathnames "r/" directory)))))
      (false (search "one::x" out) "~a" out)
      (true (search "other::y" out) "~a" out))))

(define-test (tools language-generators-check-what-they-take)
  ;; the manifest's licence column takes only an SPDX expression from a repository's metadata, and is written whole
  ;; or not at all; possible-copies.py runs nothing on import and says what an option without its number lacks
  (is string= (format nil "MIT None None~%")
      (uiop:run-program (list "python3" "-I" "-c"
                              (format nil "import sys; sys.path.insert(0, '~a'); import licenses; ~
                                           print(licenses.spdx_or_none('MIT'), licenses.spdx_or_none('MIT\\tGPL'), ~
                                           licenses.spdx_or_none('MIT\\nx'))"
                                      (tools-script "languages")))
                        :output :string))
  (true (search "os.replace(path + \".part\", path)"
                (uiop:read-file-string (asdf:system-relative-pathname :tuatara "tools/languages/licenses.py"))))
  (is string= ""
      (uiop:run-program (list "python3" "-I" "-c"
                              (format nil "import importlib.util, sys; ~
                                           spec = importlib.util.spec_from_file_location('copies', '~a'); ~
                                           spec.loader.exec_module(importlib.util.module_from_spec(spec))"
                                      (tools-script "possible-copies.py")))
                        :output :string))
  (multiple-value-bind (out error code)
      (uiop:run-program (list "python3" "-I" (tools-script "possible-copies.py") "--alike-meaning" "--top")
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore out))
    (is = 1 code)
    (true (search "--top needs a number" error) "~a" error)
    (false (search "Traceback" error) "~a" error)))

(define-test (tools fuzz-options-need-their-values)
  ;; an option of tools/fuzz-lisp.sh given without its value is said so, with the usage, before anything runs
  (multiple-value-bind (out error code)
      (uiop:run-program (list "bash" (tools-script "fuzz-lisp.sh") "pdf" "-n")
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore out))
    (is = 2 code)
    (true (search "-n needs a value" error) "~a" error)
    (false (search "unbound" error) "~a" error)))

(define-test (tools fuzzers-share-their-spoiling-and-rounds)
  ;; the ways of spoiling every fuzzer has, and the run of rounds with its deadline, heap test and last line, are
  ;; written once, in tools/fuzz-common.lisp
  (dolist (fuzzer '("fuzz-pdf.lisp" "fuzz-remote.lisp" "fuzz-sftp.lisp" "fuzz-terminal.lisp"))
    (let ((text (tools-text fuzzer)))
      (true (search "(spoil-octets" text) fuzzer)
      (true (search "(run-rounds" text) fuzzer)
      (false (search "(defun pick" text) fuzzer)
      (false (search "(random 256 *random*)" text) fuzzer)
      ;; a reader held to the deadline and the heap cap, and said by name, one way for every fuzzer
      (false (search "(define-condition fuzz-failure" text) fuzzer)))
  (false (search "with-timeout" (tools-text "fuzz-pdf.lisp"))))

(define-test (tools manual-scripts-take-the-package-from-where-they-start)
  ;; a package's directory is read from the directory the script is started in, and reaches Lisp through the
  ;; environment, never written into a form
  (dolist (script '("manual-html.sh" "manual-tables.sh" "manual-publish.sh"))
    (let ((text (tools-text script)))
      (true (< (search "package=" text) (search "cd \"$(dirname \"$0\")/..\"" text)) script)
      (false (search "#p\\\"" text) script)))
  (false (search "#p\\\"" (tools-text "manual-pdf.sh")))
  (false (search "#p\\\"" (tools-text "inside.sh")))
  (true (search "--no-checkout" (tools-text "manual-publish.sh")))
  (if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
      (multiple-value-bind (output error code)
          (uiop:run-program (list "env" "TUATARA_PACKAGE=/tmp/a*b[c]\"d" (namestring sb-ext:*runtime-pathname*)
                                  "--non-interactive" "--no-userinit" "--no-sysinit"
                                  "--load" (tools-script "this-tree.lisp")
                                  "--eval" "(let ((d (tuatara.this-tree:environment-directory \"TUATARA_PACKAGE\")))
                                              (format t \"~a ~a~%\" (uiop:native-namestring d) (wild-pathname-p d)))")
                            :output :string :error-output :string :ignore-error-status t)
        (is eql 0 code "~a" error)
        (true (search "/tmp/a*b[c]\"d/ NIL" output) "~a" output))
      (skip "the tools run in SBCL, not in Tuatara's own program" (true t))))

(define-test (tools commit-message-hook)
  ;; the commit-msg hook leaves out what git commit -v puts below its scissors line, counts columns as
  ;; tools/line-check.py does (a wide character two, a combining mark none), refuses to sign off without a name and
  ;; address (from the configuration or the environment), and the hooks run from tools/git-hooks itself
  (with-test-directory (directory)
    (let ((repo (uiop:native-namestring (merge-pathnames "repo/" directory))))
      (uiop:run-program (list "git" "init" "-q" repo))
      (flet ((run (text &rest environment)
               (with-open-file (o (concatenate 'string repo "msg") :direction :output :if-exists :supersede
                                                                   :external-format :utf-8)
                 (write-string text o))
               (multiple-value-bind (out error code)
                   (uiop:run-program (list* "env" "GIT_CONFIG_NOSYSTEM=1" (format nil "HOME=~a" repo)
                                            (format nil "XDG_CONFIG_HOME=~a" repo) "GIT_CONFIG_GLOBAL=/dev/null"
                                            (append environment
                                                    (list "sh" (tools-script "git-hooks/commit-msg") "msg")))
                                     :directory repo :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore out))
                 (values error code (uiop:read-file-string (concatenate 'string repo "msg") :external-format :utf-8)))))
        (multiple-value-bind (said code) (run (format nil "Subject~%~%Body~%"))
          (is = 1 code)
          (true (search "user.name and user.email" said) "~a" said))
        ;; the identity git takes from the environment signs the message off
        (multiple-value-bind (said code message)
            (run (format nil "Subject~%~%Body~%") "GIT_COMMITTER_NAME=Kim Lee"
                 "GIT_COMMITTER_EMAIL=kim@example.invalid")
          (is = 0 code)
          (is string= "" said)
          (true (search "Signed-off-by: Kim Lee <kim@example.invalid>" message) "~a" message))
        (uiop:run-program (list "git" "-C" repo "config" "user.name" "T"))
        (uiop:run-program (list "git" "-C" repo "config" "user.email" "t@example.invalid"))
        (is string= "" (run (format nil "Subject~%~%~a~%# ------------------------ >8 ------------------------~%~a~%"
                                    (make-string 72 :initial-element (code-char #x101))
                                    (make-string 101 :initial-element #\x))))
        ;; a wide character takes two columns, a combining mark none
        (let ((said (run (format nil "Subject~%~%~a~%~a~%" (make-string 37 :initial-element (code-char #x8868))
                                 (apply #'concatenate 'string
                                        (loop repeat 72 collect (coerce (list #\e (code-char #x301)) 'string)))))))
          (true (search "line 3 is 74 columns" said) "~a" said)
          (false (search "line 4" said) "~a" said)))))
  (let ((hacking (uiop:read-file-string (asdf:system-relative-pathname :tuatara "HACKING.org"))))
    (true (search "git config core.hooksPath tools/git-hooks" hacking))
    (true (search "commit there with =--no-verify=" hacking))
    (false (search "cp tools/git-hooks" hacking))))

(define-test (tools fuzzers-say-their-usage-for-an-option-without-its-value)
  ;; -n or --seed last on the command line, its value left out, is answered with the usage line, not a shell error
  (dolist (line '(("fuzz-helper.sh" "-n") ("fuzz-helper.sh" "--seed") ("fuzz-grammars.sh" "-n")
                  ("fuzz-grammars.sh" "--hostile" "--seed")))
    (multiple-value-bind (out error status)
        (uiop:run-program (list* "bash" (tools-script (first line)) (rest line))
                          :output :string :error-output :string :ignore-error-status t)
      (declare (ignore out))
      (is = 2 status "~a" line)
      (true (search "Usage: tools/" error) "~a: ~a" line error)
      (false (search "unbound variable" error) "~a: ~a" line error))))

(define-test (tools fuzzers-refuse-no-rounds)
  ;; a run of no rounds, or of a number that is none, would find nothing and pass: refused before anything is built
  (dolist (line '(("fuzz-helper.sh" "-n" "0") ("fuzz-helper.sh" "-n" "many") ("fuzz-grammars.sh" "-n" "0")
                  ("fuzz-grammars.sh" "--hostile" "-n" "many") ("fuzz-lisp.sh" "pdf" "-n" "00")))
    (multiple-value-bind (out error status)
        (uiop:run-program (list* "bash" (tools-script (first line)) (rest line))
                          :output :string :error-output :string :ignore-error-status t)
      (declare (ignore out))
      (is = 2 status "~a" line)
      (true (search "Usage: tools/" error) "~a: ~a" line error))))

(define-test (tools report-over-no-file-fails)
  ;; a report given a repository that holds no file of its kind says so and fails, rather than counting nothing
  (with-test-directory (directory)
    (write-test-file directory "r/picture.png" "")
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory))))
      (uiop:run-program (list "git" "init" "-q" r))
      (uiop:run-program (list "git" "-C" r "add" "-A"))
      (dolist (tool '("line-check.py" "package-reaches.py"))
        (multiple-value-bind (out error status)
            (uiop:run-program (list "python3" "-I" (tools-script tool) r)
                              :output :string :error-output :string :ignore-error-status t)
          (declare (ignore out))
          (is = 2 status "~a" tool)
          (true (search "no file to look at" error) "~a: ~a" tool error))))))

(define-test (tools release-compiler-mended-and-pinned)
  ;; the SBCL releases are built with holds the mends of its heap corruption faults (2.6.11 the last of them), and
  ;; its address, the directory it is built in and what the weekly check compares are all the one version
  (let* ((setup (tools-text "ci-setup.sh"))
         (version (aref (nth-value 1 (cl-ppcre:scan-to-strings "(?m)^sbcl_version=([0-9.]+)$" setup)) 0)))
    (true (uiop:version<= "2.6.11" version) version)
    (is = 1 (length (cl-ppcre:all-matches-as-strings (cl-ppcre:quote-meta-chars version)
                                                     (cl-ppcre:regex-replace-all "(?m)^ *#.*$" setup ""))))
    (is string= (format nil "https://downloads.sourceforge.net/project/sbcl/sbcl/~a/sbcl-~:*~a-source.tar.bz2~%~:*~a~%"
                        version)
        (bash-output "eval \"$(grep -E '^sbcl_(version|url)=' \"$1\")\"; echo \"$sbcl_url\"
root=\"${1%/tools/*}\"; eval \"$(grep '^sbcl_ci_pinned=' \"$2\")\"; echo \"$sbcl_ci_pinned\""
                     (tools-script "ci-setup.sh") (tools-script "check-updates.sh")))))

(define-test (tools csvdt-of-the-toolbox-checked-for-updates)
  ;; the csvdt the development container installs is pinned once, and the weekly check reads that pin and compares
  ;; it with the newest release, so a release the package moves to is not missed there
  (let ((setup (tools-text "toolbox-setup.sh")))
    (is = 1 (length (cl-ppcre:all-matches-as-strings "(?m)^csvdt_version=" setup)))
    (is string= (format nil "~a~%" (aref (nth-value 1 (cl-ppcre:scan-to-strings "(?m)^csvdt_version=(\\S+)$" setup)) 0))
        (bash-output "root=\"${1%/tools/*}\"; eval \"$(grep '^csvdt_pinned=' \"$1\")\"; echo \"$csvdt_pinned\""
                     (tools-script "check-updates.sh")))
    (true (search "version_line \"csvdt (toolbox)\" \"$csvdt_pinned\" \"$csvdt_newest\"" (tools-text "check-updates.sh")))))

(define-test (tools lisp-archives-stop-without-their-list)
  ;; a list that is missing, empty or of comments alone lets no library through: neither check nor fetch passes,
  ;; and no check is recorded as passed
  (with-test-directory (directory)
    (multiple-value-bind (script quicklisp) (archive-check-tree directory)
      (write-test-file directory "ql/dists/quicklisp/releases.txt" (format nil "# made up~%"))
      (let ((list (merge-pathnames "tools/lisp-archives.sha256" directory)))
        (flet ((refused-p (command)
                 (multiple-value-bind (out error code)
                     (uiop:run-program (list "bash" script command quicklisp)
                                       :output :string :error-output :string :ignore-error-status t)
                   (declare (ignore out))
                   (and (= code 1) (search "names no archive" error)))))
          (dolist (text (list nil "" (format nil "# comments alone~%~%")))
            (if text
                (write-test-file directory "tools/lisp-archives.sha256" text)
                (delete-file list))
            (true (refused-p "check") "check with ~s" text)
            (true (refused-p "fetch") "fetch with ~s" text)
            (false (probe-file (format nil "~a/dists/quicklisp/.checked" quicklisp)))))))))

(define-test (tools lisp-library-of-another-version-found-by-its-project)
  ;; a library installed as another version than the list's is refused however its archive is named: by the project
  ;; the index gives, and without one by the name less its version
  (with-test-directory (directory)
    (flet ((checked (index)
             (bash-output
              "cd \"$1\" && rm -rf tools ql && mkdir -p tools ql/dists/quicklisp/archives
mkdir -p ql/dists/quicklisp/installed/releases && cp \"$2\" \"$3\" tools/
for name in one-v1.2 release-two-3.0rc1; do
  echo x > ql/dists/quicklisp/archives/$name.tgz
  (cd ql/dists/quicklisp/archives && sha256sum $name.tgz) >> tools/lisp-archives.sha256
done
for name in one two; do
  echo \"dists/quicklisp/software/$name-0.9/\" > ql/dists/quicklisp/installed/releases/$name.txt
done
[ -z \"$4\" ] || printf '%s\\n' \"one http://x/one-v1.2.tgz 1\" \"two http://x/release-two-3.0rc1.tgz 1\" \\
  > ql/dists/quicklisp/releases.txt
bash tools/lisp-archives.sh check \"$PWD/ql\" 2>&1; echo \"status $?\""
              (uiop:native-namestring directory) (tools-script "lisp-archives.sh") (tools-script "fetch.sh") index)))
      (let ((said (checked "index")))
        (true (search "has installed one as" said) "~a" said)
        (true (search "has installed two as" said) "~a" said)
        (true (search "status 1" said)))
      (let ((said (checked "")))
        (true (search "has installed one as" said) "~a" said)
        (true (search "status 1" said))))))

(define-test (tools quicklisp-named-is-the-one-used)
  ;; a QUICKLISP_SETUP that names no file stops the scripts and Lisp alike, rather than another Quicklisp of the
  ;; machine being used without a word
  (with-test-directory (directory)
    (let* ((home (uiop:native-namestring directory))
           (environment (list "env" (format nil "HOME=~a" home) (format nil "QUICKLISP_SETUP=~agone/setup.lisp" home))))
      (write-test-file directory "quicklisp/setup.lisp" "(print :another-quicklisp)")
      (flet ((run (&rest command)
               (multiple-value-bind (out error code)
                   (uiop:run-program (append environment command) :output :string :error-output :string
                                                                  :ignore-error-status t)
                 (values (format nil "~a~a" out error) code))))
        (multiple-value-bind (said code) (run "bash" "-c" (format nil ". '~a'; quicklisp_setup" (tools-script "fetch.sh")))
          (is = 1 code)
          (true (search "gone/setup.lisp, which is not there" said) "~a" said))
        (when (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
          (multiple-value-bind (said code)
              (run (namestring sb-ext:*runtime-pathname*) "--non-interactive" "--no-userinit" "--no-sysinit"
                   "--load" (tools-script "quicklisp.lisp"))
            (isnt = 0 code)
            (true (search "gone/setup.lisp, which is not there" said) "~a" said)
            (false (search "ANOTHER-QUICKLISP" said))))))))

(define-test (tools grammar-built-again-for-what-generates-it)
  ;; a grammar's library is built again when the directory of its repository it is in moves, and, for one whose
  ;; patch changes its grammar.js, when the tree-sitter program or a grammar its grammar.js requires moves; nothing
  ;; to hash is no hash, and a patch to the grammar.js of a grammar in a directory of its repository is refused
  (with-test-directory (directory)
    (dolist (file '("grammar-build.sh" "fetch.sh"))
      (write-test-file directory (format nil "tools/~a" file) (tools-text file)))
    (write-test-file directory "syntax/safe-ctype.h" "")
    (write-test-file directory "syntax/counted-memory.h" "")
    (write-test-file directory "syntax/patches/g.patch"
                     (format nil "diff --git a/grammar.js b/grammar.js~%--- a/grammar.js~%+++ b/grammar.js~%"))
    (write-test-file directory "syntax/patches/plain.patch"
                     (format nil "diff --git a/src/scanner.c b/src/scanner.c~%"))
    (write-test-file directory "build/tools/tree-sitter.sha256" (format nil "aaaa~%"))
    (flet ((manifest (required-commit)
             (write-test-file directory "syntax/grammars.tsv"
                              (format nil "g	https://example.org/g	c1	MIT~%~
                                           g/node_modules/r	https://example.org/r	~a	MIT~%~
                                           plain	https://example.org/p	c2	MIT~%" required-commit)))
           (run (script)
             (uiop:run-program (list "bash" "-c" (format nil ". tools/grammar-build.sh~%~a" script))
                               :directory directory :output :string :error-output :output :ignore-error-status t))
           (stamp (name subpath)
             (uiop:run-program (list "bash" "-c" ". tools/grammar-build.sh
grammar_stamp \"$PWD\" \"$1\" c1 \"$2\" \"$PWD/build/tools/tree-sitter\"" "_" name subpath)
                               :directory directory :output :string)))
      (manifest "r1")
      (let ((first (stamp "g" "")) (plain (stamp "plain" "")))
        (isnt string= first (stamp "g" "sub") "the directory in the repository")
        (manifest "r2")
        (isnt string= first (stamp "g" "") "a grammar its grammar.js requires")
        (manifest "r1")
        (is string= first (stamp "g" ""))
        (write-test-file directory "build/tools/tree-sitter.sha256" (format nil "bbbb~%"))
        (isnt string= first (stamp "g" "") "the tree-sitter program")
        (is string= plain (stamp "plain" "") "a patch to its scanner alone"))
      (is string= (format nil "status 1~%")
          (run "grammar_inputs_hash \"$PWD\" \"$PWD/nosuch\"; echo \"status $?\""))
      (let ((said (run "prepare_grammar \"$PWD\" g sub \"$PWD/build/tools/tree-sitter\"; echo \"status $?\"")))
        (true (search "is in sub of its repository" said) "~a" said)
        (true (search "status 1" said) "~a" said)))))

(define-test (tools licence-names-a-notice-is-no-text)
  ;; a file that only says a work is under the Mozilla Public License, CC0 or the Artistic License names it and
  ;; holds no text of it, so the grammar must carry the text beside it
  (with-test-directory (directory)
    (loop for (name words) in '(("MPL-2.0" "This file is licensed under the Mozilla Public License, version 2.0.")
                                ("CC0-1.0" "Released under CC0 1.0 Universal.")
                                ("Artistic-2.0" "You may use this under The Artistic License 2.0."))
          do (let ((file (uiop:native-namestring (write-test-file directory name words))))
               (is string= (format nil "~a~%" name) (nth-value 1 (licence-names-of file)))
               (is string= (format nil "~a~%" name) (nth-value 1 (licence-names-of "--untexted" file)))))))

(define-test (tools possible-copies-reads-any-file-name)
  ;; the definitions a change adds are read from a file whose name has a space or a letter past ASCII, tracked or
  ;; not, as from any other
  (with-test-directory (directory)
    (write-test-file directory "r/lisp/kö.lisp" (format nil "(in-package #:one)~%"))
    (let ((r (uiop:native-namestring (merge-pathnames "r/" directory))))
      (uiop:run-program (list "bash" "-c" "cd \"$1\" && git init -q && git add . &&
                                           git -c user.name=t -c user.email=t@example.invalid commit -q -m x"
                              "_" r))
      (write-test-file directory "r/lisp/kö.lisp"
                       (format nil "(in-package #:one)~%(defun tracked-two (x)~%  \"Do it.\"~%  x)~%"))
      (write-test-file directory "r/lisp/a b.lisp"
                       (format nil "(in-package #:one)~%(defun spaced-one (y)~%  \"Do it.\"~%  y)~%"))
      (let ((out (uiop:run-program
                  (list "python3" "-I" "-c" "import importlib.util, sys
spec = importlib.util.spec_from_file_location('copies', sys.argv[1])
copies = importlib.util.module_from_spec(spec)
spec.loader.exec_module(copies)
for path, name, _ in copies.added_definitions('HEAD', None):
    print(path, name)" (tools-script "possible-copies.py"))
                  :directory r :output :string :error-output :output :ignore-error-status t)))
        (true (search "lisp/a b.lisp spaced-one" out) "~a" out)
        (true (search "lisp/kö.lisp tracked-two" out) "~a" out)))))

(define-test (tools release-checks-each-name-once-and-each-library-file)
  ;; a name of this machine given twice (a host name and its full one alike) is looked for and said once; the
  ;; terminal library is up to date only with every file a release takes from it there; a fuzzing run is refused
  ;; a count, seed or deadline that is no whole number
  (with-test-directory (directory)
    (let ((file (uiop:native-namestring (write-test-file directory "page" "served from kiwi-box"))))
      (let ((said (bash-output (format nil "export HOME=/home/annt USER=annt
hostname() { echo kiwi-box; }
. '~a'
names_this_machine \"$1\" 2>&1" (tools-script "inside.sh"))
                               file)))
        (is = 1 (cl-ppcre:count-matches "names kiwi-box" said) "~a" said)
        (true (search "on 1 lines" said) "~a" said))))
  (with-test-directory (directory)
    (let ((root (string-right-trim "/" (uiop:native-namestring directory))))
      (write-test-file directory "tools/terminal-library.sh" (tools-text "terminal-library.sh"))
      (write-test-file directory "tools/fetch.sh" (tools-text "fetch.sh"))
      (write-test-file directory "lisp/terminal/library.pin" (format nil "repository	x~%commit	y~%zig	99.0.0~%"))
      (write-test-file directory "lisp/terminal/layout.c" "")
      (write-test-file directory "lisp/terminal/shim.c" "")
      (dolist (made '("libghostty-vt.so" "libtuatara-terminal.so" "layout.sexp" "LICENSE-ghostty"
                      "licenses/licenses.tsv"))
        (write-test-file directory (format nil "build/terminal/~a" made) ""))
      (flet ((status (&rest arguments)
               (nth-value 2 (uiop:run-program (list* "env" "PATH=/nonexistent:/usr/bin:/bin" "bash"
                                                      (format nil "~a/tools/terminal-library.sh" root) arguments)
                                                :output :string :error-output :string :ignore-error-status t))))
        (write-test-file directory "build/terminal/.built-from"
                         (uiop:run-program (list "bash" (format nil "~a/tools/terminal-library.sh" root) "--stamp")
                                           :output :string))
        (is = 0 (status))
        (delete-file (merge-pathnames "build/terminal/libtuatara-terminal.so" directory))
        (isnt = 0 (status)))))
  (dolist (arguments '(("--seed" "abc") ("-n" "20k") ("--deadline" "x")))
    (multiple-value-bind (out error code)
        (uiop:run-program (list* "bash" (tools-script "fuzz-lisp.sh") "pdf" arguments)
                          :output :string :error-output :string :ignore-error-status t)
      (declare (ignore out))
      (is = 2 code "~a" arguments)
      (true (search "takes a whole number" error) "~a" error))))

(define-test (tools licence-files-copied-one-way)
  ;; the licence files of a grammar or a Lisp library are copied by one function, from the first of the directories
  ;; given that has any, which says what it copied; none in any copies nothing
  (with-test-directory (directory)
    (write-test-file directory "repo/LICENSE" "top")
    (write-test-file directory "repo/sub/COPYING" "sub")
    (write-test-file directory "repo/sub/LICENSES/MIT.txt" "mit")
    (write-test-file directory "repo/empty/README" "none")
    (let ((repo (uiop:native-namestring (merge-pathnames "repo/" directory)))
          (kept (uiop:native-namestring (merge-pathnames "kept" directory))))
      (flet ((copy (&rest places)
               (multiple-value-bind (out error code)
                   (uiop:run-program (list* "bash" (tools-script "licence-names.sh") "--copy" kept
                                            (mapcar (lambda (place) (concatenate 'string repo place)) places))
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore error))
                 (values code out))))
        (multiple-value-bind (code out) (copy "sub" ".")
          (is = 0 code)
          (is string= (format nil "~asub/COPYING~%~asub/LICENSES/MIT.txt~%" repo repo) out))
        (is string= "mit" (uiop:read-file-string (merge-pathnames "kept/MIT.txt" directory)))
        (false (probe-file (merge-pathnames "kept/LICENSE" directory)))
        (uiop:delete-directory-tree (merge-pathnames "kept/" directory) :validate t)
        (is = 0 (copy "empty" "."))
        (is string= "top" (uiop:read-file-string (merge-pathnames "kept/LICENSE" directory)))
        (uiop:delete-directory-tree (merge-pathnames "kept/" directory) :validate t)
        (is = 1 (copy "empty"))
        (false (probe-file (merge-pathnames "kept/" directory)))))))

(define-test (tools packaging-made-one-way)
  ;; Tuatara's packages and those of a package's own program are made by the functions of tools/packaging.sh: each
  ;; script gives the text of a spec, a control file or a PKGBUILD, and the frame around it is added there, the same
  ;; for all; a package whose check fails stops the run
  (with-test-directory (directory)
    (let* ((root (uiop:native-namestring directory))
           (log (bash-output "set -u
. \"$1\"
own_environment_p() { true; }
log=\"$2/log\"
podman() {
  echo \"podman $*\" >> \"$log\"
  case \"$1\" in
    container) return 1 ;;
    exec) if [ \"$2\" = -i ]; then { echo '--- stdin'; cat; echo '--- end'; } >> \"$log\"; fi
          case \"$*\" in *'sh -c failing'*) return 1 ;; esac ;;
  esac
}
packager='Kea <kea@example.org>'
out=\"$2\"; stage=\"$2/stage\"; mkdir -p \"$stage\"; systems=()
packaging_machine kea.sh
echo \"systems ${systems[*]}\" >> \"$log\"
rpm_file=kea.rpm; deb_file=kea.deb; arch_file=kea.pkg.tar.zst
package_rpm kea <<<'Name: kea'
package_deb kea 'A note on the licences.' <<<'Package: kea'
package_arch kea <<<'pkgname=kea'
check_package kea fedora fedora-image 'install it' passing >> \"$log\"
check_package kea opensuse opensuse-image 'install it' passing >> \"$log\"
(check_package kea ubuntu ubuntu-image 'install it' failing) 2>> \"$log\"
echo \"stopped $?\" >> \"$log\"
cat \"$log\""
                              (tools-script "packaging.sh") root)))
      (flet ((has (text) (true (search text log) "~a~%in~%~a" text log)))
        (has (format nil "systems fedora ubuntu~:[~; opensuse arch~]~%"
                     (string= "x86_64" (uiop:run-program '("uname" "-m") :output '(:string :stripped t)))))
        (has (format nil "podman cp ~a/stage/. kea-package-fedora:/tmp/package/root" root))
        (has (format nil "--- stdin~%%global debug_package %{nil}~%%global __os_install_post %{nil}~%~
                          %global _build_id_links none~%Name: kea~%--- end~%"))
        (has "rpmbuild -bb --quiet --define _topdir /tmp/package/rpm /tmp/package/kea.spec")
        (has "\"$1/usr/share/licenses/$2/LICENSE\"; echo; cat; } > \"$1/usr/share/doc/$2/copyright\" _ /tmp/package/root kea")
        (has (format nil "--- stdin~%A note on the licences.~%--- end~%"))
        (has (format nil "--- stdin~%Package: kea~%--- end~%"))
        (has "dpkg-deb --root-owner-group -Zzstd --build /tmp/package/root /tmp/package/kea.deb")
        (has (format nil "--- stdin~%pkgname=kea~%options=('!strip' '!debug')~%~%package() {~%  ~
                          cp -a \"$startdir/root/.\" \"$pkgdir/\"~%}~%--- end~%"))
        (has "--env PACKAGER=Kea <kea@example.org> kea-package-arch makepkg --nodeps --noconfirm")
        (has (format nil "podman run -d --name kea-check-fedora --arch ~a "
                     (if (string= "x86_64" (uiop:run-program '("uname" "-m") :output '(:string :stripped t)))
                         "amd64" "arm64")))
        (has "sh -c cat > \"/tmp/package/$1.spec\" _ kea")
        (has "sh -c cat > \"$1/DEBIAN/control\" _ /tmp/package/root")
        (has "fedora: kea.rpm installs and runs")
        (has "opensuse: kea.rpm installs and runs")
        (has "ubuntu: kea.deb failed its check")
        (has "stopped 1")))))

(define-test (tools packaging-makes-each-package-once)
  ;; openSUSE takes Fedora's package: it is made when either is asked for, once when both are or one is named
  ;; twice, and told of once; the check is given every system
  (flet ((run (systems)
           (with-test-directory (directory)
             (bash-output ". \"$1\"
out=/out; stage=\"$2/stage\"; read -ra systems <<<\"$3\"
rpm_file=kea.rpm; deb_file=kea.deb; arch_file=kea.pkg.tar.zst
fedora() { echo 'made fedora'; }
ubuntu() { echo 'made ubuntu'; }
arch() { echo 'made arch'; }
opensuse() { echo 'made opensuse'; }
check_packages() { echo \"checked ${systems[*]}\"; }
packaging_run --check"
                          (tools-script "packaging.sh") (uiop:native-namestring directory) systems))))
    (loop for (systems . lines) in '(("opensuse" "made fedora" "checked opensuse" "/out/kea.rpm")
                                     ("opensuse fedora" "made fedora" "checked opensuse fedora" "/out/kea.rpm")
                                     ("ubuntu ubuntu" "made ubuntu" "checked ubuntu ubuntu" "/out/kea.deb")
                                     ("fedora ubuntu opensuse arch" "made fedora" "made ubuntu" "made arch"
                                      "checked fedora ubuntu opensuse arch" "/out/kea.rpm" "/out/kea.deb"
                                      "/out/kea.pkg.tar.zst"))
          do (is equal lines (uiop:split-string (string-right-trim '(#\Newline) (run systems))
                                                :separator '(#\Newline))
                 "~a" systems))))

(define-test (tools packaging-stops-at-a-failed-step)
  ;; a package whose container cannot be made or brought up to date is not made, podman asked nothing more about
  ;; it, and the run stops, whether the script that sources tools/packaging.sh stops on errors or not
  (with-test-directory (directory)
    (let ((log (bash-output ". \"$1\"
own_environment_p() { true; }
log=\"$2/log\"
podman() {
  echo \"podman $*\" >> \"$log\"
  case \"$1 $2\" in
    'container exists') return 1 ;;
    'exec kea-package-ubuntu') case \"$*\" in *apt-get*) return 1 ;; esac ;;
  esac
}
packager='Kea <kea@example.org>'
out=\"$2\"; stage=\"$2/stage\"; mkdir -p \"$stage\"; systems=(ubuntu fedora)
rpm_file=kea.rpm; deb_file=kea.deb
ubuntu() { package_deb kea 'A note.' <<<'Package: kea'; }
fedora() { package_rpm kea <<<'Name: kea'; }
(packaging_run '') 2>> \"$log\"
echo \"stopped $?\" >> \"$log\"
cat \"$log\""
                           (tools-script "packaging.sh") (uiop:native-namestring directory))))
      (true (search "kea-package-ubuntu could not be brought up to date" log) "~a" log)
      (true (search "ubuntu: no package was made" log) "~a" log)
      (true (search "stopped 1" log) "~a" log)
      (false (search "dpkg-deb" log) "~a" log)
      (false (search "/tmp/package/root" log) "~a" log)
      (false (search "kea-package-fedora" log) "~a" log))))

(define-test (tools benchmark-screen-reads-what-is-typed)
  ;; the replace benchmark sees each key of its sentence shown, a space at the end too, which the screen's text
  ;; leaves off; and its screen wraps after a full row though the colour changes there, as a terminal does, but not
  ;; once the cursor has moved
  (is string= (format nil "True True False~%'abcde\\nf'~%'abcdf'~%")
      (uiop:run-program
       (list "python3" "-I" "-B" "-c"
             "import sys
sys.path.insert(0, sys.argv[1])
from harness import line_reading
from screen import Screen
def shown(rows, columns, data):
    screen = Screen(rows, columns)
    screen.feed(data)
    return screen.text()
print(line_reading('the')(shown(2, 9, b'1 the')), line_reading('the ')(shown(2, 9, b'1 the ')),
      line_reading('the q')(shown(2, 9, b'1 the ')))
print(repr(shown(2, 5, b'abcde\\x1b[0;1mf')))
print(repr(shown(2, 5, b'abcde\\x1b[5Gf').strip()))"
             (tools-script "benchmark/"))
       :output :string)))

(define-test (tools sbcl-source-held-to-its-signature)
  ;; a new SBCL is taken only with a good signature by the pinned key over the sums that name its unpacked source;
  ;; another key, a source the sums do not name, a message nobody signed whose text says what gpg says of a good
  ;; signature, a signature with no message in it, one past its time, and one by a key revoked or expired since are
  ;; refused, and nothing is read from the terminal (keys made for the test, in a keyring of their own, its agent
  ;; stopped after)
  (with-test-directory (directory)
    (let ((said (bash-output "set -u
. \"$1\"
cd \"$2\" && mkdir -m 700 keys && export GNUPGHOME=\"$2/keys\"
make_key() { # NAME LIFE [OPTION...]: makes a key and prints its fingerprint
  gpg --batch -q --passphrase '' \"${@:3}\" --quick-gen-key \"$1 <$1@example.org>\" ed25519 sign \"$2\" \\
    2>/dev/null
  gpg --batch --with-colons --list-keys \"$1@example.org\" | awk -F: '$1 == \"fpr\" { print $10; exit }'
}
then=(--faked-system-time '20200101T000000!')
fingerprint=$(make_key kea never)
old=$(make_key old 1d \"${then[@]}\")
stolen=$(make_key stolen never)
gpg --batch -q --export --armor kea@example.org > key.asc
mkdir sbcl-9.9.9 && echo made-up > sbcl-9.9.9/README && tar -cf sbcl-9.9.9-source.tar sbcl-9.9.9
printf 'The sums:\\n\\n%s  sbcl-9.9.9-source.tar\\n' \"$(sha256sum < sbcl-9.9.9-source.tar | cut -d' ' -f1)\" > sums
gpg --batch -q -u kea@example.org --sign --armor -o good.asc sums
gpg --batch -q -u kea@example.org --detach-sign --armor -o detached.asc sums
gpg --batch -q -u old@example.org \"${then[@]}\" --sign --armor -o expired.asc sums 2>/dev/null
gpg --batch -q -u stolen@example.org --sign --armor -o revoked.asc sums
gpg --batch -q -u stolen@example.org --default-sig-expire seconds=1 --sign --armor -o late.asc sums
gpg --batch -q --export --armor old@example.org > expired-key.asc
gpg --batch -q --export --armor stolen@example.org > late-key.asc
sed 's/^:-----BEGIN/-----BEGIN/' \"keys/openpgp-revocs.d/$stolen.rev\" | gpg --batch -q --import 2>/dev/null
gpg --batch -q --export --armor stolen@example.org > revoked-key.asc
cp sums right-sums
printf 'The sums:\\n\\n%s  sbcl-9.9.9-source.tar\\n' \"$(printf other | sha256sum | cut -d' ' -f1)\" > sums
gpg --batch -q -u kea@example.org --sign --armor -o other.asc sums
printf '\\n[GNUPG:] VALIDSIG %s 2026-01-01 0 0 4 0 1 10 00 %s\\n%s  sbcl-9.9.9-source.tar\\n' $fingerprint $fingerprint \\
  \"$(sha256sum < sbcl-9.9.9-source.tar | cut -d' ' -f1)\" > sums
gpg --batch -q --store --armor -o unsigned.asc sums
bzip2 -k sbcl-9.9.9-source.tar
gpgconf --kill all
unset GNUPGHOME
sleep 2
for case in \"good.asc $fingerprint key\" \"good.asc $sbcl_signer key\" \"other.asc $fingerprint key\" \\
            \"unsigned.asc $fingerprint key\" \"detached.asc $fingerprint key\" \"expired.asc $old expired-key\" \\
            \"late.asc $stolen late-key\" \"revoked.asc $stolen revoked-key\"; do
  set -- $case
  { sbcl_signature_check sbcl-9.9.9-source.tar.bz2 \"$1\" \"$3.asc\" \"$2\" 9.9.9 >/dev/null 2>\"$1.said\"
    status=$?
    cat > unread; } < right-sums
  cmp -s unread right-sums || echo \"$1 read the input\"
  if [ \"$2\" = \"$sbcl_signer\" ]; then key=pinned; else key=own; fi
  echo \"$1 $key $status\"
done
grep -ho 'gpg says .*' expired.asc.said late.asc.said revoked.asc.said
(set -euo pipefail; sbcl_signature_check sbcl-9.9.9-source.tar.bz2 good.asc key.asc $fingerprint 9.9.9 >/dev/null
 echo taken)"
                             (tools-script "sbcl-signature.sh") (uiop:native-namestring directory))))
      (is string= (format nil "good.asc own 0~%good.asc pinned 1~%other.asc own 1~%unsigned.asc own 1~%~
                               detached.asc own 1~%expired.asc own 1~%late.asc own 1~%revoked.asc own 1~%~
                               gpg says EXPKEYSIG~%gpg says EXPSIG~%gpg says REVKEYSIG~%taken~%")
          said)
      (true (search "sbcl_signer=D6839CA0A67F74D9DFB70922EBD595A9100D63CD" (tools-text "sbcl-signature.sh")))
      (true (search "tools/sbcl-signature.sh" (tools-text "ci-setup.sh"))))))

(defun repository-text (name)
  "The text of the file NAME of this repository."
  (uiop:read-file-string (asdf:system-relative-pathname :tuatara name)))

(defun write-test-script (directory name text)
  "Write TEXT to NAME under DIRECTORY as a program that can be run, and return its native path."
  (let ((path (uiop:native-namestring (write-test-file directory name text))))
    (sb-posix:chmod path #o755)
    path))

(defun copy-repository-files (directory &rest names)
  "Copy the files NAMES of this repository to the same places under DIRECTORY."
  (dolist (name names)
    (let ((to (merge-pathnames name directory)))
      (ensure-directories-exist to)
      (uiop:copy-file (asdf:system-relative-pathname :tuatara name) to))))

(define-test (tools release-carries-a-build-record)
  ;; what a release carries is recorded as built by the workflow (its build provenance), by an action pinned to a
  ;; commit, in a job that has the two rights this takes and is the only one with them; the draft waits for it
  (let* ((workflow (repository-text ".github/workflows/release.yml"))
         (jobs (search (format nil "~%jobs:~%") workflow))
         (record (search (format nil "~%  record:~%") workflow))
         (end (and record (search (format nil "~%  draft:~%") workflow :start2 record))))
    (true (cl-ppcre:scan "(?m)^permissions: \\{\\}$" (subseq workflow 0 jobs)))
    (true (and record end))
    (when (and record end)
      (dolist (right '("id-token: write" "attestations: write"))
        (true (search right workflow :start2 record :end2 end))
        (is = 1 (length (cl-ppcre:all-matches-as-strings (format nil "(?m)^ +~a" right) workflow))))
      (true (cl-ppcre:scan "uses: actions/attest@[0-9a-f]{40} # v[0-9.]+" workflow :start record :end end))
      ;; the record itself is released beside the files, so that checking one needs no account
      (true (search "path: ${{ steps.attest.outputs.bundle-path }}" workflow :start2 record :end2 end))
      (true (search "dist/tuatara-$GITHUB_REF_NAME.attestation.json" workflow :start2 end))
      (false (search "actions/checkout" workflow :start2 record :end2 end))
      (true (cl-ppcre:scan "needs: \\[build, record\\]" workflow :start end)))
    ;; the command given holds a file to this workflow and to the version's tag
    (loop for (name version) in '(("README.org" "VERSION") (".github/release-notes.md" "@VERSION@"))
          for text = (repository-text name)
          do (true (search "gh attestation verify FILE --repo Tuatara-Editor/tuatara" text) name)
             (dolist (part (list (format nil "--bundle tuatara-~a.attestation.json" version)
                                 "--signer-workflow Tuatara-Editor/tuatara/.github/workflows/release.yml"
                                 (format nil "--source-ref refs/tags/~a" version)))
               (true (search part text) "~a: ~a" name part)))))

(define-test (tools package-licences-read-once-built)
  ;; the licence field of the packages is made from the lists of what was just built: read after tools/release.sh,
  ;; and with either of them missing the script stops rather than naming fewer licences
  (let* ((text (tools-text "distro-packages.sh"))
         (from (search "library_licences=" text))
         (to (and from (search "sort -u)" text :start2 from))))
    (true (and from to))
    (when (and from to)
      (true (< (search (format nil "~%tools/release.sh >/dev/null") text) from))
      (with-test-directory (directory)
        (flet ((licences ()
                 (string-trim '(#\Newline)
                              (uiop:run-program
                               (list "bash" "-c" (format nil "set -euo pipefail~%~a~%echo \"$licences\""
                                                         (subseq text from (+ to 8))))
                               :directory directory :output :string :error-output nil :ignore-error-status t))))
          (write-test-file directory "syntax/grammars.tsv" (format nil "#~%g	u	c	Zlib AND MIT~%"))
          (is string= "" (licences))
          (write-test-file directory "build/terminal/licenses/licenses.tsv" (format nil "a	ISC OR 0BSD~%"))
          (is string= "GPL-3.0-or-later AND MIT AND (ISC OR 0BSD) AND Zlib" (licences)))))))

(define-test (tools grammar-difference-shows-whatever-is-compiled)
  ;; the difference to read before a pin moves holds a file of any name that a scanner may include, what is compiled
  ;; first; of the generated parser only that it changed
  (with-test-directory (directory)
    (let ((repo (uiop:native-namestring (merge-pathnames "repo/" directory))))
      (copy-repository-files directory "tools/check-grammar-sources.sh" "tools/grammar-build.sh" "tools/fetch.sh")
      (flet ((committed (mark)
               (dolist (file '("README" "bindings/binding.c" "src/parser.c" "src/scanner.c" "src/TokenTree.inc"
                               "src/my_parser.c"))
                 (write-test-file directory (format nil "repo/~a" file) (format nil "~a ~a~%" file mark)))
               (string-trim '(#\Newline)
                            (bash-output "cd \"$1\" && { [ -d .git ] || git init -q; } && git add -A &&
git -c user.name=t -c user.email=t@example.invalid commit -q -m x && git rev-parse HEAD" repo)))
             (manifest (commit)
               (write-test-file directory "syntax/grammars.tsv" (format nil "g	file://~a	~a	MIT~%" repo commit))))
        (manifest (committed "one"))
        (bash-output "cd \"$1\" && git init -q && git add syntax &&
git -c user.name=t -c user.email=t@example.invalid commit -q -m x" (uiop:native-namestring directory))
        (manifest (committed "two"))
        (uiop:run-program (list "env" "GIT_ALLOW_PROTOCOL=file" "bash"
                                (uiop:native-namestring (merge-pathnames "tools/check-grammar-sources.sh" directory)))
                          :output nil :error-output nil :ignore-error-status t)
        (let ((diff (merge-pathnames "build/grammar-check/g.diff" directory)))
          (true (probe-file diff))
          (when (probe-file diff)
            (let ((text (uiop:read-file-string diff)))
              (dolist (file '("src/scanner.c" "src/TokenTree.inc" "src/my_parser.c" "README"))
                (true (search (format nil "+~a two" file) text) file))
              (true (< (or (search "+src/TokenTree.inc two" text) 0) (or (search "+README two" text) 0)))
              (dolist (file '("src/parser.c" "bindings/binding.c"))
                (false (search (format nil "+~a two" file) text) file)
                (true (search (format nil " ~a " file) text) "~a named in the list" file)))))))))

(define-test (tools weekly-check-counts-what-it-could-not-ask-apart)
  ;; a server not reached says nothing of a newer version: counted apart, with no notice; what the others said is
  ;; told, though no grammar's answered; with none reached, the last report is kept and the check fails, which is
  ;; shown on the desktop once that report is weeks old
  (with-test-directory (directory)
    (copy-repository-files directory "tools/check-updates.sh" "tools/fetch.sh" "tools/containers.sh"
                           "tools/inside.sh" "tools/toolbox-setup.sh" "tools/ci-setup.sh" "tools/appimage.sh"
                           "tools/appimage-runtime.sh" "tools/lisp-archives.sh" "lisp/terminal/library.pin"
                           ".github/workflows/release.yml" ".github/workflows/checks.yml")
    (let ((report (merge-pathnames "build/bumpcheck.org" directory))
          (noticed (merge-pathnames "noticed" directory))
          (old (make-string 40 :initial-element #\a)))
      (write-test-file directory "syntax/grammars.tsv"
                       (format nil "one	https://example.org/one	~a	MIT~%two	https://example.org/two	~:*~a	MIT~%" old))
      (dolist (program '("curl" "gh" "skopeo"))
        (write-test-script directory (format nil "bin/~a" program) (format nil "#!/bin/sh~%exit 1~%")))
      (write-test-script directory "bin/notify-send"
                         (format nil "#!/bin/sh~%echo \"$@\" >> '~a'~%" (uiop:native-namestring noticed)))
      (flet ((check (reached)
               ;; git answers for the repository whose address ends in REACHED alone, whose newest commit is another
               (write-test-script directory "bin/git"
                                  (format nil "#!/bin/sh~%case \"$*\" in *~a) printf '~a\\tHEAD\\n' ;; ~
                                               *) exit 1 ;; esac~%"
                                          reached (make-string 40 :initial-element #\b)))
               (multiple-value-bind (out error status)
                   (uiop:run-program
                    (list "env" "-i" (format nil "PATH=~a:/usr/bin:/bin"
                                             (uiop:native-namestring (merge-pathnames "bin/" directory)))
                          (format nil "HOME=~a" (uiop:native-namestring directory)) "bash"
                          (uiop:native-namestring (merge-pathnames "tools/check-updates.sh" directory)))
                    :output :string :error-output :string :ignore-error-status t)
                 (values status (concatenate 'string out error)))))
        (write-test-file directory "build/bumpcheck.org" "last week's")
        (multiple-value-bind (status said) (check "none")
          (is = 1 status "~a" said)
          (true (search "no server could be asked" said) "~a" said)
          (is string= "last week's" (uiop:read-file-string report))
          (false (probe-file noticed)))
        (uiop:run-program (list "touch" "-d" "30 days ago" (uiop:native-namestring report)))
        (is = 1 (check "none"))
        (true (and (probe-file noticed) (search "No server could be asked since" (uiop:read-file-string noticed))))
        (is string= "last week's" (uiop:read-file-string report))
        (delete-file noticed)
        (multiple-value-bind (status said) (check "ghostty")
          (is = 0 status "~a" said)
          (true (search "1 libraries or programs and 0 grammars have newer versions" said) "~a" said)
          (true (search "| ghostty |" (uiop:read-file-string report)))
          (true (probe-file noticed)))
        (when (probe-file noticed) (delete-file noticed))
        (multiple-value-bind (status said) (check "example.org/one")
          (is = 0 status "~a" said)
          (true (search "0 libraries or programs and 1 grammars have newer versions" said) "~a" said)
          (true (search "could not be asked" said) "~a" said)
          (let ((text (uiop:read-file-string report)))
            (true (search "* Grammars (1 of 2 repositories" text))
            (true (< (search "* Could not be asked (" text) (search "| two |" text)))))
        (true (probe-file noticed) "a grammar with a newer commit is told of")
        ;; the workflows shared with other repositories, whose version is said on the line above their pin
        (multiple-value-bind (status said) (check "Tuatara-Editor/.github")
          (is = 0 status "~a" said)
          (true (search "2 libraries or programs and 0 grammars have newer versions" said) "~a" said)
          (dolist (workflow '("approved-author" "sign-off"))
            (true (search (format nil "| action Tuatara-Editor/.github/.github/workflows/~a.yml |" workflow)
                          (uiop:read-file-string report))
                  workflow)))))))

(defun fuzz-grammars-tree (directory log)
  "Make in DIRECTORY a tree where tools/fuzz-grammars.sh runs with stand-ins for what builds and fuzzes: the
grammars a and b of one repository each, b in a directory of its own, whose fuzzer writes LOG. Return a function
of the script's arguments giving what it says and its exit status."
  (copy-repository-files directory "tools/fuzz-grammars.sh" "tools/grammar-build.sh" "tools/fetch.sh")
  (write-test-file directory "tools/inside.sh" (format nil "inside() { \"$@\"; }~%"))
  (write-test-script directory "tools/grammars.sh" (format nil "#!/bin/sh~%"))
  ;; the hostile run's texts are what comes after its first nine arguments
  (write-test-file directory "tools/fuzz-grammars-inside.sh"
                   (format nil "kind=$1; shift~%if [ $kind = hostile ]; then shift 9; echo \"~~ $*\" >> texts; fi~%~
                                [ $kind = harness ] || cat <<'END'~%~a~%END~%"
                           log))
  (write-test-file directory "syntax/grammars.tsv" (format nil "a	u	c	MIT~%b	u	c	MIT	b~%"))
  (write-test-file directory "lisp/modes/languages.lisp" "")
  (write-test-file directory "test/languages.lisp" "(defparameter *language-samples* '())")
  (write-test-file directory "build/grammar-sources/a/src/scanner.c" "")
  (write-test-file directory "build/grammar-sources/b/b/src/scanner.c" "")
  (write-test-file directory "build/grammar-sources/b/test/corpus/deep/case" "x")
  (lambda (&rest arguments)
    (multiple-value-bind (out error status)
        (uiop:run-program (list* "bash" (uiop:native-namestring (merge-pathnames "tools/fuzz-grammars.sh" directory))
                                 arguments)
                          :output :string :error-output :string :ignore-error-status t)
      (values (concatenate 'string out error) status))))

(define-test (tools grammar-fuzzer-fails-with-nothing-fuzzed)
  ;; a grammar whose every case is left out, one with no case run and one with no corpus at all have not passed
  (dolist (case (list (list "b" 0 (format nil "  1. x - corpus - one~%  2. x - corpus - two~%Incorrect initial parse"))
                      (list "b" 1 (format nil "  1. x - corpus - one~%Incorrect initial parse"))
                      (list "b" 1 "nothing")
                      (list "a" 1 "")))
    (destructuring-bind (name expected log) case
      (with-test-directory (directory)
        (multiple-value-bind (said status) (funcall (fuzz-grammars-tree directory log) name)
          (is = expected status "~a" said)
          (is eq (= expected 1) (and (search "NOTHING FUZZED" said) t) "~a" said)
          (is eq (= expected 0) (and (search "passed" said) t) "~a" said))))))

(define-test (tools hostile-texts-hold-the-whole-corpus)
  ;; the hostile run is given the corpus the plain run finds: at the top of the repository for a grammar in a
  ;; directory of it, in directories of the corpus's own and under any name
  (with-test-directory (directory)
    (multiple-value-bind (said status) (funcall (fuzz-grammars-tree directory "b: done") "--hostile" "b")
      (is = 0 status "~a" said)
      (true (search "/b/test/corpus/deep/case" (uiop:read-file-string (merge-pathnames "texts" directory)))))))

(define-test (tools helper-fuzzer-fails-with-nothing-made)
  ;; a syntax helper that closes every connection, or refuses every request, answers none of them well: the fuzzer
  ;; says that nothing is known of it and fails; a reply to another request fails it too, the requests sent kept
  (with-test-directory (directory)
    (let ((log (merge-pathnames "log" directory)))
      (flet ((fuzzed (on-connection)
               (uiop:delete-file-if-exists (merge-pathnames "log.last" directory))
               (let ((helper (write-test-script directory "helper" (format nil "#!/usr/bin/python3 -I
import array, os, socket, struct
s = socket.socket(fileno=0); s.sendall(struct.pack('<4I', 4, 0, 24, ~d))
def answered(c, status, off):
    while True:
        head = c.recv(12, socket.MSG_WAITALL)
        if len(head) < 12: return
        n, num, op = struct.unpack('<3I', head)
        if n: c.recv(n, socket.MSG_WAITALL)
        c.sendall(struct.pack('<3I', 0, num + off, status))
while True:
    m, a, f, _ = s.recvmsg(12, 200)
    if not m: break
    if not a: continue
    c = socket.socket(fileno=array.array('i', a[0][2])[0])
    ~a
    c.close()
" tuatara.syntax::+helper-protocol+ on-connection))))
                 (multiple-value-bind (out error status)
                     (uiop:run-program (list "python3" "-I" (tools-script "fuzz-helper.py") helper "none" "3" "1"
                                             (uiop:native-namestring log))
                                       :output :string :error-output :string :ignore-error-status t)
                   (values status (concatenate 'string out error))))))
        (dolist (nothing '("pass" "answered(c, 1, 0)"))
          (multiple-value-bind (status said) (fuzzed nothing)
            (is = 1 status "~a" said)
            (true (search "nothing is known of the helper" said) "~a" said)))
        (multiple-value-bind (status said) (fuzzed "answered(c, 0, 1)")
          (is = 1 status "~a" said)
          (true (search "log.last" said) "~a" said)
          (true (probe-file (merge-pathnames "log.last" directory))))))))

(define-test (tools licence-exception-kept-with-its-licence)
  ;; a licence file naming the Apache License with LLVM's exception beside another licence: the exception is written
  ;; with the licence it is to, whatever comes between their names
  (is equal '("Apache-2.0 WITH LLVM-exception" "Apache-2.0 WITH LLVM-exception AND MIT" "Apache-2.0 AND MIT")
      (uiop:split-string
       (string-trim '(#\Newline)
                    (uiop:run-program
                     (list "python3" "-I" "-c"
                           (format nil "import sys; sys.path.insert(0, '~a'); import licenses~%~
                                        for names in (['Apache-2.0', 'LLVM-exception'], ~
                                                      ['Apache-2.0', 'MIT', 'LLVM-exception'], ['Apache-2.0', 'MIT']):~%    ~
                                        licenses.licence_files = lambda directory: ['LICENSE']~%    ~
                                        licenses.names_in = lambda paths: names~%    ~
                                        print(licenses.label(['x']))"
                                   (tools-script "languages")))
                     :output :string))
       :separator '(#\Newline))))

(define-test (tools manual-published-from-what-is-committed)
  ;; the pages say which version they are of: a repository with a change that is in no commit is refused before
  ;; anything is built or fetched
  (with-test-directory (directory)
    (copy-repository-files directory "tools/manual-publish.sh")
    (write-test-file directory "tools/inside.sh" "")
    (write-test-script directory "tools/manual-html.sh" (format nil "#!/bin/sh~%touch built~%exit 3~%"))
    (write-test-file directory ".gitignore" (format nil "built~%"))
    (flet ((published ()
             (multiple-value-bind (out error status)
                 (uiop:run-program (list "bash" (uiop:native-namestring
                                                 (merge-pathnames "tools/manual-publish.sh" directory))
                                         "none" "--no-push")
                                   :output :string :error-output :string :ignore-error-status t)
               (declare (ignore out))
               (values status error))))
      (bash-output "cd \"$1\" && git init -q && git add -A &&
git -c user.name=t -c user.email=t@example.invalid commit -q -m x" (uiop:native-namestring directory))
      (write-test-file directory "doc.org" "a change")
      (multiple-value-bind (status said) (published)
        (is = 1 status)
        (true (search "changes that are in no commit" said) "~a" said)
        (false (probe-file (merge-pathnames "built" directory))))
      (delete-file (merge-pathnames "doc.org" directory))
      (is = 3 (published) "built when all is committed"))))

(define-test (tools autostart-directory-named-as-it-is)
  ;; a configuration directory with characters a pathname treats specially: the entry is named, and so written, in
  ;; that directory, not one named with backslashes
  (with-test-directory (directory)
    (let ((home (concatenate 'string (uiop:native-namestring directory) "a[b]*"))
          (before (sb-posix:getenv "XDG_CONFIG_HOME")))
      (sb-posix:setenv "XDG_CONFIG_HOME" home 1)
      (unwind-protect
           (progn (is string= (concatenate 'string home "/autostart/tuatara-daemon.desktop")
                      (tuatara.program::autostart-path tuatara.defaults:*daemon-default-name*))
                  (is string= (concatenate 'string home "/autostart/tuatara-daemon-work.desktop")
                      (tuatara.program::autostart-path "work")))
        (if before (sb-posix:setenv "XDG_CONFIG_HOME" before 1) (sb-posix:unsetenv "XDG_CONFIG_HOME"))))))
