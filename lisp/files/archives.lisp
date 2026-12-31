;;;; lisp/files/archives.lisp --- Archives: files and directories packed in a tar, any listed or unpacked, shut in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a list of a directory, c packs the files marked into an archive and Z
;;;; unpacks one, with GNU tar, compressed as the archive's name ends; M-x
;;;; rimu-archive-list (C-c e) shows what one holds, unpacking nothing.
;;;; Zip, 7z and rar archives are listed and unpacked by 7-Zip where it is
;;;; installed, else by bsdtar (libarchive's tar), as ISO 9660 and cpio ones
;;;; are; tar ones stay with GNU tar, which lists their times to the second.
;;;; Zip and 7z archives are made the same way, 7-Zip first, else bsdtar,
;;;; locked with a password when one is given.
;;;; The kind is told by an archive's first octets, never its name, and the
;;;; program is held to it. Every program runs in the sandbox
;;;; (TUATARA.IO:SANDBOX-RUN). Packing, it sees what it packs read only, each
;;;; file or directory alone, and writes only in a new empty directory of its
;;;; own beside the archive, from which the archive is given its name once it
;;;; is whole. Listing or unpacking, it reads a sealed copy of the archive in
;;;; memory, never the file itself nor anything beside it, so the archive's
;;;; access time stays as it was; it unpacks into a new empty directory of its
;;;; own, from which what it made is moved into place without replacing
;;;; anything, its links last; a link that leads out, or to evidence, is not
;;;; made. So an archive from elsewhere, whatever names and links it holds,
;;;; reads nothing beside it, changes nothing outside what it adds and leaves
;;;; no way out of it. A tar archive that ends without its end mark, as one cut
;;;; short between two files does, is never taken for a whole one: what it held
;;;; stays, and that files may be missing is said. A password goes to the
;;;; program on its standard input, never among its arguments, which other
;;;; programs can read.

(in-package #:tuatara.defaults)

(defparameter *archive-kinds*
  '((:tar :programs (:tar) :endings (".tar"))
    (:gzip :programs (:tar) :option "--gzip" :endings (".tar.gz" ".tgz"))
    (:bzip2 :programs (:tar) :option "--bzip2" :endings (".tar.bz2" ".tbz2" ".tbz"))
    (:xz :programs (:tar) :option "--xz" :endings (".tar.xz" ".txz"))
    (:zstd :programs (:tar) :option "--zstd" :endings (".tar.zst" ".tzst"))
    (:zip :programs (:7zz :bsdtar) :words "zip" :format "ZIP" :type "zip" :made "zip" :endings (".zip"))
    (:7z :programs (:7zz :bsdtar) :words "7z" :format "7-Zip" :type "7z" :made "7zip" :endings (".7z"))
    (:rar :programs (:7zz :bsdtar) :words "rar" :format "RAR" :type "Rar" :endings (".rar"))
    (:iso :programs (:bsdtar) :words "ISO 9660" :format "ISO9660" :endings (".iso"))
    (:cpio :programs (:bsdtar) :words "cpio" :format "cpio" :endings (".cpio")))
  "The kinds of archive listed and unpacked, each the kind of its first octets
\(TUATARA.IO:OCTETS-KIND) and a property list. :PROGRAMS are the programs that
read it, the first of them installed taken (ARCHIVE-PROGRAM), GNU tar (:TAR),
which also makes the archives it reads, 7-Zip (:7ZZ) or bsdtar (:BSDTAR).
:OPTION is tar's option compressing it. :WORDS is what a message calls it.
:FORMAT is how bsdtar names the format it read (in its own words, the start of
them), and :TYPE is 7-Zip's name of it, each held to that format. :MADE, on
the kinds made besides tar's, is bsdtar's name of the format it writes them
in; those are made by the first of :PROGRAMS installed too. :ENDINGS are
the endings of its names. A Word document, an EPUB book or a Java package is
read as the zip archive it is (*ZIP-KINDS*).")

(defparameter *zip-kinds* '(:zip :docx :xlsx :pptx :odt :ods :odp :epub :apk :jar)
  "The kinds of file (TUATARA.IO:OCTETS-KIND) that are zip archives, listed
and unpacked as one.")

(define-setting *archive-seconds* (* 24 60 60)
  "The seconds tar, 7-Zip or bsdtar may take to make, list or unpack one archive
before it is ended.
\\[stop-job] ends it sooner. Lower it to end a program that hangs sooner;
raise it only for an archive that takes more than a day.
- a time: seconds, or words such as \"12h\" or \"2d\"; a day as standard, for the
  largest archives."
  :values (seconds 0 *))

(define-setting *archive-free-reserve* (* 1024 1024 1024)
  "The octets left free on the drive an archive is unpacked onto.
Unpacking stops before the drive has less, so that an archive holding far more
than it takes up cannot fill the drive.
- a size: a whole number of octets, or words such as \"2G\"; 1 GB as standard.
- 0: no reserve is kept."
  :values (octets 0 *))

(defun archive-made-p (kind)
  "True when archives of KIND, an entry of *ARCHIVE-KINDS*, are made as well
as read: tar's and those with :MADE."
  (or (equal '(:tar) (getf (rest kind) :programs)) (getf (rest kind) :made)))

(defun archive-kind-of-name (path &key made)
  "The entry of *ARCHIVE-KINDS* the name of PATH ends as, and as a second
value the ending; NIL for none. With MADE, only the kinds made as well as
read: tar's and those with :MADE."
  (let ((name (string-downcase (tuatara.io:native-file-name path))))
    (dolist (kind *archive-kinds*)
      (when (or (not made) (archive-made-p kind))
        (dolist (ending (getf (rest kind) :endings))
          (when (uiop:string-suffix-p name ending)
            (return-from archive-kind-of-name (values kind ending))))))))

(defun archive-made-endings ()
  "The endings of the names of the archives made (ARCHIVE-MADE-P), as words:
.tar, .tar.gz, ... or .7z."
  (let ((endings (loop for kind in *archive-kinds*
                       when (archive-made-p kind) append (getf (rest kind) :endings))))
    (format nil "~{~a~^, ~} or ~a" (butlast endings) (car (last endings)))))

(defun archive-stem (path)
  "The name of the archive at PATH without its ending (.tar.gz, .zip and the
others of *ARCHIVE-KINDS*, or the last of any other), what its contents are
unpacked into by standard; with no ending to take away, the name and
-extracted."
  (let* ((name (tuatara.io:native-file-name path))
         (ending (nth-value 1 (archive-kind-of-name path)))
         (stem (if (and ending (> (length name) (length ending)))
                   (subseq name 0 (- (length name) (length ending)))
                   (tuatara.io:native-file-stem path))))
    (if (string= stem name) (format nil "~a-extracted" name) stem)))

(define-setting *archive-listing-limit* (* 64 1024 1024)
  "The most octets of an archive's list of contents shown.
A longer list is not shown, and that is said. Raise it to see the list of a
very large archive, at the cost of the memory of the whole list; lower it to
refuse such a list sooner.
- a size: a whole number of octets, or words such as \"128M\"; 64 MB as standard."
  :values (octets 0 *))

(defun archive-environment ()
  "What the programs reading archives are given in their environment besides
the sandbox's own: your time zone (SANDBOX-TIME-ZONE), and xz held to half
the memory a program shut in may take, with as many threads as fit in it."
  (append (sandbox-time-zone)
          (let ((memory tuatara-user:*sandbox-memory*))
            (and memory
                 (list (list "XZ_DEFAULTS"
                             (format nil "--memlimit-compress=~dMiB" (max 64 (floor memory (* 2 1024 1024))))))))))

;;; 7-Zip

(defparameter *seven-zip-names* (first (getf (outside-program :seven-zip) :programs))
  "The names 7-Zip's program has, looked for in this order, as
*OUTSIDE-PROGRAMS* lists them: 7zz on Debian, Ubuntu and Arch, 7z or 7za on
Fedora. An older program of those names that is not 7-Zip's own (p7zip,
16.02 and before) is not taken.")

(sb-ext:defglobal **seven-zip** nil
  "7-Zip as last found (SEVEN-ZIP): (PATH VERSION FORMATS), (PATH) when the
program found there is not 7-Zip's own, or NIL before.")

(defun seven-zip-said (text)
  "7-Zip's version (a list of two numbers) and the formats it reads (their
names, as its i command lists them) in TEXT, what that command printed; NIL
when TEXT is not 7-Zip's own, at version 21 or later."
  (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "(?m)^7-Zip (?:\\[64\\] )?(\\d+)\\.(\\d+)" text)
    (when (and match (not (search "p7zip" text)))
      (let ((version (list (parse-integer (aref groups 0)) (parse-integer (aref groups 1))))
            (formats (let ((start (search (format nil "~%Formats:") text)))
                       (and start
                            (loop for line in (rest (uiop:split-string (subseq text (1+ start))
                                                                       :separator '(#\Newline)))
                                  until (string= "" (string-trim " " line))
                                  for words = (rest (tuatara.text:split-words line))
                                  for name = (find-if-not (lambda (word) (find #\. word)) words)
                                  when name collect name)))))
        (and (>= (first version) 21) (list version formats))))))

(defun seven-zip ()
  "7-Zip where it is installed for programs shut in, as (PATH VERSION
FORMATS) (SEVEN-ZIP-SAID); NIL when it is not, or what is found is not
7-Zip's own. Asked of it shut in once for each program found, and kept,
whatever it answered: 7-Zip's own put in place of another at the same path
is seen at the next start."
  (let ((path (some #'tuatara.io:sandbox-find-program *seven-zip-names*)))
    (cond ((null path) nil)
          ((equal path (first **seven-zip**)) (and (rest **seven-zip**) **seven-zip**))
          (t (multiple-value-bind (output outcome)
                 (tuatara.io:sandbox-run path (list "i") :seconds 10 :output-limit (* 1024 1024))
               (let ((said (and (eq outcome :done) (seven-zip-said (tuatara.text:octets-string output)))))
                 ;; a program that answered is kept, 7-Zip's own or not; one that did not is asked again
                 (when (eq outcome :done)
                   (setf **seven-zip** (cons path said)))
                 (and said (cons path said))))))))

(defun seven-zip-reads-p (kind)
  "True when 7-Zip is installed and reads archives of KIND, an entry of
*ARCHIVE-KINDS* (its RAR reader may be left out, as Fedora's and Debian's
own builds leave it)."
  (let ((found (seven-zip)))
    (and found (member (getf (rest kind) :type) (third found) :test #'string-equal) t)))

(defun archive-program (kind &key making locked)
  "The program that reads archives of KIND, an entry of *ARCHIVE-KINDS*: the
first of its :PROGRAMS installed for programs shut in that reads that kind,
:TAR, :7ZZ or :BSDTAR; an error naming what to install when there is none.
With MAKING, the one that makes them, LOCKED with a password or not: bsdtar
locks zip archives but no 7z ones, which only 7-Zip makes locked."
  (or (find-if (lambda (program)
                 (ecase program
                   (:tar t)
                   (:7zz (seven-zip-reads-p kind))
                   (:bsdtar (and (not (and making locked (eq (first kind) :7z)))
                                 (tuatara.io:sandbox-find-program "bsdtar")))))
               (getf (rest kind) :programs))
      (cond ((not making)
             (refuse "bsdtar is not installed: ~a" (outside-program-install-words :archives)))
            ((and locked (eq (first kind) :7z))
             (refuse "bsdtar locks no ~a archive with a password, 7-Zip does: ~a"
                     (getf (rest kind) :words) (outside-program-install-words :seven-zip)))
            (t (refuse "neither 7-Zip nor bsdtar is installed to make ~a archives: ~a, or ~a"
                       (getf (rest kind) :words) (outside-program-install-words :seven-zip)
                       (outside-program-install-words :archives))))))

(defun program-path (program)
  "The program PROGRAM (:TAR, :7ZZ, :BSDTAR) is run as."
  (ecase program
    (:tar "tar")
    (:bsdtar "bsdtar")
    (:7zz (first (seven-zip)))))

;;; Running them

(defun archive-said-words (said)
  "What the program reading an archive SAID on its error output, its warnings
that go on (names made safe by taking a leading / or ../ away), its closing
line and its asking for a password left out, so that the error that made it
fail comes first."
  (let* ((said (cl-ppcre:regex-replace-all
                "(?m)Enter passphrase:|Enter password[^:\\n]*:|: (?:Unknown error -1|Success)$"
                (tuatara.runtime:secrets-hidden (or said "")) ""))
         (lines (remove-if (lambda (line)
                             (or (search "Removing leading" line) (search "Exiting with failure status" line)
                                 (search "Error exit delayed from previous errors" line)))
                           (uiop:split-string said :separator '(#\Newline)))))
    (if (some (lambda (line) (plusp (length line))) lines)
        (format nil "~{~a~^~%~}" (remove "" (mapcar (lambda (line) (string-trim " " line)) lines) :test #'string=))
        said)))

(defun archive-failure-words (program kind outcome said password)
  "Why PROGRAM (:TAR, :7ZZ, :BSDTAR) reading or unpacking an archive of KIND,
an entry of *ARCHIVE-KINDS*, did not end well, as a sentence, from OUTCOME and
what was SAID, as TUATARA.IO:SANDBOX-RUN gives them. With PASSWORD given, a
wrong one is said to be wrong; one that slips past the one-byte check of the
old zip encryption and fails only in unpacking is said to be wrong or the
archive damaged, since the two cannot be told apart. An archive locked with a
password that bsdtar cannot open is said so by its kind, with 7-Zip to install
for it. An archive holding what the program cannot read is said so too. The
second value is true when the archive was found locked and no password given."
  (let ((words (archive-said-words said))
        (kind-words (getf (rest kind) :words))
        (label (tuatara.io:native-file-name (program-path program))))
    (cond ((not (eq outcome :failed))
           (sandbox-outcome-words outcome words :label label :seconds-setting '*archive-seconds*))
          ((or (search "Couldn't read passphrase" words) (search "Wrong password" words)
               (and (eq program :7zz) (search "E_FAIL" words)))
           (if password "the password is not right" (values "it is locked with a password" t)))
          ((and password (or (search "decompression failed" words) (search "bad CRC" words)))
           "the password is not right, or the archive is damaged")
          ((search "encrypted, but currently not supported" words)
           (values (format nil "it is locked with a password: bsdtar opens no ~a archive so locked; 7-Zip does (~a)"
                           kind-words (outside-program-install-words :seven-zip))
                   (not password)))
          ((and kind-words (or (search "nsupported" words) (search "not supported" words)))
           (format nil "this ~a archive holds what ~a cannot read: ~a" kind-words label
                   (escape-controls (first (uiop:split-string words :separator '(#\Newline))))))
          (t (sandbox-outcome-words outcome words :label label)))))

(defparameter *archive-seen-path* "/tmp/archive"
  "Where a program listing, testing or unpacking an archive, shut in, finds
the copy of it it is given (CALL-WITH-ARCHIVE-COPY).")

(defun call-with-archive-copy (archive function)
  "Call FUNCTION with a sealed copy in memory of the archive at ARCHIVE
\(TUATARA.IO:SEALED-COPY), for the programs reading it to be given in place
of the file, and return what it returns. The file is read once, its access
time left alone where the system allows. An archive larger than
*SANDBOX-INPUT-LIMIT* or *SANDBOX-MEMORY*, or that is not a regular file, is
refused with a FILE-SYSTEM-ERROR."
  (let ((copy (tuatara.io:call-with-file archive (lambda (fd name size)
                                                   (declare (ignore name size))
                                                   (tuatara.io:sealed-copy fd :in-memory t)))))
    (unwind-protect (funcall function copy)
      (tuatara.io:close-sealed-copy copy))))

(define-condition archive-program-failed (refusal)
  ((outcome :initarg :outcome :reader archive-program-outcome
            :documentation "How the program went, as TUATARA.IO:SANDBOX-RUN says it: :FAILED, :TOO-MUCH ...")
   (locked :initarg :locked :initform nil :reader archive-program-locked-p
           :documentation "True when the program found the archive locked with a password and none was given."))
  (:documentation "A program listing, testing, unpacking or making an archive did not end well, said in
words of the editor's own (ARCHIVE-FAILURE-WORDS)."))

(defun run-archive-program (program kind arguments &key cancel copy directories links writable files output-limit
                                                         (output-kept t) file-limit least-free password
                                                         (start "/tmp"))
  "Run PROGRAM (:TAR, :7ZZ, :BSDTAR, as ARCHIVE-PROGRAM chooses it for KIND,
an entry of *ARCHIVE-KINDS*) with ARGUMENTS shut in (TUATARA.IO:SANDBOX-RUN),
starting in the directory START, shown COPY, the sealed copy of the archive
it reads (CALL-WITH-ARCHIVE-COPY), at *ARCHIVE-SEEN-PATH*, DIRECTORIES read
only, LINKS as it has them (TUATARA.IO:SANDBOX-RUN) and WRITABLE to write in,
FILES as it has them, writing no file larger than FILE-LIMIT octets (NIL: no
limit), its drive keeping LEAST-FREE octets free as it has them, its
environment ARCHIVE-ENVIRONMENT's, for *ARCHIVE-SECONDS* at most; stopped when CANCEL's
car turns true. 7-Zip and bsdtar are given PASSWORD, or nothing, when they ask
for one, on their standard input. What it printed, as text, up to OUTPUT-LIMIT
octets (NIL: let go; with OUTPUT-KEPT NIL, counted, never kept, and NIL
returned); an ARCHIVE-PROGRAM-FAILED saying why when it does not end well
\(ARCHIVE-FAILURE-WORDS)."
  (multiple-value-bind (output outcome said)
      ;; keys you chose to pack, or unpack where they belong, are shown
      (let ((tuatara.io:*private-keys-shown* t))
        (tuatara.io:sandbox-run (program-path program) arguments
                                :seconds *archive-seconds* :output-limit output-limit :output-kept output-kept
                                :file-limit file-limit :least-free least-free
                                :cancel cancel :directories directories
                                :links links :writable writable
                                :files (if copy (acons *archive-seen-path* copy files) files)
                                :environment (archive-environment) :directory start
                                :secret (and (not (eq program :tar)) (or password ""))))
    (unless (eq outcome :done)
      (multiple-value-bind (words locked) (archive-failure-words program kind outcome said password)
        (error 'archive-program-failed :format-control "~a" :format-arguments (list words)
                                       :outcome outcome :locked locked)))
    (and output-limit output-kept (tuatara.text:octets-string output))))

(defparameter +archive-cut-words+
  "it has no whole end mark (two blocks of zeros), so it may be cut short and files may be missing"
  "What is said of a tar archive that ends without its end mark (TAR-END-MISSING-P).")

(defun tar-end-missing-p (printed kind copy)
  "True when tar, which PRINTED this reading all of COPY, the sealed copy of an
archive of KIND (*ARCHIVE-KINDS*), with the number of each block
\(ARCHIVE-ARGUMENTS), came to its end without the end mark, two blocks of zeros:
an archive cut short between two files, or within what describes the next, is
read as if whole. What follows the mark, padding or another archive, does not
matter. In a compressed archive one block of zeros counts as the mark, as tar
takes it: looking for the second would take unpacking it all once more.
Complexity: O(the last line of PRINTED)."
  (let* ((start (1+ (or (position #\Newline printed :from-end t :end (max 0 (1- (length printed)))) -1)))
         (zeros (nth-value 1 (cl-ppcre:scan-to-strings "^block (\\d+): \\*\\* Block of NULs \\*\\*$" printed
                                                       :start start))))
    (not (and zeros
              (or (getf (rest kind) :option)
                  (let ((second (make-array 512 :element-type '(unsigned-byte 8))))
                    (and (= 512 (tuatara.io:read-fd-at copy second (* 512 (1+ (parse-integer (aref zeros 0))))))
                         (every #'zerop second))))))))

(defun tar-list-lines (lines)
  "LINES, tar's list of an archive with the number of its block before each
\(ARCHIVE-ARGUMENTS), without those numbers and the line that says how the
archive ends."
  (loop for line in lines
        for text = (subseq line (or (nth-value 1 (cl-ppcre:scan "^block \\d+: " line)) 0))
        unless (member text '("** Block of NULs **" "** End of File **") :test #'string=)
          collect text))

(defun check-compressor (kind)
  "An error when the program compressing archives of KIND, an entry of
*ARCHIVE-KINDS*, is not installed where tar finds it shut in."
  (let* ((option (getf (rest kind) :option))
         (program (and option (subseq option 2))))
    (when (and program (not (tuatara.io:sandbox-find-program program)))
      (refuse "~a is not installed: install it for archives compressed so" program))))

(defun archive-kind (archive copy)
  "The entry of *ARCHIVE-KINDS* of the archive ARCHIVE, told by the first
octets of COPY, its sealed copy (CALL-WITH-ARCHIVE-COPY), which the programs
read, never by its name; an error saying so when it is no archive of those
kinds. A RAR 5 archive's entry has :READER \"Rar5\", 7-Zip's reader of it."
  (multiple-value-bind (words by-octets)
      (tuatara.io:octets-kind (tuatara.io:read-fd-start copy archive (tuatara.io:fd-size copy 0)
                                                        tuatara.io:+binary-sample+))
    (let ((kind (or (assoc (if (member by-octets *zip-kinds*) :zip by-octets) *archive-kinds*)
                    ;; tar archives of before POSIX have no mark to be told by
                    (and (null by-octets) (eq :tar (first (archive-kind-of-name archive)))
                         (assoc :tar *archive-kinds*))
                    (refuse "it is no archive: a tar one (gzip, bzip2, xz or zstd compressed, or not), ~
                             zip, 7z, rar, ISO 9660 or cpio"))))
      (if (and (eq (first kind) :rar) (search "version 5" (or words "")))
          (list* :rar :reader "Rar5" (rest kind))
          kind))))

(defun archive-arguments (program kind action archive &key directory names locked (names-file "/tmp/names"))
  "The arguments of PROGRAM (:TAR, :7ZZ, :BSDTAR) reading or making archives
of KIND (*ARCHIVE-KINDS*) for ACTION on the archive ARCHIVE: made where it
really is, read as its copy at *ARCHIVE-SEEN-PATH*. :CREATE makes it of
NAMES, relative to the directory the program starts in, directories with all
in them and links as links: 7-Zip is given them after --, taken as they are,
no * or ? matched; tar and bsdtar read them from NAMES-FILE, each ended by a
null character. Reading, tar is asked for the number of each block, so that it
says how the archive ends (TAR-END-MISSING-P). LOCKED, it asks for a password
on its standard input and
locks the archive with it: zip with AES-256, 7z with its names locked too.
:LIST gives its contents, a line each (7-Zip's as its technical list,
SEVEN-ZIP-LISTING reads it; bsdtar's ending with the format it read).
:EXTRACT unpacks them into DIRECTORY. The files are yours, their modes as
your umask has them. None is written outside DIRECTORY nor through a link,
and those there already are left as they are. :TEST, 7-Zip's and bsdtar's,
has every file unpacked and let go, nothing written. 7-Zip is held to the
archive's format, read by KIND's :READER where it has one. An error when the
program compressing it is not there."
  (check-compressor kind)
  (let ((file (if (eq action :create)
                  (tuatara.io:path-join (tuatara.io:real-place (tuatara.io:parent-path archive))
                                        (tuatara.io:native-file-name archive))
                  *archive-seen-path*))
        (option (getf (rest kind) :option)))
    (ecase program
      (:tar
       (ecase action
         (:create (append (list "--create" "--file" file) (and option (list option))
                          (list "--null" "--verbatim-files-from" "--files-from" names-file)))
         (:list (append (list "--list" "--verbose" "--full-time" "--file" file) (and option (list option))
                        (list "--block-number")))
         (:extract (append (list "--extract" "--file" file) (and option (list option))
                           (list "--block-number" "--directory" directory "--no-same-owner"
                                 "--no-same-permissions" "--skip-old-files"
                                 "--delay-directory-restore")))))
      (:bsdtar
       (ecase action
         (:create (append (list "-c" "--format" (getf (rest kind) :made) "--file" file)
                          (and locked (list "--options" "zip:encryption=aes256"))
                          (list "--null" "-T" names-file)))
         (:list (list "-t" "-v" "-v" "--file" file))
         (:extract (list "-x" "--file" file "-C" directory "--no-same-owner" "--no-same-permissions" "-k"
                         "--no-xattrs" "--no-acls" "--no-fflags"))
         (:test (list "-x" "-O" "--file" file))))
      (:7zz
       (let ((switches (list (format nil "-t~a" (getf (rest kind) :reader (getf (rest kind) :type)))
                             "-sccUTF-8" "-bsp0" "-bso1" "-bse2")))
         (ecase action
           (:create (append (list "a" "-snl" "-spd") switches
                            (and locked (list "-p" (if (eq (first kind) :zip) "-mem=AES256" "-mhe=on")))
                            (list "--" file) names))
           (:list (append (list "l" "-slt") switches (list "--" file)))
           (:extract (append (list "x" (format nil "-o~a" directory) "-aos" "-snl") switches (list "--" file)))
           (:test (append (list "t") switches (list "--" file)))))))))

(defun bsdtar-format-checked (kind listing)
  "LISTING, what bsdtar listed of an archive of KIND (*ARCHIVE-KINDS*), ending
with the format it read; an error when that is not KIND's :FORMAT, as when a
file named and marked as one kind is read as another (a list of files to
copy, mtree)."
  (let* ((line (find-if (lambda (line) (uiop:string-prefix-p "Archive Format: " line))
                        (uiop:split-string listing :separator '(#\Newline)) :from-end t))
         (format (and line (subseq line (length "Archive Format: "))))
         (named (and format (subseq format 0 (or (position #\, format) (length format))))))
    (unless (and named (search (getf (rest kind) :format) named :test #'char-equal))
      (refuse "it was read as ~a, not as the ~a archive its first octets say it is: nothing unpacked"
              (if named (escape-controls named) "something else")
              (getf (rest kind) :words)))
    listing))

(defun seven-zip-listing (text)
  "7-Zip's technical list of an archive's contents (TEXT, from l -slt) as the
other lists are written, a line each: kind and permissions, owner and group
\(- when the archive keeps none), size, time to the second, name, and where a
link leads."
  (let ((blocks (let ((start (search (format nil "~%----------~%") text)))
                  (and start (cl-ppcre:split "\\n\\s*\\n" (subseq text (+ start 12)))))))
    (with-output-to-string (out)
      (dolist (block blocks)
        (let ((fields (loop for line in (uiop:split-string block :separator '(#\Newline))
                            for at = (search " = " line)
                            when at collect (cons (subseq line 0 at) (subseq line (+ at 3))))))
          (flet ((field (name) (cdr (assoc name fields :test #'string=))))
            (when (field "Path")
              (let* ((attributes (tuatara.text:split-words (or (field "Attributes") "")))
                     (unix (find-if (lambda (word) (and (= (length word) 10) (find (char word 0) "-dlbcps")))
                                    attributes))
                     (directory (or (equal (field "Folder") "+") (find "D" attributes :test #'string=)))
                     (time (or (field "Modified") ""))
                     (link (or (field "Symbolic Link") (field "Link"))))
                (format out "~a ~a/~a ~12@a ~a ~a~@[ -> ~a~]~%"
                        (or unix (if directory "d---------" "----------"))
                        (let ((user (field "User"))) (if (plusp (length user)) user "-"))
                        (let ((group (field "Group"))) (if (plusp (length group)) group "-"))
                        (or (field "Size") "")
                        (subseq time 0 (min 19 (length time)))
                        (field "Path")
                        (and (plusp (length link)) link))))))))))

(define-condition archive-locked (error)
  ((path :initarg :path :reader archive-locked-path :documentation "The archive."))
  (:report (lambda (c stream) (format stream "~a is locked with a password" (archive-locked-path c))))
  (:documentation "An archive is locked with a password, and none was given: it is asked for, then unpacked."))

(defun archive-locked-p (path kind program &optional copy)
  "True when the archive at PATH, of KIND (*ARCHIVE-KINDS*) read by PROGRAM
\(ARCHIVE-PROGRAM), needs a password to unpack that PROGRAM can take: a zip
archive with an entry locked (TUATARA.IO:ZIP-LOCKED-P, from its directory
alone) for bsdtar; for 7-Zip, any of its kinds whose list says so, or which
cannot be listed without one. Both read COPY, the archive's sealed copy
\(CALL-WITH-ARCHIVE-COPY), made here when not given. Takes time: call it in
the background."
  (flet ((locked (copy)
           (case program
             (:bsdtar (and (eq (first kind) :zip) (tuatara.io:zip-locked-p copy (tuatara.io:fd-size copy 0))))
             (:7zz (handler-case (search (format nil "~%Encrypted = +")
                                         (run-archive-program program kind (archive-arguments program kind :list path)
                                                              :copy copy :output-limit *archive-listing-limit*))
                     (archive-program-failed (e) (archive-program-locked-p e))
                     (refusal () nil))))))
    (if copy (locked copy) (call-with-archive-copy path #'locked))))

(defun archive-self-check-words ()
  "What lists and unpacks archives other than tar ones here, as \\[self-check]
says it: 7-Zip for the best of it."
  (let ((found (seven-zip)))
    (format nil "~a; ~a"
            (outside-program-self-check-words :archives "Zip, 7z, rar, ISO 9660 and cpio archives"
                                              (tuatara.io:sandbox-find-program "bsdtar"))
            (if found
                (format nil "7z, rar (when it reads them) and zip archives by ~a, 7-Zip ~{~d.~2,'0d~}, shut in~@[~a~]"
                        (first found) (second found)
                        (and (< (first (second found)) 25)
                             (format nil
                                     ": older than 25.00, it lacks fixes of its readers made since (CVE-2024-11477, ~
                                          CVE-2025-11001, CVE-2025-11002, CVE-2025-53816, CVE-2025-53817); shut in, ~
                                          it can harm nothing else, but is worth updating")))
                (format nil "7-Zip for the best of them, not found: ~a: ~a" (getf (outside-program :seven-zip) :what)
                        (outside-program-install-words :seven-zip))))))

(set-self-check-words :archive 'archive-self-check-words)

;;; Making

(defparameter *archive-names-limit* (* 1024 1024)
  "The most octets of names 7-Zip is given among its arguments to make one
archive, well within what the system lets a program be given.")

(defun archive-password-refusal (kind password)
  "Why PASSWORD cannot lock an archive of KIND, an entry of *ARCHIVE-KINDS*,
as words; NIL when it can. Only zip and 7z archives are locked, and only
with letters, digits, spaces and signs of plain ASCII, which 7-Zip and bsdtar
read alike: 7-Zip takes no other in a zip password, nor reads one back that
it wrote in a 7z one."
  (cond ((not (getf (rest kind) :made)) "a tar archive takes no password: name it .zip or .7z")
        ((string= password "") "no password was given")
        ((notevery (lambda (char) (char<= #\Space char #\~)) password)
         "a password takes only letters, digits, spaces and signs of plain ASCII, which every program reads alike")))

(defun paths-outermost (paths)
  "PATHS, in their order, without those within a directory also among them
\(TUATARA.IO:PATH-WITHIN-P), and each path given twice once: one in a
directory given goes in with the directory. Complexity: O(n log n) in the
number of PATHS."
  (let ((keyed (stable-sort (loop for path in paths
                                  for i from 0
                                  for clean = (tuatara.io:clean-path path :strict t)
                                  collect (cons (tuatara.io:slash-ended (string-right-trim "/" (or clean path))) i))
                            #'string< :key #'car))
        (dropped (make-array (length paths) :element-type 'bit :initial-element 0))
        (top nil))
    ;; sorted, the paths within a directory come right after it
    (dolist (entry keyed)
      (if (and top (uiop:string-prefix-p top (car entry)))
          (setf (sbit dropped (cdr entry)) 1)
          (setf top (car entry))))
    (loop for path in paths
          for i from 0
          when (zerop (sbit dropped i)) collect path)))

(defun write-archive (paths archive &key cancel replace password)
  "Pack PATHS, files and directories with all in them, links as links, into
the archive ARCHIVE, of the kind its name ends as (*ARCHIVE-KINDS*, those
ARCHIVE-MADE-P): a tar one, compressed as its name says, by tar; a zip or
7z one by 7-Zip, else bsdtar (ARCHIVE-PROGRAM). Each is kept inside with its
path below the deepest directory all of them are in. With PASSWORD a zip or
7z archive is locked (ARCHIVE-ARGUMENTS), the password given the program on
its standard input. The program sees PATHS alone (ARCHIVE-SHOWN) and
writes the archive in a new directory of its own beside ARCHIVE; it is given
ARCHIVE's name once whole, what is there already moved to the trash first
with REPLACE, and put back when the new one cannot have the name, or said to be
in the trash, and as what, when that fails too; nothing is left of the new one
when it fails or CANCEL's car turns true. An
error saying why when it does not work, the program to install among it
when there is none, before anything is written. A link lying directly in your
home directory is recorded with the time it is packed, not its own, and one
whose name or text is no UTF-8 is refused there. With one of PATHS untrusted,
or anything at any depth in them (UNTRUSTED-WITHIN), the archive is marked as come
from outside, as what is unpacked from it is then."
  (tuatara.io:with-places-looked-at-once ()
    (let* ((kind (or (archive-kind-of-name archive :made t)
                     (refuse "~a is not named as an archive made here is (~a)" (tuatara.io:native-file-name archive)
                             (archive-made-endings))))
           (refusal (and password (archive-password-refusal kind password)))
           (program (if refusal (refuse "~a" refusal) (archive-program kind :making t :locked (and password t))))
           (paths (paths-outermost paths))
           (root (paths-common-directory paths))
           (shown (multiple-value-list (archive-shown paths)))
           (passing (tuatara.io:slash-ended
                     (tuatara.io:path-join (tuatara.io:parent-path archive)
                                           (tuatara.io:part-name (tuatara.io:native-file-name archive)
                                                                 (tuatara.io:random-name)))))
           (made (tuatara.io:path-join passing (tuatara.io:native-file-name archive)))
           ;; a name no file packed from /tmp has
           (names-file (format nil "/tmp/.names-~a" (tuatara.io:random-name)))
           (names (mapcar (lambda (path) (subseq (string-right-trim "/" path) (length root))) paths))
           ;; looked for again once it is packed, as a program may bring something from outside meanwhile
           (origin (untrusted-within paths cancel)))
      (when (and (eq program :7zz)
                 (> (reduce #'+ names :key (lambda (name) (1+ (length (tuatara.text:string-octets name)))))
                    *archive-names-limit*))
        (refuse "~:d names are too many to give 7-Zip at once: mark the directories that hold them" (length names)))
      (tuatara.io:make-directory passing #o700)
      (unwind-protect
           (progn
             (run-archive-program program kind (archive-arguments program kind :create made :names names
                                                                  :locked (and password t) :names-file names-file)
                                  :cancel cancel
                                  :start (tuatara.io:real-place root)
                                  :directories (first shown)
                                  :links (second shown)
                                  :writable (list passing)
                                  :files (list (cons names-file (format nil "~{~a~c~}"
                                                                        (loop for name in names
                                                                              collect name collect (code-char 0)))))
                                  :password password)
             (when (and cancel (car cancel))
               (refuse "stopped"))
             (let ((old (and replace (tuatara.io:path-stamp archive :follow nil) (trash-path-untrusted archive))))
               (handler-case (call-keeping-untrusted made archive
                                                     (lambda (naming)
                                                       (funcall naming made archive)
                                                       (tuatara.io:rename-path made archive))
                                                     :origin (or origin (untrusted-within paths cancel)))
                 (error (e)
                   (when old
                     (handler-case (tuatara.io:put-back-from-trash old archive)
                       (error (why)
                         (refuse "~a; the old one could not be put back (~a): it is in the trash, as ~a"
                                 (tuatara.runtime:failure-words e :said t)
                                 (tuatara.runtime:failure-words why :said t) (abbreviated-path old)))))
                   (error e)))))
        (ignoring-errors-reported ("taking away ~a" passing)
          (tuatara.io:delete-tree passing)))
      archive)))

(defun untrusted-within (paths &optional cancel)
  "The first of PATHS, files and directories here, or of what the directories among them
hold at any depth, that is untrusted (SOURCE-UNTRUSTED-P), or NIL; links are not
followed. Refused once CANCEL's car turns true, before all was looked at. Complexity:
a few system calls for each directory and one for each other thing, and one pass over
*FROM-OUTSIDE*: not for the editor's thread."
  (or (find-if #'source-untrusted-p paths)
      (let ((tops (mapcar (lambda (path) (tuatara.io:slash-ended (place-kept-from-outside path))) paths)))
        (find-if (lambda (entry)
                   (and (some (lambda (top) (uiop:string-prefix-p top entry)) tops)
                        ;; the place of something moved away stays remembered
                        (tuatara.io:path-stamp (string-right-trim "/" entry) :follow nil :failure nil)))
                 (state-list-entries *from-outside*)))
      (dolist (path paths)
        (when (eq :directory (tuatara.io:path-kind path :follow nil))
          (unless (tuatara.io:walk-directory
                   (tuatara.io:slash-ended path)
                   (lambda (directory relative entry)
                     (declare (ignore relative))
                     (let ((path (if entry
                                     (tuatara.io:path-join directory (first entry))
                                     (string-right-trim "/" directory))))
                       (when (or (tuatara.io:path-xattr-p path *origin-mark*)
                                 (and (null entry) (or (untrusted-directory-of path) (untrusted-cache-p path)
                                                       (evidence-path-p path :follow t))))
                         (return-from untrusted-within path))
                       t))
                   :cancel cancel)
            (refuse "stopped"))))))

(defun archive-shown (paths)
  "What a program packing PATHS, files and directories, is shown of them, shut
in, as two values: the directories and files it is shown, each alone but a
symbolic link, packed as a link, by the directory it is in; and, for a link in
a directory that may not be shown (your home directory, say), the link itself, each
\(PATH . WHAT-IT-HOLDS), which the program is given as a link of its own
\(TUATARA.IO:SANDBOX-RUN). Refused, naming it, a link of that kind whose name
or text is no UTF-8: a program is passed no other."
  (let ((shown '()) (links '()))
    (dolist (path paths)
      (let ((text (tuatara.io:symlink-target path)))
        (cond ((null text) (push path shown))
              ((tuatara.io:shown-place-p (tuatara.io:parent-path path)) (push (tuatara.io:parent-path path) shown))
              ((flet ((escaped (string) (find-if (lambda (c) (<= #xDC80 (char-code c) #xDCFF)) string)))
                 (or (escaped path) (escaped text)))
               (refuse "the link ~a is in a directory not shown whole to a program shut in, ~
                        and its name or text is not UTF-8"
                       (tuatara.io:native-file-name path)))
              (t (push (cons (string-right-trim "/" path) text) links)))))
    (values (remove-duplicates (nreverse shown) :test #'string=) (nreverse links))))

;;; Unpacking

(defun extract-archive (archive directory &key cancel password)
  "Unpack the archive ARCHIVE, of a kind of *ARCHIVE-KINDS* told by its first
octets, into DIRECTORY, made when it is not there: its files yours, their
modes as your umask has them, no setuid bit kept, none written outside
DIRECTORY whatever names and links the archive holds, no named pipe or
device made. The program unpacking it writes only in a new directory of its own
in DIRECTORY, from which each thing is then moved into place, never over
what is there: a name there already is left as it is, and returned among the
second value, the names so left. Its links are made last, each judged where
it is made (PLACE-LINKS): one leading out of DIRECTORY or to evidence is not
made, so that none leads to your own files or to evidence; the third value
is their paths in the archive. What an unpacking stopped by the end of the
editor left in DIRECTORY is taken away first (REMOVE-UNPACKING-LEFT); a file
the archive holds named like one is not unpacked, and is among the second
value. An archive locked with a password is
opened with PASSWORD, tried first on all of it, so that a wrong one unpacks
nothing; without one, ARCHIVE-LOCKED is signalled. What it makes you may
write, move and delete (MAKE-EXTRACTED-WRITABLE). What it makes of an
untrusted archive is marked as come from outside (MARK-FROM-OUTSIDE), and
stays untrusted wherever it is unpacked. Stopped when CANCEL's car
turns true, or before the drive has less than *ARCHIVE-FREE-RESERVE* free
or room for too few more files (ARCHIVE-FILES-LEFT), said so. An error
saying why when it does not work; what was unpacked before stays, but for
such links. A tar archive without its end mark (TAR-END-MISSING-P) is such an
error too, everything that came out of it kept. The
programs read a sealed copy of ARCHIVE (CALL-WITH-ARCHIVE-COPY)."
  (call-with-archive-copy
   archive (lambda (copy)
             (let ((origin (untrusted-source archive)))
               ;; what it makes is known once it is unpacked, and given then
               (call-with-outside-names '() (lambda ()
                                              (extract-archive-copy archive copy directory cancel password origin))
                                        :origin-of (constantly origin))))))

(defun extract-archive-copy (archive copy directory cancel password origin)
  "Unpack the archive ARCHIVE, read from COPY, its sealed copy, into DIRECTORY,
as EXTRACT-ARCHIVE says, with CANCEL and PASSWORD as it has them. ORIGIN is ARCHIVE
when it is untrusted, else NIL."
  (tuatara.io:with-places-looked-at-once ()
    (let* ((*secret-at-hand* (or *secret-at-hand* (and password t)))
           (kind (archive-kind archive copy))
           (program (archive-program kind))
           (directory (tuatara.io:slash-ended directory))
           (made (not (tuatara.io:path-stamp directory :follow nil)))
           (passing nil) (left '()) (out '()))
      (when (and (null password) (archive-locked-p archive kind program copy))
        (error 'archive-locked :path archive))
      (when (eq program :bsdtar)
        (bsdtar-format-checked kind (run-archive-program program kind (archive-arguments program kind :list archive)
                                                         :cancel cancel :copy copy
                                                         :output-limit *archive-listing-limit*)))
      (when password
        ;; what it unpacks to is held to the room unpacking would have
        (let ((room (max 0 (archive-room-left (tuatara.io:real-path-or-parent directory)))))
          (handler-case (run-archive-program program kind (archive-arguments program kind :test archive)
                                             :cancel cancel :copy copy
                                             :password password :output-limit room :output-kept nil)
            (archive-program-failed (e)
              (if (eq (archive-program-outcome e) :too-much)
                  (refuse-archive-full directory)
                  (error e))))))
      (tuatara.io:ensure-directories directory)
      (when (and made origin) (mark-from-outside directory origin))
      (remove-unpacking-left directory)
      (setf passing (tuatara.io:slash-ended (tuatara.io:path-join directory (format nil ".unpacking.~a.~a.part"
                                                                                    (unpacking-run)
                                                                                    (tuatara.io:random-name)))))
      (tuatara.io:make-directory passing #o700)
      ;; each step after it is taken whatever the others do; the first error is the one said, a later one
      ;; goes to the debug log
      (let ((failure nil) (unpacked nil) (unpack-error nil) (cut nil))
        (flet ((attempt (function)
                 (handler-case (funcall function)
                   (error (e)
                     (if (or failure (not unpacked))
                         (tuatara.runtime:debug-report :error "cleaning up after unpacking ~a: ~a" archive
                                                       (tuatara.runtime:failure-words e))
                         (setf failure e))))))
          (unwind-protect (handler-case (setf cut (unpack-archive program kind archive copy passing cancel password)
                                                unpacked t)
                            (error (e) (setf unpack-error e)))
            (attempt (lambda () (make-extracted-writable passing)))
            ;; the links are made last, each judged where it is made, so that none is there before it is judged
            (attempt (lambda ()
                       (let ((links (take-out-links passing))
                             (unpacking-names (take-out-unpacking-names passing)))
                         (call-with-outside-names
                          (append (pieces-to-place passing directory)
                                  (loop for (relative) in links
                                        collect (cons passing (tuatara.io:path-join directory relative))))
                          (lambda ()
                            (setf left (append unpacking-names (move-into-place passing directory)))
                            (multiple-value-bind (taken not-made) (place-links links directory passing)
                              (setf left (append left taken) out not-made)))))))
            (attempt (lambda () (tuatara.io:delete-tree passing)))
            ;; a directory made for it that nothing went into is taken away again
            (when made
              (handler-case (sb-posix:rmdir (string-right-trim "/" directory))
                (sb-posix:syscall-error () nil)))))
        ;; what it did not make is said when it failed too
        (cond ((and unpack-error out)
               (refuse "~a; links not made, as they lead out of ~a or to evidence: ~{~a~^, ~}"
                       unpack-error (abbreviated-path directory) out))
              (unpack-error (error unpack-error))
              (cut (refuse "~a~@[; ~a~]; what came out of it stays~@[; left alone, as their names are ~
                            taken: ~{~a~^, ~}~]~
                            ~@[; links not made, as they lead out of it or to evidence: ~{~a~^, ~}~]"
                           +archive-cut-words+ failure left out))
              (failure (error failure))))
      (values directory left out))))

(sb-ext:defglobal **unpacking-run** nil
  "This run of the editor as the names of its unpacking directories record it
\(UNPACKING-RUN), made when first needed.")

(defun unpacking-run ()
  "This run of the editor as the name of a directory it unpacks into records
it, three words joined by dots: this machine (a checksum of its machine id,
so that the id itself is not written), this boot of it (its boot id) and the
run (TUATARA.IO:SCOPE-OWNER); 0 for a word that cannot be read."
  (or **unpacking-run**
      (flet ((read-id (path)
               (let ((octets (ignoring-errors-reported ("reading ~a" path) (tuatara.io:file-octets path :limit 256))))
                 (and octets (plusp (length octets)) (string-trim '(#\Newline) (tuatara.text:octets-string octets))))))
        (let ((machine (read-id "/etc/machine-id"))
              (boot (read-id "/proc/sys/kernel/random/boot_id")))
          (setf **unpacking-run**
                (format nil "~a.~a.~a"
                        (if machine (format nil "~(~36r~)" (tuatara.io:crc32 (tuatara.text:string-octets machine))) "0")
                        (if boot (remove #\- boot) "0")
                        (tuatara.io:scope-owner)))))))

(defun unpacking-name-p (name)
  "True when NAME has the form of a directory an archive is unpacked into,
.unpacking. at its start and .part at its end: no file an archive holds is
given such a name."
  (and (uiop:string-prefix-p ".unpacking." name) (uiop:string-suffix-p name ".part")))

(defun unpacking-left-p (name)
  "True when NAME is that of a directory an archive was being unpacked into,
.unpacking.MACHINE.BOOT.OWNER.NAME.part (UNPACKING-RUN), by a run of the
editor on this machine that has ended before it was done: in an earlier boot,
or one in this boot whose process is gone (TUATARA.IO:OWNER-ENDED-P). A
machine or boot not read (0) is never this one's."
  (let ((parts (uiop:split-string name :separator "."))
        (run (uiop:split-string (unpacking-run) :separator ".")))
    (and (= 7 (length parts))
         (string= "" (first parts)) (string= "unpacking" (second parts)) (string= "part" (seventh parts))
         (string/= "0" (first run)) (string/= "0" (second run))
         (string= (third parts) (first run))
         (or (string/= (fourth parts) (second run))
             (tuatara.io:owner-ended-p (fifth parts))))))

(defun remove-unpacking-left (directory)
  "Take away each directory in DIRECTORY that an archive was being unpacked
into by a run of the editor on this machine that ended before it was done
\(UNPACKING-LEFT-P), with all it holds, its links never followed: only a real
directory of yours, and nothing on a file system served by another machine
\(TUATARA.IO:FILE-SYSTEM-CLASS :REMOTE), where a run on another machine may
still be using it. Complexity: one pass over the names of DIRECTORY."
  (when (eq :local (tuatara.io:file-system-class (tuatara.io:path-file-system directory)))
    (dolist (name (tuatara.io:directory-names
                   directory :keep (lambda (octets)
                                     (and (> (length octets) 16) (= (aref octets 0) 46)
                                          (search (load-time-value (tuatara.text:string-octets ".unpacking.") t)
                                                  octets :end2 11)))))
      (let* ((path (tuatara.io:path-join directory name))
             (stamp (tuatara.io:path-stamp path :follow nil)))
        (when (and stamp (eq :directory (tuatara.io:stamp-kind stamp))
                   (= (tuatara.io:stamp-uid stamp) (sb-posix:getuid))
                   (unpacking-left-p name))
          (ignoring-errors-reported ("taking away ~a, left by an unpacking that did not end" name)
            (tuatara.io:delete-tree (tuatara.io:slash-ended path))))))))

(defun take-out-unpacking-names (directory)
  "Take away everything in DIRECTORY, the new directory an archive was just
unpacked into, or below it, whose name has the form of an unpacking
directory's (UNPACKING-NAME-P), with all it holds, so that no later unpacking
takes it for one left behind. Their paths from DIRECTORY. Complexity: one
walk of DIRECTORY."
  (let ((found '()))
    (walk-directory directory
                    (lambda (dir relative entry)
                      (destructuring-bind (&optional name kind size own stamp) entry
                        (declare (ignore size stamp))
                        (cond ((null entry) nil)
                              ((unpacking-name-p name)
                               (push (cons (tuatara.io:path-join dir name) (concatenate 'string relative name)) found)
                               nil)
                              (t (and (eq kind :directory) (not (eq own :symlink))))))))
    (dolist (entry found)
      (if (eq :directory (tuatara.io:path-kind (car entry) :follow nil))
          (tuatara.io:delete-tree (tuatara.io:slash-ended (car entry)))
          (tuatara.io:remove-file (car entry))))
    (nreverse (mapcar #'cdr found))))

(defun take-out-links (directory)
  "Take every symbolic link out of DIRECTORY, the new directory an archive was
just unpacked into, which nothing else writes in, and below it, a hard link
to one too: what is left holds no link. Each as (RELATIVE . TEXT), its path
from DIRECTORY and what it holds (NIL when that cannot be read), in the
order found. Complexity: one walk of DIRECTORY."
  (let ((found '()))
    (walk-directory directory
                    (lambda (dir relative entry)
                      (destructuring-bind (&optional name kind size own stamp) entry
                        (declare (ignore size stamp))
                        (cond ((null entry) nil)
                              ((eq own :symlink)
                               (let ((path (tuatara.io:path-join dir name)))
                                 (push (list path (concatenate 'string relative name)
                                             (tuatara.io:symlink-target path))
                                       found))
                               nil)
                              (t (eq kind :directory))))))
    (setf found (nreverse found))
    (dolist (link found)
      (tuatara.io:remove-file (first link)))
    (mapcar (lambda (link) (cons (second link) (third link))) found)))

(defun archive-link-leads-where (text place)
  "Where a link holding TEXT and lying at PLACE leads, as written: TEXT when it
is absolute, else TEXT after PLACE's directory; NIL for no TEXT."
  (and text (if (uiop:string-prefix-p "/" text) text (tuatara.io:path-join (tuatara.io:parent-path place) text))))

(defun archive-link-way-settled-p (to)
  "True when the way to TO, where a link leads as written from the root, is
settled now, so that nothing made later changes where it leads: each name on
it before the last is there, any link followed to its end
\(TUATARA.IO:REAL-PATH), and each .. comes after a real directory, no link.
Only the last name may be missing. Complexity: a look at each name of TO."
  (let ((names (remove "" (uiop:split-string to :separator "/") :test #'string=))
        (way ""))
    (loop for (name . more) on names
          always (cond ((string= name ".") t)
                       ((string= name "..")
                        (prog1 (or (string= way "") (eq :directory (tuatara.io:path-kind way :follow nil)))
                          (setf way (format nil "~a/.." way))))
                       (t (setf way (format nil "~a/~a" way name))
                          (or (null more) (tuatara.io:real-path way)))))))

(defun archive-link-text-plain-p (text)
  "True when TEXT, what a link holds, has no .. after a name (as name/..):
only a run of ../ at its start, which climbs from the link's own directory
and so moves with it. Where a .. after a name leads changes when that name is
renamed and something else is made in its place."
  (let ((named nil))
    (dolist (name (uiop:split-string text :separator "/") t)
      (cond ((string= name "..") (when named (return nil)))
            ((member name '("" ".") :test #'string=))
            (t (setf named t))))))

(defun archive-link-allowed-p (text relative directory passing)
  "True when a link holding TEXT may be made at RELATIVE, its path from
DIRECTORY, where an archive is unpacked from PASSING, the directory it was
unpacked into: the directory it lies in really is that one in DIRECTORY, no
link on its way; TEXT has no .. after a name (ARCHIVE-LINK-TEXT-PLAIN-P); its
way is settled (ARCHIVE-LINK-WAY-SETTLED-P); and what it leads to is within
DIRECTORY, nowhere in PASSING and no evidence
\(EVIDENCE-PATH-P), both as written, its . and .. taken out by their names
\(TUATARA.IO:PATH-WITHIN-P), and followed as the system follows it among what
DIRECTORY holds now (TUATARA.IO:REALLY-WITHIN-P)."
  (let* ((place (tuatara.io:path-join directory relative))
         (to (archive-link-leads-where text place))
         (slash (position #\/ relative :from-end t))
         (above (if slash (subseq relative 0 slash) ""))
         (top (tuatara.io:real-path directory)))
    (and to top
         (equal (tuatara.io:real-path (tuatara.io:path-join directory above))
                (tuatara.io:clean-path (format nil "~a/~a" top above) :strict t))
         (archive-link-text-plain-p text)
         (archive-link-way-settled-p to)
         (let ((written (tuatara.io:clean-path to :strict t)))
           (and written
                (or (tuatara.io:path-within-p written directory) (tuatara.io:path-within-p written top))
                (not (tuatara.io:path-within-p written passing))
                (not (evidence-path-p written))))
         (not (tuatara.io:path-within-p to passing))
         (tuatara.io:really-within-p to directory)
         (not (evidence-path-p to :follow t)))))

(defun place-links (links directory passing)
  "Make LINKS, each (RELATIVE . TEXT) as TAKE-OUT-LINKS gives them, in
DIRECTORY, where an archive unpacked into PASSING was moved, each where it
lay, judged there first (ARCHIVE-LINK-ALLOWED-P) and made only when allowed:
none leads out of DIRECTORY, into PASSING or to evidence. A link whose way
passes through another of LINKS is judged once that one is made, or found
not to be; those that pass through each other are not made. Then all made
are judged again in their places, and one that no longer passes is taken
away, until all do. What comes from outside is marked so
\(CALL-WITH-OUTSIDE-NAMES). Two values: the paths from DIRECTORY of those
left alone as their name is taken there, and of those not made.
Complexity: each link judged once in its place and once after, a link
through others followed each time."
  (let* ((places (make-hash-table :test 'equal))
         (links (coerce links 'vector))
         (count (length links))
         (made '()) (left '()) (refused '())
         (waiting (make-array count :initial-element 0))
         (after (make-array count :initial-element '())))
    (loop for (relative) across links
          for i from 0
          do (setf (gethash (tuatara.io:path-join directory relative) places) i))
    ;; which other links each one's way passes through, as written
    (loop for (relative . text) across links
          for i from 0
          for to = (archive-link-leads-where text (tuatara.io:path-join directory relative))
          when to
            do (loop for slash = (position #\/ to :start 1) then (position #\/ to :start (1+ slash))
                     for prefix = (subseq to 0 (or slash (length to)))
                     for j = (gethash prefix places)
                     when (and j (/= j i))
                       do (incf (aref waiting i)) (push i (aref after j))
                     while slash))
    (let ((ready (loop for i below count when (zerop (aref waiting i)) collect i)))
      (labels ((done (i)
                 (dolist (k (aref after i))
                   (when (zerop (decf (aref waiting k))) (push k ready)))))
        (loop while ready
              do (let* ((i (pop ready))
                        (relative (car (aref links i)))
                        (text (cdr (aref links i)))
                        (place (tuatara.io:path-join directory relative)))
                   (cond ((or (unpacking-name-p (tuatara.io:native-file-name place))
                              (tuatara.io:path-kind place :follow nil))
                          (push relative left))
                         ((archive-link-allowed-p text relative directory passing)
                          (handler-case (progn (call-keeping-untrusted passing place
                                                                       (lambda (naming)
                                                                         (funcall naming nil place)
                                                                         (tuatara.io:make-symbolic-link text place)))
                                               (push (cons place relative) made))
                            (tuatara.io:file-system-error () (push relative left))))
                         (t (push relative refused)))
                   (done i)))))
    ;; links through each other, never ready
    (loop for i below count
          unless (zerop (aref waiting i)) do (push (car (aref links i)) refused))
    (loop
      (let ((kept '()) (gone '()))
        (dolist (entry made)
          (if (archive-link-allowed-p (tuatara.io:symlink-target (car entry)) (cdr entry) directory passing)
              (push entry kept)
              (push entry gone)))
        (when (null gone) (return))
        (dolist (entry gone)
          (tuatara.io:remove-file (car entry))
          (push (cdr entry) refused))
        (setf made kept)))
    (values (nreverse left) (nreverse refused))))

(defun pieces-to-place (from to)
  "What MOVE-INTO-PLACE moves in one piece, as things are now, to move all in the
directory FROM into the directory TO, each (PATH . NEW-PATH), and as a second value
the names, from FROM, of what stays there, as something has its name in TO. A
directory whose name is a directory in TO already goes piece by piece. Complexity:
one examination of TO for each thing."
  (let ((pieces '()) (left '()))
    (labels ((look (from to within)
               (dolist (entry (tuatara.io:directory-entries from))
                 (destructuring-bind (name kind size own &rest more) entry
                   (declare (ignore kind size more))
                   (let* ((source (tuatara.io:path-join from name)) (target (tuatara.io:path-join to name))
                          (there (tuatara.io:path-kind target :follow nil))
                          (relative (concatenate 'string within name)))
                     (cond ((null there) (push (cons source target) pieces))
                           ((and (eq own :directory) (eq there :directory))
                            (look (tuatara.io:slash-ended source) (tuatara.io:slash-ended target)
                                  (concatenate 'string relative "/")))
                           (t (push relative left))))))))
      (look from to ""))
    (values (nreverse pieces) (nreverse left))))

(defun move-into-place (from to)
  "Move each thing in the directory FROM into the directory TO, never over what is
there (TUATARA.IO:RENAME-PATH): a directory whose name is a directory there
already has what it holds moved into that one the same way; anything else
whose name is there stays in FROM (PIECES-TO-PLACE). What comes from outside is
marked so (CALL-WITH-OUTSIDE-NAMES). The names so left, from FROM."
  (multiple-value-bind (pieces left) (pieces-to-place from to)
    (call-with-outside-names
     pieces
     (lambda ()
       (loop for (source . target) in pieces
             do (handler-case (call-keeping-untrusted source target
                                                      (lambda (naming)
                                                        (funcall naming source target)
                                                        (tuatara.io:rename-path source target)))
                  (tuatara.io:file-system-error (e)
                    ;; something put there since the look
                    (if (tuatara.io:path-kind target :follow nil)
                        (push (subseq source (length from)) left)
                        (error e)))))))
    left))

(defun make-extracted-writable (directory)
  "Give everything in DIRECTORY, the directory an archive was just unpacked into,
the modes your umask allows (TUATARA.IO:UMASK-BITS), whatever program unpacked
it. Everything has the owner's write bit, its directories the owner's read and
enter bits too, and no setuid or setgid bit. So what an archive put there with
other modes can be moved and deleted and runs as no one else. Links are neither
followed nor changed."
  (flet ((set-bits (path stamp bits)
           (let* ((mode (logand (tuatara.io:stamp-mode stamp) #o7777))
                  (wanted (logior (logand mode (lognot (logior #o6000 (tuatara.io:umask-bits)))) bits)))
             (when (/= mode wanted)
               ;; a drive without permissions, a memory stick's, keeps what it gives every file
               (ignoring-errors-reported ("changing the permissions of ~a" path)
                 (tuatara.io:set-path-mode path wanted))))))
    (walk-directory directory
                    (lambda (dir relative entry)
                      (declare (ignore relative))
                      (destructuring-bind (&optional name kind size own stamp) entry
                        (declare (ignore size))
                        (when (and entry stamp (not (eq own :symlink)))
                          (let ((path (tuatara.io:path-join dir name)))
                            (if (eq kind :directory)
                                (progn (set-bits path stamp #o700) t)
                                (progn (set-bits path stamp #o200) nil)))))))))

(defparameter *archive-least-files-left* 10000
  "The fewest more files the drive an archive is unpacked onto keeps room for
\(ARCHIVE-FILES-LEFT): unpacking stops before it has room for fewer than
these, or than 1 in 100 of all it holds, whichever is more, so that an
archive of many empty files cannot use up the drive's room for files.")

(defun archive-files-left (directory)
  "How many more files unpacking may make on the drive holding DIRECTORY
before it has room for fewer than it keeps (*ARCHIVE-LEAST-FILES-LEFT*, or
1 in 100 of all it holds when more); NIL for a drive that keeps no count."
  (multiple-value-bind (free total) (tuatara.io:free-inodes directory)
    (and free (- free (max *archive-least-files-left* (floor total 100))))))

(defun archive-room-left (directory)
  "The octets unpacking may still write on the drive holding DIRECTORY before
it has less than *ARCHIVE-FREE-RESERVE* free."
  (- (or (tuatara.io:free-octets directory) most-positive-fixnum) *archive-free-reserve*))

(defun refuse-archive-full (directory)
  "Say no to unpacking more into DIRECTORY, whose drive has too little room for
what is left: how much is free, and how much is kept when a reserve is
\(*ARCHIVE-FREE-RESERVE*)."
  (let ((free (tuatara.io:free-octets directory)))
    (refuse "unpacking stopped: the drive of ~a has too little room~@[, ~a free~]~@[; ~a is kept ~
             (*archive-free-reserve*)~]"
            (abbreviated-path directory) (and free (tuatara.text:octets-words free))
            (and (plusp *archive-free-reserve*) (tuatara.text:octets-words *archive-free-reserve*)))))

(defun unpack-archive (program kind archive copy directory cancel password)
  "Unpack ARCHIVE, of KIND (*ARCHIVE-KINDS*), read from COPY, its sealed copy,
into DIRECTORY, a new empty directory, by PROGRAM (ARCHIVE-PROGRAM), with
PASSWORD, as EXTRACT-ARCHIVE says: stopped when CANCEL's car turns true, or
before the drive has less than *ARCHIVE-FREE-RESERVE* free or room for too
few more files (ARCHIVE-FILES-LEFT), said so. True when it is a tar archive
that ends without its end mark (TAR-END-MISSING-P)."
  (flet ((room-left () (archive-room-left directory))
         (files-left () (or (archive-files-left directory) most-positive-fixnum))
         (full () (refuse-archive-full directory))
         (crowded ()
           (refuse "unpacking stopped: the drive of ~a would have room for too few more files: ~
                    the larger of ~:d and 1 in 100 of all it holds is kept"
                   (abbreviated-path directory) *archive-least-files-left*)))
    (unless (plusp (room-left)) (full))
    (unless (plusp (files-left)) (crowded))
    ;; the program is stopped by the watch below once the drive is nearly
    ;; full or has room for too few more files, and held to files no larger
    ;; than the room there was at its start
    (let* ((stop (list nil)) (filled nil) (many nil) (done nil)
           (watch (tuatara.runtime:make-guarded-thread
                   (lambda ()
                     (loop until done
                           do (cond ((and cancel (car cancel)) (setf (car stop) t))
                                    ((not (plusp (room-left))) (setf filled t (car stop) t))
                                    ((not (plusp (files-left))) (setf many t (car stop) t)))
                              (sleep 0.2)))
                   :name "tuatara archive room")))
      (unwind-protect
           (handler-case (let ((printed
                             (run-archive-program program kind
                                                  (archive-arguments program kind :extract archive
                                                                     :directory (tuatara.io:real-place directory))
                                                  :cancel stop :copy copy
                                                  :writable (list directory)
                                                  :file-limit (room-left) :least-free *archive-free-reserve*
                                                  ;; unpacking, tar prints how the archive ends and no more
                                                  :output-limit (and (eq program :tar) 65536)
                                                  :password password)))
                           (and (eq program :tar) (tar-end-missing-p printed kind copy)))
             (error (e)
               (cond ((or filled
                          (and (typep e 'archive-program-failed) (eq (archive-program-outcome e) :full))
                          ;; stopped by the limit on a file's size (the room there was) with little room now
                          (and (typep e 'archive-program-failed)
                               (member (archive-program-outcome e) '(:too-much :file-limit))
                               (< (room-left) (* 64 1024 1024))))
                      (full))
                     ((or many (not (plusp (files-left)))) (crowded))
                     (t (error e)))))
        (setf done t)
        (sb-thread:join-thread watch :default nil)))))

(defun archive-listing (archive &key cancel)
  "What the archive ARCHIVE holds, of a kind of *ARCHIVE-KINDS* told by its
first octets, a line each: its kind and permissions, owner and group, size,
time and name, where a link leads. A tar archive's lines are as tar --list
--verbose writes them, and 7-Zip's are in the same columns, times to the
second. bsdtar's are as it writes them, times to the minute (the year for one
more than half a year away), followed by the format it read last. A character
that cannot be shown, or that would turn the direction a line is drawn in, is
written as its code. Nothing is unpacked; the program, shut in, sees only a
sealed copy of the archive (CALL-WITH-ARCHIVE-COPY). Stopped when CANCEL's
car turns true; an error saying why when it cannot be read, is locked with a
password 7-Zip needs, is read as another format than it is, or the list is
longer than *ARCHIVE-LISTING-LIMIT*. The list of a tar archive that ends
without its end mark (TAR-END-MISSING-P) begins by saying so."
  (call-with-archive-copy
   archive
   (lambda (copy)
     (let* ((kind (archive-kind archive copy))
            (program (archive-program kind))
            (tar (eq program :tar))
            (text (run-archive-program program kind (archive-arguments program kind :list archive)
                                       :cancel cancel :copy copy :output-limit *archive-listing-limit*))
            (lines (tuatara.text:split-words (case program
                                               (:7zz (seven-zip-listing text))
                                               (:bsdtar (bsdtar-format-checked kind text))
                                               (t text))
                                             '(#\Newline))))
       (format nil "~@[Not known to be whole: ~a.~%~%~]~{~a~%~}"
               (and tar (tar-end-missing-p text kind copy) +archive-cut-words+)
               (mapcar #'escape-controls (if tar (tar-list-lines lines) lines)))))))

;;; Shown in a buffer

(defvar *archive-listings* '()
  "The buffers listing what an archive holds.")

(define-record (archive-listing-job (:include tuatara.runtime:job) (:constructor make-archive-listing-job (buffer path))
                                   (:copier nil))
  "What the archive at PATH holds being listed for BUFFER, a job; TEXT, the list
made."
  (path nil :documentation "The path of the archive that ARCHIVE-LISTING-JOB lists.")
  (text nil :documentation "The list made for ARCHIVE-LISTING-JOB, NIL until it is done."))

(tuatara.runtime:define-job-words archive-listing-job
  :doing "Listing the archive"
  :description (format nil "Listing what ~a holds" (tuatara.io:native-file-name (archive-listing-job-path job)))
  :verb "list the archive"
  :left-words "nothing listed"
  :at-exit :quiet)

(defmethod tuatara.runtime:job-take-in ((job archive-listing-job))
  "Show what the archive holds, or say why it could not be listed."
  (show-reading-result job (archive-listing-job-path job) (archive-listing-job-text job)
                       (lambda (why) (format nil "~a~%" why))))

(define-command rimu-archive-list (:cursors :once)
  "Show what the archive shown holds, in a buffer of its own, which \\`q'
closes: the entry on the line in a list of a directory
\(\\<rimu-mode>\\[rimu-archive-list] there); with \\[universal-argument], or
where there is none, asked for. A tar archive, plain or compressed with gzip,
bzip2, xz or zstd, a zip, 7z, rar, ISO 9660 or cpio one, told by what it holds,
whatever its name; a file of none of these kinds is refused, said so. A line
each: kind and permissions, owner and group, size, time, name, and where a link
leads; times to the second for tar archives and for those 7-Zip reads (zip, 7z
and rar, where it is installed), to the minute for those bsdtar reads, which
also says the format it read. A character that would hide another or turn a
line's direction is written as its code. The list of a tar archive that ends
without its end mark, as one cut short may, begins by saying that files may be
missing. Nothing is unpacked: tar, 7-Zip or
bsdtar reads it in the background, shut in the sandbox."
  (let* ((path (shown-file-argument "List archive: " :copy t))
         (stamp (tuatara.io:path-stamp path)))
    (cond ((null stamp) (refuse "~a is not there" (abbreviated-path path)))
          ((not (eq (tuatara.io:stamp-kind stamp) :regular)) (refuse "~a is not a regular file: nothing listed"
                                                                     (abbreviated-path path)))
          (t (let ((name (tuatara.io:native-file-name path)))
               (show-buffer
                (reading-buffer '*archive-listings* (lambda (b) (tuatara.buffer:buffer-local b 'archive-listing)) path
                                (format nil "*Archive: ~a*" name)
                                (format nil "Listing what ~a holds...~%" name)
                                'special-mode
                                (lambda (buffer)
                                  (setf (tuatara.buffer:buffer-local buffer 'archive-listing) path
                                        (tuatara.buffer:buffer-local buffer :text-of-file) path)
                                  (tuatara.runtime:start-job-thread
                                   (make-archive-listing-job buffer path)
                                   (lambda (job)
                                     (setf (archive-listing-job-text job)
                                           (archive-listing (archive-listing-job-path job)
                                                            :cancel (tuatara.runtime:job-cancel job))))
                                   :name "tuatara archive listing")))))))))
