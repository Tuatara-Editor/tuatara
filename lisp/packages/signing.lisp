;;;; lisp/packages/signing.lisp --- Who signed a version fetched, and whom a source is trusted by.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Who signed the commit or tag a package was fetched at is read from git's own
;;;; check; the signer of a source's first version taken is remembered, and a later
;;;; version signed by another, or unsigned when it was signed, is refused until
;;;; the source is trusted again.

(in-package #:tuatara.packages)

(define-setting *package-check-signatures* t
  "Whether a package's versions are taken only when signed by a key you trust.
- t: who signed each version is checked, and only those that M-x
  package-trust-again and the signers of a source (:signers) allow are taken.
- nil: nothing is checked. Every version of every source is taken, signed by
  any key, a key your keyring lacks or no one, and nothing is remembered of
  who signed it. Only for a machine where the sources are trusted by other
  means."
  :values boolean)

(defun trust-line (entry)
  "The line of the trust file for ENTRY, (WHERE SIGNER NAME KEY)."
  (destructuring-bind (where signer name key) entry
    (format nil "~a~c~a~c~a~c~a" (escape-path where) #\Tab signer #\Tab (escape-path (or name "")) #\Tab (or key ""))))

(defun parse-trust-line (line)
  "The entry LINE of the trust file writes, (WHERE SIGNER NAME KEY), or NIL
for a line that makes no sense. SIGNER a key's fingerprint or \"unsigned\",
NAME the signer's name or NIL, KEY a secure shell (SSH) signer's key or NIL;
SIGNER is key: and a GNU Privacy Guard (GPG) key's fingerprint for a source
whose first version was signed by a key your keyring lacks. Fields after those
are passed over \(STATE-LINE-FIELDS)."
  (let ((fields (state-line-fields line)))
    (when (<= 4 (length fields))
      (destructuring-bind (where signer name key &rest later) fields
        (declare (ignore later))
        (and (plusp (length where))
             (signer-fingerprint-p signer :stored t)
             (or (zerop (length key)) (cl-ppcre:scan "^[a-z0-9@.-]{1,64} [A-Za-z0-9+/]+={0,2}$" key))
             (list (unescape-path where) signer (let ((name (unescape-path name))) (and (plusp (length name)) name))
                   (and (plusp (length key)) key)))))))

(define-state-list *package-trust* "package-trust" 'parse-trust-line 'trust-line '*packages-kept*
                   :header (format nil "# The sources of packages trusted, the latest first: the address; who signed~%~
                       # the versions taken from it, a key's fingerprint, or unsigned; the signer's~%~
                       # name; an SSH signer's key. M-x package-trust-again forgets a source's.~%")
                   :path-of #'first :fields 4 :trust t :line-key (field-line-key 4 0))

(defvar *signers-loading* '()
  "Who signed the packages being loaded now whose source does not have that signer
remembered yet, each (KEY . ENTRY): what the package is known by, and the entry of
*PACKAGE-TRUST* it gets once loaded. In this session alone, so that a loading that
fails, or an editor that ends meanwhile, leaves nothing remembered.")

(defun trusted-of-source (where)
  "The entry of *PACKAGE-TRUST* a version of the source WHERE is judged by: the one
remembered, or, while that names no key held yet, that of a package of the source
being loaded now (*SIGNERS-LOADING*), a signed one first. NIL when there is none."
  (let ((remembered (state-list-find *package-trust* where))
        (loading (loop for (nil . entry) in *signers-loading*
                       when (string= (first entry) where) collect entry)))
    (flet ((signed-p (entry)
             (not (or (string= (second entry) "unsigned") (uiop:string-prefix-p "key:" (second entry))))))
      (if (and remembered (signed-p remembered))
          remembered
          (or (find-if #'signed-p loading) remembered (first loading))))))

(defun package-signers-file (where)
  "The allowed signers file git checks the secure shell (SSH) signatures of
the source WHERE against, kept beside its packages."
  (format nil "~a.allowed-signers" (package-source-directory where)))

(defun write-package-signers-file (where)
  "Write the allowed signers file of the source WHERE (PACKAGE-SIGNERS-FILE)
anew: the secure shell (SSH) key trusted for it (*PACKAGE-TRUST*), or nothing.
Returns its name."
  (let ((file (package-signers-file where))
        (trusted (state-list-find *package-trust* where)))
    (tuatara.io:ensure-private-directory (directory-namestring file))
    (tuatara.io:write-private-file file (if (fourth trusted) (format nil "trusted namespaces=\"git\" ~a~%"
                                                                     (fourth trusted)) ""))
    file))

(defun signature-block (text kind)
  "Where the signature of the git object TEXT, of KIND :commit or :tag, lies
in it, as two values, its start and end: a commit's on its header's line
gpgsig (or gpgsig-sha256) and those after it, before the blank line that
ends the header, never another header's (mergetag); a tag's the last block of
its text, where git appends it. NIL when it has none there."
  (let ((header-end (or (search (format nil "~%~%") text) (length text))))
    (multiple-value-bind (begin end)
        (if (eq kind :commit)
            (let* ((line (cl-ppcre:scan "(?m)^gpgsig(?:-sha256)? -----BEGIN " text :end header-end))
                   (begin (and line (search "-----BEGIN " text :start2 line :end2 header-end))))
              (values begin (and begin (search "-----END " text :start2 begin :end2 header-end))))
            (let ((begin (search "-----BEGIN " text :from-end t)))
              (values begin (and begin (search "-----END " text :start2 begin)))))
      (when end
        (values begin (or (position #\Newline text :start end) (length text)))))))

(defun ssh-signature-key (text kind)
  "The public key the secure shell (SSH) signature of the git object TEXT, of
KIND :commit or :tag (SIGNATURE-BLOCK), was made with, as an allowed
signers file writes it (TYPE BASE64), read from the signature's own octets;
NIL when it has none."
  (multiple-value-bind (begin end) (signature-block text kind)
    (let ((mark "-----BEGIN SSH SIGNATURE-----"))
      (when (and begin (tuatara.text:string-at-p mark text begin))
        (let* ((octets (tuatara.text:base64-octets
                        (tuatara.text:string-octets (subseq text (+ begin (length mark))
                                                            (search "-----END" text :start2 begin :end2 end)))))
               (size (tuatara.text:octets-integer octets 10 4 :big-endian t)))
          (when (and size (tuatara.text:octets-at-p octets "SSHSIG") (<= (+ 14 size) (length octets)))
            (let* ((blob (subseq octets 14 (+ 14 size)))
                   (type-size (tuatara.text:octets-integer blob 0 4 :big-endian t))
                   (type (and type-size
                              (<= (+ 4 type-size) (length blob))
                              (tuatara.text:octets-ascii blob 4 (+ 4 type-size)))))
              (and type (cl-ppcre:scan "^[a-z0-9@.-]{1,64}$" type)
                   (format nil "~a ~a" type (tuatara.text:base64-string blob))))))))))

(defun ssh-signature-p (text kind)
  "True when the signature of the git object TEXT, of KIND :commit or :tag, is
a secure shell (SSH) one."
  (let ((begin (signature-block text kind)))
    (and begin (string= "-----BEGIN SSH SIGNATURE-----" text :start2 begin :end2 (min (length text) (+ begin 29))))))

(defun plain-name (text)
  "TEXT, a signer's name as a key gives it, on one line and without the
characters that change how text is laid out (right to left, hidden ones), so
that it shows as it is; NIL for NIL or nothing left."
  (let ((name (tuatara.text:one-line (and text (remove-if (lambda (c) (eq (sb-unicode:general-category c) :cf))
                                                          text)))))
    (and name (plusp (length name)) (tuatara.display:shorten-string name 80))))

(defun commit-signature (fields object)
  "The signature of a commit, as PACKAGE-SIGNATURE gives it, from FIELDS,
what git's log said of it (%G?, %GF, %GP, %GS and %GK), and OBJECT, the
commit's object; :ERROR when it is signed but git could not say by whom. A
GNU Privacy Guard (GPG) signature whose key your keyring lacks is :UNCHECKED,
its key's fingerprint left to MISSING-KEY; one that holds but has expired, or
was made by a key that has (grades X and Y), is :EXPIRED."
  (destructuring-bind (&optional (grade "") subkey primary signer key-id &rest more) fields
    (declare (ignore more))
    (let ((ssh (ssh-signature-p object :commit))
          (signed (signature-block object :commit)))
      (cond ((member grade '("G" "U" "X" "Y") :test #'string=)
             (list :status (if (member grade '("X" "Y") :test #'string=) :expired :good)
                   :expired (cond ((string= grade "X") :signature) ((string= grade "Y") :key))
                   :fingerprint (signer-fingerprint (if (plusp (length primary)) primary subkey))
                   :subkey (and (plusp (length subkey)) (signer-fingerprint subkey))
                   :name (and (not ssh) (plain-name signer))
                   :key (and ssh (ssh-signature-key object :commit))))
            ((member grade '("B" "R") :test #'string=) (list :status :bad))
            ((and (string= grade "E") (not ssh) (cl-ppcre:scan "^[0-9A-Fa-f]{16,64}$" key-id))
             (list :status :unchecked))
            ((and (string= grade "N") (not signed)) (list :status :none))
            (t (list :status :error))))))

(defun tag-signature (said object)
  "The signature of a tag, as PACKAGE-SIGNATURE gives it, from SAID, what git
verify-tag --raw said of it, and OBJECT, the tag's object: :EXPIRED for one
that holds but has expired (EXPSIG) or was made by a key that has (EXPKEYSIG).
A tag holds one signature: one with more is :BAD when any of them does not
hold, else :ERROR."
  (if (ssh-signature-p object :tag)
      (let ((good (nth-value 1 (cl-ppcre:scan-to-strings
                                "(?m)^Good \"git\" signature (?:for \\S+ )?with \\S+ key (SHA256:[A-Za-z0-9+/=]+)$"
                                said))))
        (if good
            (list :status :good :fingerprint (aref good 0) :key (ssh-signature-key object :tag))
            (list :status :bad)))
      (let* ((signatures (gpg-signatures (gpg-status-lines said)))
             (signature (and (null (rest signatures)) (first signatures))))
        (case (getf signature :status)
          ((:good :expired :expired-key)
           (let ((expired (case (getf signature :status) (:expired :signature) (:expired-key :key))))
             (if (getf signature :fingerprint)
                 (list :status (if expired :expired :good) :expired expired
                       :fingerprint (signer-fingerprint (getf signature :primary))
                       :subkey (signer-fingerprint (getf signature :fingerprint))
                       :name (plain-name (getf signature :name)))
                 (list :status :error))))
          ((:bad :revoked) (list :status :bad))
          (:missing (let ((key (missing-key said)))
                      (if key (list :status :unchecked :key-id key) (list :status :error))))
          (t (if (find-if (lambda (one) (member (getf one :status) '(:bad :revoked))) signatures)
                 (list :status :bad)
                 (list :status :error)))))))

(defun missing-key (said)
  "The fingerprint of the key that made a GNU Privacy Guard (GPG) signature your
keyring lacks, from SAID, all that gpg wrote, when it speaks of that signature
alone. It is the issuer's fingerprint ERRSIG gives, 40 or 64 hexadecimal
digits: the signing key itself, a subkey or the primary key. It is NIL when
gpg did not give it, as for an old signature naming only a 64-bit ID, which is
too short to hold to."
  (let* ((signatures (gpg-signatures (gpg-status-lines said)))
         (fingerprint (and (null (rest signatures)) (eq (getf (first signatures) :status) :missing)
                           (getf (first signatures) :issuer))))
    (and fingerprint (signer-fingerprint-p fingerprint) (signer-fingerprint fingerprint))))

(defun tag-object-names-p (object tag)
  "True when OBJECT, a tag's object, names itself TAG in its header (its tag
line, before the blank line that ends the header), whatever its message says."
  (and (cl-ppcre:scan (format nil "(?m)^tag ~a$" (cl-ppcre:quote-meta-chars tag)) object
                      :end (or (search (format nil "~%~%") object) (length object)))
       t))

(defparameter *package-check-seconds* 120
  "The most seconds checking who signed a package's version may take, git
with gpg or ssh-keygen, before it is ended and the version not taken.")

(defun fetched-by-tag-p (directory tag)
  "True when the repository in DIRECTORY was last fetched by the tag TAG, as
its FETCH_HEAD says: one checked out by its tag; NIL for one fetched by its
commit or by another name."
  (let* ((file (format nil "~a.git/FETCH_HEAD" directory))
         (text (tuatara.io:file-text file :missing nil))
         (line (and text (subseq text 0 (or (position #\Newline text) (length text)))))
         (after (and line (position #\Tab line))))
    (and after (uiop:string-prefix-p (format nil "~c~ctag '~a' of " #\Tab #\Tab tag) (subseq line after)))))

(defun package-signature (directory commit tag where)
  "Who signed COMMIT of the repository at WHERE, kept in DIRECTORY: the tag
TAG it was fetched by now when that is signed (its object, FETCH_HEAD, naming
TAG and COMMIT), else the commit. With TAG, a repository not fetched by TAG
\(FETCHED-BY-TAG-P) is not checked: it gives :ERROR, never the commit's own
signature in the tag's place. Git does the check, with gpg and your keyring
for a GNU Privacy Guard (GPG) signature, and with ssh-keygen and the allowed
signers file of the key trusted for WHERE for a secure shell (SSH) one
\(WRITE-PACKAGE-SIGNERS-FILE). Nothing of the repository is run. Returns a
list. :STATUS is :GOOD, :BAD (it does not hold, or its key is revoked),
:EXPIRED (it holds, but :EXPIRED, :SIGNATURE or :KEY, has expired), :UNCHECKED
\(by a GPG key your keyring lacks, its fingerprint :KEY-ID), :NONE (unsigned)
or :ERROR (signed, but git could not say by whom). The list also has
:FINGERPRINT (the primary key's), :SUBKEY and :NAME, with :VOUCHED true when gpg
holds that name of the key valid, and :BEFORE, the name so held of the key trusted
for WHERE when that is another. For an SSH key it has
:KEY of a good one, the key seen to have made the signature."
  (labels ((git (allowed &rest arguments)
             (multiple-value-bind (octets ok too-large said)
                 (run-git-program (git-for-packages) directory arguments
                                  :environment (git-network-environment `(("gpg.ssh.allowedSignersFile" ,allowed)))
                                  :errors t :seconds *package-check-seconds*)
               (declare (ignore ok too-large))
               (values (if octets (tuatara.text:octets-string octets) "") (or said ""))))
           (trimmed (text) (string-trim '(#\Newline #\Space) text))
           (check (allowed tag-object)
             (if tag-object
                 (tag-signature (nth-value 1 (git allowed "verify-tag" "--raw" "FETCH_HEAD")) tag-object)
                 (commit-signature (uiop:split-string (trimmed (git allowed "log" "-1"
                                                                    "--format=%G?%x00%GF%x00%GP%x00%GS%x00%GK" commit))
                                                      :separator (list (code-char 0)))
                                   (git allowed "cat-file" "commit" commit)))))
    (when (and tag (not (fetched-by-tag-p directory tag)))
      (return-from package-signature (list :status :error :why (format nil "it was not fetched by its tag ~a" tag))))
    (let* ((allowed (write-package-signers-file where))
           (object (and tag (string= "tag" (trimmed (git allowed "cat-file" "-t" "FETCH_HEAD")))
                        (git allowed "cat-file" "tag" "FETCH_HEAD")))
           (tag-object (and object (signature-block object :tag) object)))
      (when (and tag-object
                 (not (and (tag-object-names-p tag-object tag)
                           (string= commit
                                    (trimmed (git allowed "rev-parse" "--verify" "--quiet" "FETCH_HEAD^{commit}"))))))
        (return-from package-signature (list :status :error :why "its tag object names another tag or commit")))
      (let ((signature (check allowed tag-object)))
        (when (and (eq (getf signature :status) :unchecked) (not (getf signature :key-id)))
          (let ((key (missing-key (nth-value 1 (git allowed "verify-commit" "--raw" commit)))))
            (setf signature (if key (list :status :unchecked :key-id key) (list :status :error)))))
        ;; the key read from the signature is kept only once git has seen it make the signature
        (when (getf signature :key)
          (let ((alone (format nil "~a-check-~a" (package-signers-file where) (tuatara.io:random-name))))
            (unwind-protect
                 (progn
                   (tuatara.io:write-private-file alone
                                                  (format nil "trusted namespaces=\"git\" ~a~%" (getf signature :key)))
                   (let ((again (check alone tag-object)))
                     (unless (and (eq (getf again :status) :good)
                                  (equal (getf again :fingerprint) (getf signature :fingerprint))
                                  (if tag-object
                                      (search "signature for trusted with"
                                              (nth-value 1 (git alone "verify-tag" "--raw" "FETCH_HEAD")))
                                      (string= "G" (trimmed (git alone "log" "-1" "--format=%G?" commit)))))
                       (setf (getf signature :key) nil))))
              (delete-if-there alone))))
        (signature-with-vouched-name signature (trusted-of-source where))))))

(defun signature-with-vouched-name (signature &optional trusted)
  "SIGNATURE (PACKAGE-SIGNATURE) with a name of the key gpg holds valid for its
:NAME, and :VOUCHED true, when there is one (GPG-VOUCHED-NAMES): the name git and
gpg give is the first of the key's, which its owner chooses. The name remembered
with TRUSTED, the entry of *PACKAGE-TRUST* of its source, is given as :BEFORE when
another key signed this and gpg holds that name valid too. Runs gpg."
  (flet ((names (fingerprint)
           (mapcar (lambda (entry) (plain-name (cdr entry))) (gpg-vouched-names (string-upcase fingerprint)))))
    (let ((names (and (getf signature :name) (names (getf signature :fingerprint))))
          (before (and (third trusted) (not (equal (second trusted) (getf signature :fingerprint)))
                       (find (third trusted) (names (second trusted)) :test #'equal))))
      (append (and before (list :before before))
              (if (first names)
                  (list* :vouched t
                         :name (or (find (getf signature :name) names :test #'equal) (first names))
                         (alexandria:remove-from-plist signature :name))
                  signature)))))

(defun signer-words (signature)
  "Who signed a version, as SIGNATURE (PACKAGE-SIGNATURE) says, in words."
  (let* ((fingerprint (getf signature :fingerprint))
         (signed (if (getf signature :name)
                     (format nil "signed by ~:[a key that calls itself ~a, a name nobody vouches for~;~a~] (key ~a)"
                             (getf signature :vouched) (getf signature :name) fingerprint)
                     (format nil "signed by the key ~a" fingerprint))))
    (ecase (getf signature :status)
      (:good signed)
      (:expired (if (eq (getf signature :expired) :key)
                    (format nil "~a, but that key has expired: its owner renews it~@[ (~a has the newest)~], you ~
                                 import it anew (M-x gpg-keys-import), then you fetch it again (M-x package-update)"
                            signed (and (tuatara-editor-key-p fingerprint) *tuatara-editor-key-address*))
                    (format nil "~a, but the signature has expired: it is signed anew, then you fetch it again"
                            signed)))
      (:unchecked (format nil "signed by the GPG key ~a, which your keyring lacks, so the signature cannot be checked"
                          (getf signature :key-id)))
      (:bad "signed, but its signature does not hold: it was changed after it was signed, or its key is revoked")
      (:error (format nil "signed, but who signed it could not be checked~@[ (~a)~]" (getf signature :why)))
      (:none "unsigned"))))

(defun trusted-signer-words (trusted name)
  "Who TRUSTED, an entry of *PACKAGE-TRUST*, says signed the versions taken, in
words: the key, with NAME, one gpg holds valid of it now, when there is one."
  (cond ((string= (second trusted) "unsigned") "no one (unsigned)")
        ((uiop:string-prefix-p "key:" (second trusted))
         (format nil "the GPG key ~a, not yet in your keyring" (subseq (second trusted) 4)))
        (name (format nil "~a (key ~a)" name (second trusted)))
        (t (format nil "the key ~a" (second trusted)))))

(defun package-trust-verdict (where signature &optional (trusted (trusted-of-source where)))
  "What becomes of a version of the source WHERE that SIGNATURE
\(PACKAGE-SIGNATURE) says who signed, as four values. The first is :TAKE, :ASK
\(its first version, whoever signed it is asked about, as the version is) or
:REFUSE. The second is who signed it in words, or why it is refused. The third
is the entry of *PACKAGE-TRUST* to remember once it is taken (for one refused,
to remember all the same), or NIL. With the signers the init file names
\(:signers), only a version one of them signed is taken. Else the signer of the
first version taken is remembered. Later ones signed by that key are taken, and
others refused, unsigned ones too. A source whose first version was unsigned has
its unsigned versions taken, and the first signed one taken makes its signer the
one remembered. A GNU Privacy Guard (GPG) signature whose key your keyring lacks
is refused until the key is imported. Its fingerprint is remembered for a
source's first version, so that only that key (or the key it is a subkey of) is
taken then; for a source of the Tuatara-Editor packages (TUATARA-EDITOR-SOURCE-P)
it is that of their own key, whichever key signed the version. The fourth value
is then the fingerprint of the key that is missing, for what to do about it to be
said (TELL-MISSING-KEY). It is NIL when the signers named or the one remembered
are others, so that importing the key would not help: the words say that instead.
A signature that does not hold, one that has expired or was made by a key that
has, and one git could not check, are refused always, whatever the :signers. With
*PACKAGE-CHECK-SIGNATURES* NIL every version is taken, whoever signed it, and
nothing is remembered. TRUSTED is the entry the signer is held against."
  (when (not *package-check-signatures*)
    (return-from package-trust-verdict (values :take (signer-words signature) nil)))
  (let* ((status (getf signature :status))
         (fingerprint (getf signature :fingerprint))
         (good (eq status :good))
         (words (signer-words signature))
         (remember (and good (list where fingerprint (and (getf signature :vouched) (getf signature :name))
                                         (getf signature :key))))
         (named (package-signers-named where))
         (pinned-id (and trusted (uiop:string-prefix-p "key:" (second trusted)) (subseq (second trusted) 4)))
         (key-id (getf signature :key-id))
         ;; remembered of its own source without a version of theirs seen
         (own-pinned (and pinned-id (tuatara-editor-source-p where) (tuatara-editor-key-p pinned-id)))
         (before (and trusted
                      (format nil "~:[~:[the versions taken before were~;its first version was~]~;the Tuatara-Editor ~
                                   packages are~] signed by ~a"
                              own-pinned pinned-id (trusted-signer-words trusted (getf signature :before))))))
    (cond ((member status '(:bad :expired :error)) (values :refuse words nil))
          (named (cond ((and good (member fingerprint named :test #'string=)) (values :take words remember))
                       ((and good (member (getf signature :subkey) named :test #'equal))
                        (values :refuse (format nil "~a; its :signers name the key's signing subkey, ~a: name the ~
                                                     key's own fingerprint, ~a"
                                                words (getf signature :subkey) fingerprint)
                                nil))
                       ((and key-id (member key-id named :test #'string=))
                        (values :refuse words nil key-id))
                       (t (values :refuse (format nil "~a, by none of the signers its :signers name~:[~;; if it is a ~
                                                       subkey of one of them, import the key that is named~]"
                                                  words key-id)
                                  nil))))
          ((and (eq status :unchecked)
                (or (null trusted) own-pinned (string= (second trusted) "unsigned")
                    (equal key-id (or pinned-id (second trusted)))))
           (values :refuse words
                   (and (null trusted)
                        (list where (format nil "key:~a" (if (tuatara-editor-source-p where)
                                                             *tuatara-editor-key-fingerprint*
                                                             key-id))
                              nil nil))
                   key-id))
          ((eq status :unchecked)
           (values :refuse (format nil "~a, and ~a; if it is a new subkey of that key, import that key anew, as its ~
                                        owner publishes it now"
                                   words before)
                   nil))
          (pinned-id (if (and good (or (string= fingerprint pinned-id) (equal (getf signature :subkey) pinned-id)))
                         (values :take words remember)
                         (values :refuse (format nil "~a, and ~a" words before) nil)))
          ((null trusted) (values :ask words (or remember (list where "unsigned" nil nil))))
          ((string= (second trusted) "unsigned") (values :take words remember))
          ((and good (string= fingerprint (second trusted))) (values :take words nil))
          (t (values :refuse (format nil "~a, and ~a" words before) nil)))))

(defun signer-to-remember (where signature)
  "The entry of *PACKAGE-TRUST* to write for the source WHERE once a version that
SIGNATURE (PACKAGE-SIGNATURE) says who signed has loaded, by what is remembered of
the source now, whatever else is being loaded; NIL when there is nothing to write."
  (nth-value 2 (package-trust-verdict where signature (state-list-find *package-trust* where))))

(defun signer-loading (key where signature)
  "Hold the source WHERE to who signed the version of the package known by KEY, as
SIGNATURE says, while it loads (*SIGNERS-LOADING*), until SIGNER-LOADING-ENDED."
  (let ((entry (signer-to-remember where signature)))
    (setf *signers-loading* (remove key *signers-loading* :key #'car :test #'string=))
    (when entry (push (cons key entry) *signers-loading*))))

(defun signer-loading-ended (key where signature loaded)
  "End what SIGNER-LOADING began for KEY, WHERE and SIGNATURE. The signer is
remembered when the version was LOADED, unless trust in the source was dropped
meanwhile (FORGET-SOURCE-TRUST) or another signer is remembered by now."
  (let ((entry (and loaded (assoc key *signers-loading* :test #'string=) (signer-to-remember where signature))))
    (when entry (state-list-put *package-trust* (list entry)))
    (setf *signers-loading* (remove key *signers-loading* :key #'car :test #'string=))))

(defun forget-source-trust (where)
  "Forget who signs the source WHERE, as remembered and as being loaded now."
  (setf *signers-loading* (remove where *signers-loading* :key #'cadr :test #'string=))
  (state-list-drop *package-trust* (list where)))
