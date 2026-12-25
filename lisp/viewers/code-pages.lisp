;;;; lisp/viewers/code-pages.lisp --- Which code page a text of 8 bits a character is written in, told by its words.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The octets above 127 are other letters in each code page of Windows, and all
;;;; of them are letters in each: Dvořák, written where Czech is, reads Dvoøák
;;;; in the west. No octet proves which is meant. The words do, mostly: a
;;;; language has few letters beyond ASCII, and each stands in few places. ø
;;;; follows no o in Danish, nor ñ a consonant in Spanish. *WRITTEN-LANGUAGES*
;;;; says so of each language, and PAGED-TEXT reads a text by it.

(in-package #:tuatara.defaults)

(defparameter *code-pages* '(:cp1252 :cp1250 :cp1254 :cp1257)
  "The code pages of Windows for languages in Latin letters, western Europe's first: Latin-1 is part of it.")

(defun language-pattern (parts)
  "A scanner of any of PARTS, regular expressions in which @ stands for the vowels and % for those but y."
  (let ((vowels "aeiouàáâãäåæèéêëìíîïòóôõöøùúûüýāąăēęėěīįıōőūųůű"))
    (cl-ppcre:create-scanner
     (cl-ppcre:regex-replace-all
      "[@%]" (format nil "~{~a~^|~}" parts)
      (lambda (match) (if (string= match "@") (concatenate 'string "y" vowels) vowels))
      :simple-calls t))))

(defparameter *vowels* (language-pattern '("[@rl]" "^př$" "[A-ZÀ-Ž]{2}"))
  "Matches a word that has a vowel, or r or l, or is in capitals.")

(defparameter *written-languages*
  (loop for (page letters . never)
          in '(;; Danish, Norwegian and Swedish
               (:cp1252 "åäöøæéü" "[aeouyåäöøæí](?:ø(?!e[nr])|æ)" "[øæ][aouáéíóúåäöøæ]" "aä" "[çq]")
               ;; German
               (:cp1252 "äöüßé" "^ß" "aä")
               ;; French
               (:cp1252 "àâçéèêëîïôùûüÿœæ" "à." "[^o]ù" "ù." "^ù" "[èê](?![bcdfglmnpqrstv])" "ês[^s]"
                "(?<![aeouyéü])[ëïÿ]" "œ(?![uisdtcn])" "ç(?![aou])" "æ(?![a-z])" "[aeiyéàâ]û" "ê[sdzkfb]")
               ;; Spanish
               (:cp1252 "áéíóúüñç" "ñ(?![aeiouáéíóú])" "[kw].*ñ")
               ;; Portuguese
               (:cp1252 "áâãàçéêíóôõúü" "ã(?!o|e|$|s$|z)" "õ(?!e)" "à(?!$|s$|q)" ".à" "ç(?![aouáãóõú])"
                "ê(?![nsmcrltgdvpxi]|$)" "[aeiouáéíóúâêô]ê" "[kwy]")
               ;; Italian: accents at the end alone
               (:cp1252 "àèéìíòóùúî" "[àèìòùéíóú]." "[jkwy]")
               ;; Icelandic and Faroese
               (:cp1252 "áðéíóúýþæöø" "^ð" "(?<!^)(?<![rnlsgkfmpt])þ(?!ing|jó|ý|í)" "ýy" "yý" "þ(?![aeiouyáéíóúýöæjrv])"
                "[eoyáéíóúýö]æ" "æ[aeouáéíóúöý]" "[cqwz]" "ø[aouáóúý]" "[aeouáéíóúý]ø")
               ;; Dutch
               (:cp1252 "éèëïöüêôç" "(?<![aeiouéü])[ëï]" "[èê]$" "[êè][aeiou]" "ç(?![aou])")
               ;; Catalan, Estonian and Albanian, met less often
               (:cp1252-few "àçèéíïòóúü" "[èòà](?![bcdfghjklmnprstvxziu]|$)" "(?<![aeou])ï" "ç[eiéí]"
                "[aeoéèòà][èò]" "[wyk]")
               (:cp1252-few "äöõüšžé" "õ$" "[aeiouäöüõ]õ" "õ[aoäöü]" "[cqwxyz]" "[^@][šž][^@]")
               (:cp1252-few "ëç" "w" "ëë")
               ;; Polish
               (:cp1250 "ąćęłńóśźż" "[qvx]" "[ńśćźąęó][@]" "^[ąęń]" "[^@śź]ć" "^ć(?![mw])" "[@]ó" "ę[ąęńómnrvh]"
                "[^ij]ęte" "[^@]ń" "[lg]ł" "ł[ij]")
               ;; Czech
               (:cp1250 "áčďéěíňóřšťúůýž" "[qwx]" "(?<!^)č(?![@knst]|$)" "č[cčšzž]" "[^@lrn]č[^@]" "(?<!v)lč[^@]"
                "[^@]č(?![@kn]|$)" "[^@r]č$" "^[^@]š[^@č]" "[^@]{2}š(?:[^@tčkp]|$)"
                "(?<![bpvmfdtn])ě" "ě[@]" "[@]ě" "^[ěů]" "[@]ů" "ů[@]" "[fgqc]ů" "[^@]ň" "ň(?![aouáúk]|$)"
                "ř(?![eéiíáaouůk]|$)" "[^@bcdhkmpstvžr]ř" "[^@](?<!^p)ř(?![eéiíáaouů])" "(?:^|[@])řer" "řern" "^řen$"
                "...[ao]ď$" "[ďť](?![aouáúůk]|$)" "[^@žsš]ď" "[^@sšr]ť" "^ť" "^ř(?![eií])")
               ;; Slovak
               (:cp1250 "áäčďéíľňóôšťúýž" "[qwx]" "(?<!^)č(?![@knst]|$)" "č[cčšzž]" "[^@lrn]č[^@]" "(?<!v)lč[^@]"
                "[^@]č(?![@kn]|$)" "[^@r]č$" "^[^@]š[^@č]" "[^@]{2}š(?:[^@tčkp]|$)"
                "[^@]ň" "ň(?![aouáúks]|$)" "[ďť](?![aouáúk]|$)" "[^@žsš]ď" "[^@sšr]ť" "^ť" "ľ(?![@knsš]|$)")
               ;; Hungarian
               (:cp1250 "áéíóöőúüű" "[qwx]" "[őű](?<!mű)[@]" "[@][őű]" "^ű(?!r)")
               ;; Romanian
               (:cp1250 "ăâîşţ" "[qwyk]" "ă[aeoăâ]" "[aoăâ]ă" "^ă" "([bdfglmprsţt])\\1" "ş[bdfgjrsvz]" "ţ[@]?ng"
                "ţ[^@]" "^ţor")
               ;; Croatian, Slovene and Serbian
               (:cp1250 "čćđšž" "[qwxy]" "[čćđ][čćđsšzž]" "[^@]ć" "^ć(?![aeiou])" "đ(?![aeiou])" "(?<!^)đur" "đir$"
                "[aeiou][aeiou]đ" "(?<!^)č(?![@knstj]|v[aiou]|$)" "[^@lrn]č[^@r]" "[^@]č(?![@knr]|$)" "[^@r]č$"
                "^[^@]š[^@č]" "[^@]{2}š(?:[^@tčkp]|$)" "[^@r]đ"
                "([a-z])\\1")
               ;; Turkish
               (:cp1254 "çğıİöşüâîû" "[qwx]" "ch" "[^%]j" "j[^%]" "ıja" "(?<![%])ğ" "ğ[bcfghkptvğ]" "^[gs]uğ"
                "^miğ(?!f)" "[%][%][ğş]" "[eiöü][^%]*ı" "[%]ı" "ı[eiöü]" "şr" "^ş[^%]" "şing" "^şor" "^viğ"
                "^[^%]{3}" "[^%]{4}" "([a-z])\\1$")
               ;; Lithuanian
               (:cp1257 "ąčęėįšųūž" "[qwx]" "(?<!^)č(?![@kn])" "[^@]č[^@]" "([a-z])\\1" "(?<!^)į" "^į$" "[ąęėųūį][@]"
                "[aeouyąęėįū][ąęėųū]" "[iy][ęė]" "^[ęėų]" "ę(?!s|š|ž|$)" "ų(?!s|š|$)" "[^ik]ų(?!$)" "msų" "š[rh]"
                "[^@]š$" "[bcdfghjlnrvzč]$" "eau")
               ;; Latvian
               (:cp1257 "āčēģīķļņšūž" "[qwxy]" "ch" "(?<!^)č(?![@kn])" "[^@]č[^@]" "ē[aou]" "[aeou]ī" "[aeo]ū"
                "[āīū][aeou]" "eau" "[^@rlnš]ķ" "ķ(?![@])" "[rlnsš]ķ(?![eiēī])" "[^@rldn]ģ" "ģ(?![@])" "ļ$"
                "[aou]ļ(?![@šņģķ])" "[^@pbmvkgs]ļ" "[^@lkšmgžcp]ņ" "ņ(?![@šķģ]|$)" "š[rh]" "^īles?$"
                "[bcdfghjlnrvč]$"))
        collect (list page letters (language-pattern never)))
  "How words are written in the languages of *CODE-PAGES*: each a code page
\(:CP1252-FEW is western Europe's for a language met less often), the letters
beyond ASCII that it has, and a scanner of what no word of it holds, of those that
have such a letter and are in small letters.")

(defun page-character (octet page)
  "The character OCTET is in PAGE, one of *CODE-PAGES*; NIL when it is none."
  (let ((text (handler-case (sb-ext:octets-to-string (coerce (list octet) 'tuatara.text:octets) :external-format page)
                (error () "?"))))
    (and (= 1 (length text)) (or (= octet 63) (not (find (char text 0) '(#\? #.(code-char #xFFFD)))))
         ;; one of the control characters is none that is written
         (not (<= 128 (char-code (char text 0)) 159))
         (char text 0))))

(defparameter *page-characters*
  (loop for page in *code-pages*
        collect (cons page (coerce (loop for octet below 256 collect (page-character octet page)) 'simple-vector)))
  "The characters of each of *CODE-PAGES* by their octets, NIL for an octet that is none.")

(defun page-text (octets start end page)
  "OCTETS from START below END read in PAGE, one of *CODE-PAGES*; NIL when one of them is no character there."
  (let ((characters (cdr (assoc page *page-characters*))) (text (make-string (- end start))))
    (loop for at from start below end for i from 0
          do (setf (char text i) (or (svref characters (aref octets at)) (return-from page-text nil))))
    text))

(defparameter *page-letters*
  (coerce (loop for octet below 256
                collect (let ((found (remove-duplicates (loop for (nil . characters) in *page-characters*
                                                              when (svref characters octet) collect it))))
                          (or (/= 1 (length found)) (alpha-char-p (first found)))))
          'simple-vector)
  "By octets, whether one is a letter in some of *CODE-PAGES*, or differs between
them; NIL for what is the same sign in all, a quotation mark or a dash say.")

(defun language-of-word-p (word &rest pages)
  "True when WORD, which has letters beyond ASCII, is written as in a language of one of PAGES."
  (let* ((word (string-downcase (if (member :cp1254 pages)
                                    (substitute #\i #\İ (substitute #\ı #\I word)) ; Turkish has two
                                    word)))
         (beyond (remove-if (lambda (c) (< (char-code c) 128)) word)))
    (loop for (page letters never) in *written-languages*
            thereis (and (member page pages) (every (lambda (c) (find c letters)) beyond)
                         (not (cl-ppcre:scan never word))))))

(defun page-word-p (word page)
  "True when WORD, a row of letters with some beyond ASCII, makes a word in PAGE. No
word is written with such letters alone but one of one letter in the west, nor has
a capital after a small letter where one of them is beyond ASCII."
  (cond ((notevery #'alpha-char-p word) nil)
        ((loop for before across word for after across (subseq word 1)
                 thereis (and (lower-case-p before) (upper-case-p after)
                              (> (max (char-code before) (char-code after)) 127)))
         nil)
        ((= 1 (length word)) (and (eq page :cp1252) (find (char-downcase (char word 0)) "àáåéèìòóöùíæøäüþ") t))
        ((every (lambda (c) (> (char-code c) 127)) word) nil)
        ((eq page :cp1252) (language-of-word-p word :cp1252 :cp1252-few))
        ;; a word has a vowel, or r or l in place of one
        (t (and (cl-ppcre:scan *vowels* word) (language-of-word-p word page)))))

(defun western-word (word central figure)
  "How WORD, read in western Europe's code page, is written there: :OFTEN when as in
a language much met, or with the signs of Spanish before it, or raised after a short
word or, with FIGURE true, after a figure; :SELDOM when as in another, or when
CENTRAL, the same octets in central Europe's, is the same word; NIL when it is none."
  (let ((word (string-left-trim "¿¡" word)))
    (cond ((or (every (lambda (c) (< (char-code c) 128)) word)
               (member word '("¼" "½" "¾") :test #'string=)
               (cl-ppcre:scan (if figure "^[a-zA-Z]{0,2}[ªº²³¹]$" "^[a-zA-Z]{1,2}[ªº²³¹]$") word))
           :often)
          ((page-word-p word :cp1252) (if (or (= 1 (length word)) (language-of-word-p word :cp1252)) :often :seldom))
          ((and (equal word central) (page-word-p word :cp1250)) :seldom))))

(defparameter *signs-misplaced*
  (let ((space (string (code-char #xA0))) (letter "[^\\W\\d_]") (small "[a-zß-ÿ]"))
    (cl-ppcre:create-scanner
     (format nil "~{~a~^|~}"
             (list (format nil "~a[ˆ˜‚„†‡‰‹“¡¢£¥§«±¶¿]" letter)
                   (format nil "[ˆ˜‰›”™¢¥»®¶]~a" letter)
                   (format nil "~a[€•©°µ]~:*~a" letter)
                   (format nil "©~a" small)
                   (format nil "~a[–—]~:*~a" small)
                   "[¬¤¦]" "[¡-¿×÷]{2}" "‰[\\d~]" "[©•®§°][‘’“”]" "[‘’“”][©•®§]"
                   ;; a space that breaks no line stands before a sign or a figure, or after a figure
                   (format nil "~a~a(?:[a-zß-ÿ ]|$)" small space)
                   ;; an apostrophe follows a short word, or stands before a short ending
                   (format nil "~a{3}(?<!ll|qu)’(?!(?:s|t|d|m|n|em|ll|re|ve|hui)(?!~:*~a))~:*~a" letter)
                   ;; no word near: a letter alone, or signs that go with words, or no figure either
                   "^[^a-zA-Z]*[À-ÿ][^a-zA-Z]*$"
                   (format nil "^[^a-zA-ZÀ-ÿ]*(?:[‘’‚“”„†‡•‹›«»¡¿¢¥]|~a(?!\\d))[^a-zA-ZÀ-ÿ]*$" space)
                   "^[^\\da-zA-ZÀ-ÿ]*$"))))
  "Matches a sign or a letter beyond ASCII that is not written where it stands:
within a word, beside another, or with no word near it.")

(defparameter *page-words-most* 40
  "The most different words of one text its code page is told by.")

(defun map-page-words (function octets start end)
  "Call FUNCTION with the start and the end of each row of letters in OCTETS from
START below END that has an octet above 127, and whether a figure stands before it,
the first *PAGE-WORDS-MOST* that differ."
  (let ((seen '()) (at start))
    (flet ((letter-p (octet) (svref *page-letters* octet)))
      (loop
        (let* ((from (or (position-if #'letter-p octets :start at :end end) (return)))
               (to (or (position-if-not #'letter-p octets :start from :end end) end)))
          (when (find-if (lambda (octet) (> octet 127)) octets :start from :end to)
            (let ((word (subseq octets from to)))
              (unless (member word seen :test #'equalp)
                (when (> (length (push word seen)) *page-words-most*) (return))
                (funcall function from to (and (> from start) (<= 48 (aref octets (1- from)) 57))))))
          (setf at to))))))

(defun paged-text (octets start end)
  "The text in OCTETS from START below END, 8 bits a character, in the one of
*CODE-PAGES* in which its words are written as a language of it writes them; that
page; and the texts in the other pages in which they are, where words differ, the
likelier first. NIL when they make words in none. O(END - START)."
  (let* ((west (page-text octets start end :cp1252)) (west-p (and west (not (cl-ppcre:scan *signs-misplaced* west))))
         (often t) (others (loop for page in (rest *code-pages*) collect (cons page :alike))))
    (map-page-words
     (lambda (from to figure)
       (let ((western (page-text octets from to :cp1252)) (central (page-text octets from to :cp1250)))
         (let ((written (and west-p western (western-word western central figure))))
           (setf west-p (and written t))
           ;; one that is written alike in both tells neither
           (when (and (eq written :seldom) (not (equal western central))) (setf often nil)))
         (loop for other in others
               do (let ((word (page-text octets from to (car other))))
                    (cond ((null (cdr other)))
                          ((not (and word (equal word western)))
                           (setf (cdr other)
                                 (and word (not (and figure (= 1 (length word)))) (page-word-p word (car other))))))))))
     octets start end)
    (let* ((pages (loop for (page . fits) in others
                        when (and (eq fits t) (page-text octets start end page)) collect page))
           ;; the west first, but for a language met less often
           (order (if west-p (if often (cons :cp1252 pages) (append pages (list :cp1252))) pages)))
      (when order
        (values (page-text octets start end (first order)) (first order)
                (remove-duplicates (loop for page in (rest order) collect (page-text octets start end page))
                                   :test #'string= :from-end t))))))
