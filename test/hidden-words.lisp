;;;; test/hidden-words.lisp --- Words put anywhere in a file are shown in its report, or told of with their place.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defparameter *hidden-files* 300
  "How many files HIDDEN-WORDS-SHOWN-OR-TOLD makes; some thousands are made by hand after a change to the readers.")

(defparameter *hidden-phrases*
  '("Meet at dock seven on Friday" "Bjørn og Åse møtes på øya klokka ni" "Εύα Παππά στη θάλασσα με τους φίλους"
    "Иван ждёт у моря вчера вечером" "עדי כהן בחוף הים אתמול בערב" "مرحبا بالبحر رأينا طائرا كبيرا"
    "山の写真 二枚目、昨日の夕方に海辺で撮った" "今天天气很好我们去海边看见一只大鸟" "바닷가에서 찍은 사진 어제 저녁에 우리는"
    "समुद्र के किनारे कल शाम हमने एक" "ริมทะเลเมื่อวานเย็นเราเห็นนกตัวใหญ่"
    "Երեկ երեկոյան մենք տեսանք մեծ" "გუშინ საღამოს ჩვენ ვნახეთ დიდი")
  "Words in many scripts to hide.")

(defun encoded (text encoding)
  "TEXT as the octets of it in ENCODING, :UTF-8, :UTF-16LE, :UTF-16BE or either with its mark (:LE-MARKED, :BE-MARKED)."
  (case encoding
    (:le-marked (octets-of #xFF #xFE (encoded text :utf-16le)))
    (:be-marked (octets-of #xFE #xFF (encoded text :utf-16be)))
    (t (octets-of (sb-ext:string-to-octets text :external-format encoding)))))

(defun exif-with (tag type data)
  "A JPEG whose EXIF has one TAG of TYPE holding DATA, more than four octets."
  (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 "II" 42 0 (le-octets 8 4)
                         (tiff-directory (list (list tag type (length data) 26))) data)))

(defun photoshop-with (id data)
  "A JPEG with one of Photoshop's resources, its number ID, holding DATA."
  (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0 "8BIM" (be-octets id 2) 0 0 (be-octets (length data) 4) data
                         (if (oddp (length data)) 0 #()))))

(defun id3-with (id &rest contents)
  "A sound whose ID3 tag has a frame ID of CONTENTS, after its octet for the encoding."
  (octets-of (id3-tag 3 (list id (map 'string #'code-char (apply #'octets-of contents)))) (mp3-sound-octets)))

(defparameter *places-of-octets*
  (flet ((png (type &rest before)
           (lambda (data) (png-of (png-chunk type (octets-of (apply #'octets-of before) data)))))
         (exif (tag type &rest before) (lambda (data) (exif-with tag type (octets-of (apply #'octets-of before) data))))
         (packed (data) (tuatara.io::deflate data)))
    (list (list "a JPEG's comment" (lambda (data) (jpeg-of (jpeg-segment #xFE data))))
          (list "a segment of no program" (lambda (data) (jpeg-of (jpeg-segment #xE7 "KEA" 0 data))))
          (list "after a JPEG" (lambda (data) (octets-of (jpeg-of) data)))
          (list "EXIF's description" (exif #x10E 2)) (list "EXIF's description, after its end" (exif #x10E 2 "Kea" 0))
          (list "a tag of no name" (exif #xC123 7)) (list "a tag of no name, a text" (exif #xC123 2))
          (list "a tag of no name, after zeros" (exif #xC123 1 (make-array 50 :initial-element 0)))
          (list "a user's comment, UNICODE" (exif #x9286 7 "UNICODE" 0))
          (list "a user's comment, ASCII" (exif #x9286 7 "ASCII" 0 0 0))
          (list "a user's comment, JIS" (exif #x9286 7 "JIS" 0 0 0 0 0))
          (list "a user's comment, unmarked" (exif #x9286 7))
          (list "a user's comment, zeros" (exif #x9286 7 (make-array 8 :initial-element 0)))
          (list "a user's comment, after its end" (exif #x9286 7 "ASCII" 0 0 0 "Kea" 0 0))
          (list "Windows' title" (exif #x9C9B 1)) (list "Windows' comment, after its end" (exif #x9C9C 1 "K" 0 0 0))
          (list "IPTC" (lambda (data)
                         (photoshop-with #x404 (octets-of #x1C 2 120 (be-octets (length data) 2) data))))
          (list "IPTC, no known set" (lambda (data)
                                       (photoshop-with #x404 (octets-of #x1C 3 99 (be-octets (length data) 2) data))))
          (list "after IPTC" (lambda (data)
                               (photoshop-with #x404 (octets-of #x1C 2 120 (be-octets 3 2) "Kea" data))))
          (list "Photoshop's resource" (lambda (data) (photoshop-with 2000 data)))
          (list "Photoshop's resource after others"
                (lambda (data)
                  (jpeg-of (jpeg-segment #xED "Photoshop 3.0" 0
                                         (apply #'octets-of
                                                (loop for id from 1050 to 1060
                                                      collect (octets-of "8BIM" (be-octets id 2) 0 0 (be-octets 4 4)
                                                                         1 2 3 4)))
                                         "8BIM" (be-octets 2000 2) 0 0 (be-octets (length data) 4) data
                                         (if (oddp (length data)) 0 #())))))
          (list "tEXt" (png "tEXt" "Title" 0)) (list "tEXt, after its end" (png "tEXt" "Title" 0 "Kea" 0))
          (list "a chunk of no standard" (png "keAx")) (list "iTXt" (png "iTXt" "Title" 0 0 0 0 0))
          (list "iTXt's language" (lambda (data) (png-of (png-chunk "iTXt" (octets-of "Title" 0 0 0 data 0 0 "Kea")))))
          (list "zTXt" (lambda (data) (png-of (png-chunk "zTXt" (octets-of "Title" 0 0 (packed data))))))
          (list "zTXt, after its text"
                (lambda (data) (png-of (png-chunk "zTXt" (octets-of "Title" 0 0 (packed (octets-of "Kea" 0 data)))))))
          (list "zTXt, after its packed data"
                (lambda (data) (png-of (png-chunk "zTXt"
                               (octets-of "Title" 0 0 (packed (octets-of "Kea")) 0 0 0 0 data)))))
          (list "after a PNG" (lambda (data) (octets-of (png-of) data)))
          (list "a GIF's comment" (lambda (data) (gif-of (octets-of #x21 #xFE (length data) data 0))))
          (list "a GIF's block" (lambda (data) (gif-of (octets-of #x21 #xFF 11 "KEASOFT1.0a" (length data) data 0))))
          (list "after a GIF" (lambda (data) (octets-of (gif-of) data)))
          (list "ID3's title" (lambda (data) (id3-with "TIT2" data)))
          (list "ID3's comment" (lambda (data) (id3-with "COMM" "eng" 0 data)))
          (list "ID3's own text" (lambda (data) (id3-with "TXXX" "Kea" 0 data)))
          (list "ID3, no known frame" (lambda (data) (id3-with "KEAX" data)))
          (list "ID3, a program's own" (lambda (data) (id3-with "PRIV" "Kea" 0 data)))
          (list "an APE item"
                (lambda (data) (octets-of (mp3-sound-octets) (ape-tag "Title" (map 'string #'code-char data)))))
          (list "between two sounds" (lambda (data) (octets-of (mp3-sound-octets) data (mp3-sound-octets))))
          (list "a FLAC's comment"
                (lambda (data) (flac-of (flac-comment (map 'string #'code-char (octets-of "TITLE=" data))))))
          (list "a FLAC's block" (lambda (data) (flac-of (list 2 (octets-of "KEA!" data)))))
          (list "a film's name" (lambda (data)
                                  (film-of (box "udta" (box "meta" 0 0 0 0
                                                            (box "ilst" (box "©nam" (box "data" (be-octets 1 4) 0 0 0 0
                                                                                         data))))))))
          (list "a film's text" (lambda (data)
                                  (film-of (box "udta" (box "©nam" (be-octets (length data) 2) (be-octets 0 2) data)))))
          (list "a film's box" (lambda (data) (octets-of (film-of) (box "keaX" data))))
          (list "a film's room" (lambda (data) (octets-of (film-of) (box "free" data))))))
  "The places of files in many formats that hold octets, each (NAME FUNCTION),
FUNCTION making a file of those given it.")

(defparameter *hidden-in-xmp*
  '(("a comment" "</rdf:Description>" "<!-- ~a -->") ("a comment before it" "<rdf:RDF" "<!-- ~a -->")
    ("an instruction" "</rdf:Description>" "<?kea ~a?>") ("loose text" "</rdf:Description>" "~a")
    ("loose text in RDF" "</rdf:RDF>" "~a") ("CDATA" "</rdf:RDF>" "<![CDATA[~a]]>")
    ("a property" "</rdf:Description>" "<dc:title>~a</dc:title>")
    ("a list" "</rdf:Description>" "<dc:creator><rdf:Seq><rdf:li>~a</rdf:li></rdf:Seq></dc:creator>")
    ("text in a list" "</rdf:Description>" "<dc:creator><rdf:Seq>~a<rdf:li>Kea</rdf:li></rdf:Seq></dc:creator>")
    ("an attribute of a list" "</rdf:Description>"
     "<dc:creator><rdf:Seq kea=\"~a\"><rdf:li>Kea</rdf:li></rdf:Seq></dc:creator>")
    ("a language" "</rdf:Description>" "<dc:title><rdf:Alt><rdf:li xml:lang=\"~a\">Kea</rdf:li></rdf:Alt></dc:title>")
    ("an attribute of RDF" "xmlns:rdf=" "kea=\"~a\" ") ("a namespace" "xmlns:rdf=" "xmlns:kea=\"~a\" ")
    ("an element of its own" "</rdf:RDF>" "<kea:note>~a</kea:note>"))
  "Where in a packet of XMP words may be put, each (NAME BEFORE AS): AS, with the words in it, before the text BEFORE.")

(defparameter *hidden-in-svg*
  '(("a comment" "<g>" "<!-- ~a -->") ("a comment before it" "<svg" "<!-- ~a -->") ("a title" "<g>" "<title>~a</title>")
    ("a description" "<g>" "<desc>~a</desc>") ("loose text" "</g>" "~a") ("an instruction" "<g>" "<?kea ~a?>")
    ("a document type" "<svg" "<!DOCTYPE svg [<!ENTITY kea \"~a\">]>") ("metadata" "<g>" "<metadata>~a</metadata>")
    ("RDF" "<g>" "<metadata><rdf:RDF><cc:Work><dc:title>~a</dc:title></cc:Work></rdf:RDF></metadata>")
    ("text in RDF" "<g>" "<metadata><rdf:RDF><cc:Work>~a</cc:Work></rdf:RDF></metadata>"))
  "Where in an SVG words may be put, as *HIDDEN-IN-XMP* has them.")

(defparameter *drawing-test-text*
  (format nil "<svg xmlns=~s xmlns:rdf=~s><g></g></svg>" "http://www.w3.org/2000/svg"
          "http://www.w3.org/1999/02/22-rdf-syntax-ns#")
  "An SVG with nothing in it.")

(defun put-before (text before words)
  "TEXT with WORDS put before the first BEFORE in it."
  (let ((at (search before text))) (concatenate 'string (subseq text 0 at) words (subseq text at))))

(defun jpeg-with-xmp (words)
  "A JPEG whose packet of XMP has WORDS in its RDF."
  (jpeg-of (jpeg-segment #xE1 "http://ns.adobe.com/xap/1.0/" 0 (put-before *xmp-test-packet* "</rdf:RDF>" words))))

(defun hiding-places ()
  "Every place words are put in, each (NAME FUNCTION ENCODINGS), FUNCTION making a file of a text and one of ENCODINGS."
  (append
   (loop for (name file) in *places-of-octets*
         collect (let ((file file)) (list name (lambda (text encoding) (funcall file (encoded text encoding)))
                                          '(:utf-8 :utf-16le :utf-16be :le-marked :be-marked))))
   (loop for (name before as) in *hidden-in-xmp*
         append (loop for (kept file)
                        in (list (list "a JPEG" (lambda (xmp)
                                                  (jpeg-of (jpeg-segment #xE1 "http://ns.adobe.com/xap/1.0/" 0 xmp))))
                                 (list "a PNG" (lambda (xmp)
                                                 (png-of (png-chunk "iTXt" (octets-of "XML:com.adobe.xmp" 0 1 0 0 0
                                                                                      (tuatara.io::deflate xmp)))))))
                      collect (let ((before before) (as as) (file file))
                                (list (format nil "~a in the XMP of ~a" name kept)
                                      (lambda (text encoding)
                                        (let ((packet (put-before *xmp-test-packet* before (format nil as text))))
                                          (funcall file (encoded packet encoding))))
                                      '(:utf-8)))))
   (loop for (name before as) in *hidden-in-svg*
         collect (let ((before before) (as as))
                   (list (format nil "~a in an SVG" name)
                         (lambda (text encoding)
                           (encoded (put-before *drawing-test-text* before
                                                (format nil as text))
                                    encoding))
                         '(:utf-8 :le-marked :be-marked))))
   (list (list "after an SVG" (lambda (text encoding)
                                (encoded (format nil "<svg xmlns=\"http://www.w3.org/2000/svg\"/>~%~a" text) encoding))
               '(:utf-8 :le-marked :be-marked)))))

(defun words-told-p (note text at size)
  "True when NOTE, the report of a file, shows TEXT, or tells that what stands at its octet AT, SIZE octets on, was not
read: AT is NIL for what is packed, whose place is then that of the packed data."
  (let ((shown (remove (code-char #x200B) (remove #\\ note))))
    (or (search (subseq text 0 (min 16 (length text))) shown)
        (if at
            (cl-ppcre:do-register-groups (((lambda (s) (parse-integer (remove #\, s))) octets from))
                ("([0-9,]+) octets? from octet ([0-9,]+)" note)
              (when (and (< from (+ at size)) (< at (+ from octets))) (return t)))
            (search "in what is packed at octet" note)))))

(define-test (metadata hidden-words-shown-or-told)
  (let ((state (sb-ext:seed-random-state 24)) (places (coerce (hiding-places) 'vector)))
    (flet ((any (list) (elt list (random (length list) state))))
      (loop for n below *hidden-files*
            do (destructuring-bind (name file encodings) (aref places (mod n (length places)))
                 (let* ((phrase (any *hidden-phrases*)) (from (random (- (length phrase) 12) state))
                        (text (string-trim " "
                                           (subseq phrase from (+ from 12 (random (- (length phrase) from 11) state)))))
                        (encoding (any encodings)) (octets (funcall file text encoding))
                        (word (encoded text (case encoding (:le-marked :utf-16le) (:be-marked :utf-16be) (t encoding))))
                        (note (reported octets)))
                   (true (words-told-p note text (tuatara.text:octets-search word octets) (length word))
                         "~a, ~s in ~a: ~a" name text encoding note)))))))

(defparameter *texts-of-scripts*
  '("Kea at the ridge, 3 weka seen by 7 o'clock today" "Ålesund høst, blåbær på øya; naïve façade übermäßig"
    "Εύα Παππά στη θάλασσα με τους φίλους της χθες το" "Иван Кеа у моря, вчера вечером мы видели птицу над"
    "עדי כהן בחוף הים אתמול בערב ראינו ציפור גדולה מעל" "مرحبا بالبحر رأينا طائرا كبيرا فوق الجبل مساء أمس"
    "さくらのはながきれいにさいていますきょうはとてもいいてんきです" "山の写真 二枚目、昨日の夕方に海辺で撮った鳥の写真です。とても綺麗"
    "今天天气很好我们去海边看见一只大鸟在山上飞过来然后又飞走了大家都很高兴"
    "바닷가에서 찍은 사진 어제 저녁에 우리는 산 위로 날아가는 큰 새를" "समुद्र के किनारे कल शाम हमने एक बड़ा पक्षी देखा जो"
    "ริมทะเลเมื่อวานเย็นเราเห็นนกตัวใหญ่บินเหนือภูเขา" "Երեկ երեկոյան մենք տեսանք մեծ թռչուն լեռան վրա"
    "გუშინ საღამოს ჩვენ ვნახეთ დიდი ფრინველი მთაზე" "நேற்று மாலை ஒரு பெரிய பறவையைப் பார்த்தோம்"
    "ትናንት ማታ ትልቅ ወፍ አየን ከተራራው በላይ" "Hôm qua chúng tôi thấy một con chim lớn bay trên núi"
    "ཁ་སང་དགོང་དྲོ་ང་ཚོས་བྱ་ཆེན་པོ་ཞིག" "一九八四年十二月二十四日在北京市东城区中山公园" "──│┌┐└┘├┤═║" "★☆★♠♣♥♦→←↑↓" "　　　一")
  "Texts in 20 scripts, signs, and blanks no program shows.")

(define-test (metadata no-reading-wrong-and-said-to-be-sure)
  ;; a user's comment of 1 to 40 characters of every script, in both orders of octets, under each mark
  (let ((wrong '()))
    (dolist (whole *texts-of-scripts*)
      (loop for length from 1 to (min 40 (length whole))
            for text = (subseq whole 0 length)
            do (loop for (encoding . named) in '((:utf-16le :utf-16le :utf-16be :unsaid)
                                                 (:utf-16be :utf-16le :utf-16be :unsaid)
                                                 (:le-marked :utf-16be :unsaid) (:be-marked :utf-16le :unsaid)
                                                 (:utf-8 :utf-16le :utf-16be :unsaid :utf-8))
                     for octets = (encoded text encoding)
                     do (dolist (name named)
                          (multiple-value-bind (read stop as doubt)
                              (tuatara.defaults::likely-text octets 0 (length octets) name)
                            (declare (ignore stop as))
                            (unless (or doubt (string= read text)
                                        (and (tuatara.defaults::unseen-text-p read)
                                             (tuatara.defaults::unseen-text-p text)))
                              (push (list text encoding name read) wrong)))))))
    (false wrong "~{~{~s in ~a under ~a is read as ~s~}~^; ~}" wrong))
  ;; what the order and the characters prove is said without a word more
  (dolist (text '("Kea at the ridge" "Εύα Παππά" "Иван Кеа" "今天天气很好我们去海边" "바닷가에서 찍은 사진"))
    (loop for encoding in '(:utf-16le :utf-16be :utf-8)
          for octets = (encoded text encoding)
          do (false (nth-value 3 (tuatara.defaults::likely-text octets 0 (length octets) encoding))
                    "~a ~a" text encoding))))

(define-test (metadata comments-of-other-characters-read)
  (flet ((says (words &rest comment)
           (note-has (reported (exif-with #x9286 7 (apply #'octets-of comment)))
                     (format nil "- UserComment :: ~a" words))))
    (says (format nil "山の写真~%") "JIS" 0 0 0 0 0 27 "$B;3$N<L??" 27 "(B")
    (says "Kea at the ridge (taken as UTF-8" "UNICODE" 0 "Kea at the ridge")
    (says "山の写真 (not certain, taken as Shift JIS" (make-array 8 :initial-element 0) (encoded "山の写真" :shift_jis))
    ;; with no mark, from its first octet
    (says (format nil "Kea at the ridge~%") "Kea at the ridge")
    (says "N (not certain, taken as UTF-16, the least significant octet first; it may also be \"一\")"
          "UNICODE" 0 #x4E 0)
    ;; blanks of several kinds after a text
    (note-has (reported (exif-with #x9286 7 (octets-of "ASCII" 0 0 0 "ok"
                                                       (format nil "~{~a~}" (loop repeat 60 collect " "
                                                                   collect (string #\Tab) collect "  ")))))
              "blanks in a row, spaces, tabs and line ends mixed, which may say something")))

(define-test (metadata pdf-strings-without-a-mark)
  ;; no mark says how such a string is written: read as the likeliest, and said to be uncertain where it is
  (loop for (text encoding . words) in '(("Kea at the ridge" :utf-8 "- Title :: Kea at the ridge~%")
                                         ("Ålesund høst" :latin-1 "- Title :: Ålesund høst~%")
                                         ("今天天气很好我们去海边" :utf-8 "- Title :: 今天天气很好我们去海边")
                                         ("Иван ждёт у моря" :cp1251
                                          "- Title :: Иван ждёт у моря (not certain, taken as Windows' Cyrillic")
                                         ("Antonín Dvořák" :cp1250
                                          "- Title :: Antonín Dvořák (not certain, taken as Windows' Central")
                                         ;; signs that PDF's own encoding has other octets for
                                         ("The kea’s ridge" :cp1252 "it may also be \"The kea™s ridge\")~%")
                                         ("Kea at the ridge" :be-marked "- Title :: Kea at the ridge~%"))
        do (note-has (reported (octets-of (format nil "%PDF-1.4~%1 0 obj~%<< /Title (") (encoded text encoding)
                                          (format nil ") >>~%endobj~%trailer << /Info 1 0 R >>~%%%EOF~%")))
                     (format nil (first words))))
  ;; one that goes on past a null is given whole, as it stands
  (is string= (format nil "Ålesund~cMøte ved bekken" (code-char 0))
      (tuatara.defaults::octet-characters-words (format nil "Ålesund~cMøte ved bekken" (code-char 0)))))

(define-test (metadata every-hint-of-words-told)
  ;; as many as are told of one file, before anything else, and then how many more there are
  (let* ((tuatara.defaults::*part-texts-most* 60)
         (note (reported (jpeg-of (apply #'octets-of
                                         (loop for i below 70
                                               collect (jpeg-segment #xE7 (format nil "KEA~d" i) 0 1 2 3)
                                               collect (jpeg-segment #xE8 (format nil "Weka ~d at the ridge" i))
                                               collect (jpeg-segment #xFE "Kea")))))))
    (loop for i below 60 do (note-has note (format nil "\"Weka ~d at the ridge" i)))
    (note-has note "10 more places that hold words"))
  ;; one after six others of no known name, with its own place
  (note-has (reported (jpeg-of (jpeg-segment #xE1 "Exif" 0 0 "II" 42 0 (le-octets 8 4)
                                             (tiff-directory (append (loop for tag from #xC001 to #xC006
                                                                           collect (list tag 7 40 98))
                                                                     (list (list #xC123 7 50 138))))
                                             (make-array 40 :initial-element 1) *mark*)))
            (format nil "Tag 0xC123, ~d octets from octet 150, where something looks like words, ~s at octet 150"
                    50 (subseq *mark* 0 50))))

(define-test (metadata svg-read-with-its-rdf)
  (flet ((svg (format &rest arguments) (reported (octets-of (apply #'format nil format arguments)))))
    ;; RDF with no packet around it, its namespace named by the elements around, one of them by an entity
    (let ((rdf "<metadata><rdf:RDF><cc:Work rdf:about=\"\"><dc:title>Kea</dc:title></cc:Work></rdf:RDF></metadata>"))
      (dolist (note (list (svg "<svg xmlns:rdf=~s>~a</svg>" tuatara.defaults::*rdf-namespace* rdf)
                          (svg "<!DOCTYPE svg [<!ENTITY ns_r ~s>]><svg xmlns:rdf=\"&ns_r;\">~a</svg>"
                               tuatara.defaults::*rdf-namespace* rdf)
                          (reported (encoded (format nil "<svg xmlns:rdf=~s>~a</svg>"
                                                     tuatara.defaults::*rdf-namespace* rdf)
                                             :le-marked))))
        (note-has note "- dc:title :: Kea")
        (false (search "Damaged" note) "~a" note)))
    ;; a drawing alone has nothing left to tell
    (false (search "Not read"
                   (svg "<?xml version=\"1.0\"?>~%<svg xmlns=~s><text>Kea</text></svg>~%"
                        "http://www.w3.org/2000/svg")))
    ;; past the fields listed, new words are told with their place, before those that say what others do
    (let ((note (let ((tuatara.defaults::*metadata-most-fields* 20))
                  (svg "<svg>~{<?a b~d?>~}~a<!-- Meet Ana at the ridge --></svg>"
                       (loop for i below 20 collect i)
                       (format nil "~{~a~}" (make-list 60 :initial-element "<?a b3?>"))))))
      (note-has note "comment past the fields listed")
      (note-has note "Meet Ana at the ridge")
      (note-has note "- Not listed :: 60 more fields that say what one above says"))))

(define-test (metadata pieces-of-xml-told-within-bounds)
  ;; more of them than are told one by one: the rest as one stretch to the last, and nothing of it called read
  (let ((tuatara.defaults::*xml-most-left* 20) (tuatara.defaults::*xml-most-attributes* 20))
    (let* ((octets (octets-of (format nil "<svg>~{~a~}</svg>"
                                      (loop for i below 60 collect (format nil "<g/>kea ~d " i)))))
           (note (reported octets)))
      (note-has note "text within the element svg, which is not drawn, \"kea 18\"")
      (note-has note "what stands from here on, in many places")
      (true (words-told-p note "kea 59 " (tuatara.text:octets-search (octets-of "kea 59 ") octets) 7) "~a" note))
    ;; a tag of more attributes than are taken apart
    (note-has (reported (jpeg-with-xmp (format nil "<rdf:Description ~{~a ~}/>"
                                               (loop for i below 60 collect (format nil "dc:a~d=\"Kea ~:*~d\"" i)))))
              "what is no attribute in a tag"))
  ;; as many instructions as a file of some megabytes holds are gone through in no time
  (let ((octets (octets-of (format nil "<svg>~{~a~}</svg>" (make-list 30000 :initial-element "<?a b?>"))))
        (before (bytes-consed)))
    (reported octets)
    (true (< (- (bytes-consed) before) (* 100 1024 1024)) "~:d octets made" (- (bytes-consed) before))))

(define-test (metadata namespaces-looked-for-no-deeper-than-kept)
  (let* ((tuatara.defaults::*xmp-scope-deepest* 1000)
         (note (reported (octets-of (format nil
                         "<svg>~{~a~}<rdf:RDF><cc:Work><dc:title>Kea</dc:title></cc:Work></rdf:RDF>"
                                            (make-list 2000 :initial-element "<g>"))))))
    (note-has note "*xmp-scope-deepest*")
    (false (search "does not name the namespace" note))))

(define-test (metadata sound-frames-alike)
  ;; two octets that look like the start of a frame, among true ones, are none
  (let ((note (reported (octets-of (mp3-sound-octets) (encoded "今天天气很好我们去海边看见一只大鸟" :le-marked) (mp3-sound-octets)))))
    (note-has note "* Not read by Tuatara")))

(defparameter *names-by-page*
  '((:cp1252 "Ålesund høst"
     "Åsa Lindström" "Malmö" "Växjö 3 maj 2026" "Jürgen Weiß" "Köln" "Übersee 2026" "Gräfin Löwenstein"
     "François Lefèvre" "Besançon" "août 2026" "José Muñoz" "Córdoba" "El Niño 2026" "¿Dónde está Begoña?"
     "Søren Kjærgaard" "Århus" "Sønderborg 2026" "Þórður Guðmundsson" "Ísafjörður" "Reykjanesbær" "João" "Citroën"
     "The kea’s ridge")
    (:cp1250 "Antonín Dvořák" "Dvořák" "1 května 2026" "Gdańsk" "Łódź" "Wałęsa" "Świętokrzyskie" "Győr" "Erdős" "Plzeň"
     "Škoda" "Tomáš Kovář" "Timişoara" "Constanţa" "Đorđe Đurić" "Žilina")
    (:cp1254 "Ayşe" "Beşiktaş" "İzmir" "Kadıköy" "Ağrı" "Işık" "Çağlar Şahin")
    (:cp1257 "Rīga" "Šiauliai" "Kaunas, Žaliakalnis" "Jānis Bērziņš" "Jelgavā" "Panevėžys" "Ķegums")
    (:cp1251 "май 2026" "Уфа 2025" "Иван" "Ольга") (:koi8-r "май 2026" "Уфа 2025") (:cp866 "май 2026" "Уфа 2025")
    (:cp1253 "Κως 2026" "Ρόδος") (:iso-8859-2 "Šalamoun" "środa"))
  "Names, places and dates, each list after the encoding old programs write them in.")

(define-test (metadata names-in-old-code-pages-doubted)
  ;; in a field said to be Latin-1 no other code page's word stands as a fact, and western words are sure
  (loop for (encoding . names) in *names-by-page*
        do (dolist (name names)
             (let ((octets (encoded name encoding)))
               (multiple-value-bind (read stop as doubt)
                   (tuatara.defaults::likely-text octets 0 (length octets) :latin-1)
                 (declare (ignore stop as))
                 (if (eq encoding :cp1252)
                     (true (and (string= read name) (null doubt)) "~a is read as ~a~@[~a~]" name read doubt)
                     (true (or doubt (string= read name)) "~a in ~a is read as ~a" name encoding read))))))
  (note-has (reported (id3-with "TIT2" 0 (encoded "1 května 2026" :cp1250)))
            "1 května 2026 (not certain, taken as Windows' Central European; it may also be \"1 kvìtna 2026\")"))

(define-test (metadata few-chinese-characters-doubted)
  ;; UTF-16 with no mark, where the format says 8 bits a character: what the octets are as letters is not sure
  (dolist (named '(:latin-1 :utf-8))
    (dolist (text '("李" "上海" "津" "王伟" "张小明" "北京大学" "山田"))
      (dolist (encoding '(:utf-16le :utf-16be))
        (let ((octets (encoded text encoding)))
          (multiple-value-bind (read stop as doubt) (tuatara.defaults::likely-text octets 0 (length octets) named)
            (declare (ignore stop as))
            (true (or doubt (string= read text)) "~a in ~a under ~a is read as ~s" text encoding named read))))))
  (note-has (reported (id3-with "TPE1" 0 (encoded "李" :utf-16be))) "it may also be \"李\"")
  ;; what stands after a null at the start of a text is said to be so
  (note-has (reported (exif-with #x10E 2 (octets-of 0 "Meet Ana at the ridge")))
            "what follows the null that the text of")
  ;; the names formats have for their own fields are never in doubt
  (dolist (word '("Title" "Author" "Description" "Copyright" "Software" "Comment" "Creation Time" "GIMP" "Canon"))
    (false (nth-value 3 (tuatara.defaults::likely-text (octets-of word) 0 (length word) :latin-1)) "~a" word)))

(define-test (metadata hints-of-words-begin-at-their-first-letter)
  ;; whatever stands before them, in scripts of few letters as well
  (dolist (words '("Иван ждёт у моря вчера вечером" "Εύα Παππά στη θάλασσα με τους φίλους"
                   "ริมทะเลเมื่อวานเย็นเราเห็นนกตัวใหญ่"
                   "עדי כהן בחוף הים אתמול בערב"))
    (dolist (before '(1 2 5 8))
      (let ((octets (octets-of (make-array before :initial-element 1) (encoded words :utf-16le)
                               (make-array 6 :initial-element 2))))
        (is equal (list before :utf-16le)
            (multiple-value-list (tuatara.defaults::words-in octets 0 (length octets))) "~a" words)))))
