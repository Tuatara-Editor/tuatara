;;;; lisp/org/docx-known.lisp --- What of a Word document names nobody, and so may be in a template made from it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A Word document says in many places who wrote it, on which computer and
;;;; when, and each new Word finds more. So nothing is looked for here: a
;;;; template keeps what is known to say nothing of that, and the rest goes.
;;;;
;;;; - An element says nothing by itself, so one of the namespaces below stays;
;;;;   *DOCX-NEVER-KEPT* has the few that go with all in them.
;;;; - An attribute stays when its value is a number, a measure or a yes or no,
;;;;   or when *DOCX-KNOWN-ATTRIBUTES* says what kind of value it takes and the
;;;;   value is one. An element whose w:val goes, goes too.
;;;; - Words stay in the elements that hold what the document shows.
;;;; - A field stays when *DOCX-KNOWN-FIELDS* knows it to show the page, a number
;;;;   or a place in the document; one that shows a fact of the document becomes
;;;;   a place for that of the next one; any other goes.
;;;;
;;;; What went is said when the import is done (TEMPLATE-IMPORT-TOOK).

(in-package #:tuatara.defaults)

;;; Elements

(defparameter *docx-known-prefixes*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (prefix '("w" "m" "a" "pic" "wp" "wp14" "wps" "wpg" "wpc" "v" "o" "w10" "w14" "mc") table)
      (setf (gethash prefix table) t)))
  "The prefixes of the namespaces whose elements a template made from a Word document keeps.")

(defparameter *docx-known-later-elements*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (name '("checkbox" "checked" "checkedState" "uncheckedState" "ligatures" "numForm" "numSpacing"
                    "cntxtAlts" "stylisticSets" "styleSet" "glow" "shadow" "reflection" "textOutline" "textFill"
                    "props3d" "scene3d" "bevelT" "bevelB" "extrusionClr" "contourClr" "camera" "lightRig" "rot"
                    "noFill" "solidFill" "gradFill" "gsLst" "gs" "lin" "path" "fillToRect" "prstDash" "round" "bevel"
                    "miter" "srgbClr" "schemeClr" "tint" "shade" "alpha" "hueMod" "sat" "satOff" "satMod" "lum"
                    "lumOff" "lumMod")
                  table)
      (setf (gethash (concatenate 'string "w14:" name) table) t)))
  "The elements Word 2010 added to its own (w14) that a template keeps: a tick box and the effects of letters.")

(defparameter *docx-never-kept*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (words . names) in
          '(("its signature lines left out" "o:signatureline")
            ("its links to data and schemas left out" "w:dataBinding" "w:attachedSchema" "w:smartTagType")
            ("the names and choices of its content controls left out" "w:tag" "w:alias" "w:listItem")
            ;; what Word writes for itself: the text an empty control shows is in a part left out, and the settings
            ;; of its windows, captions and shapes are made anew
            (t "w:placeholder" "w:smartTagPr" "w:customXmlPr" "w:aliases" "w:captions" "w:clickAndTypeStyle"
             "w:documentType" "w:hdrShapeDefaults" "w:shapeDefaults" "w:activeWritingStyle" "w:proofState" "w:divId"
             "w:sourceFileName" "w:ffData" "w:fldData" "w:proofErr" "a:extLst" "wp:extLst" "pic:extLst"
             "o:idmap" "o:OLEObject"))
          do (dolist (name names) (setf (gethash name table) words)))
    table)
  "The elements of a Word document that go with all in them, whatever they
hold, each with what an import says of it, or T when nothing is.")

(defun docx-known-words-p (name)
  "True when the element NAME of a Word document holds words or a number the document shows."
  (member name '("w:t" "w:instrText" "m:t" "wp:align" "wp:posOffset" "wp14:pctWidth" "wp14:pctHeight"
                 "wp14:pctPosHOffset" "wp14:pctPosVOffset")
          :test #'equal))

;;; Attributes

(defparameter *docx-known-attributes*
  (let ((table (make-hash-table :test 'equal)))
    (flet ((names (text) (cl-ppcre:split "\\s+" text)))
      (loop for (kind attributes elements) in
            '((:language "xml:lang")
              (:language "w:val w:bidi w:eastAsia" "w:lang w:themeFontLang w:lid")
              (:word "w:accent1 w:accent2 w:accent3 w:accent4 w:accent5 w:accent6 w:alignment w:asciiTheme w:bg1 w:bg2
w:chapSep w:char w:clear w:color w:combineBrackets w:conformance w:csb0 w:csb1 w:cstheme w:displacedByCustomXml
w:display w:dropCap w:eastAsiaTheme w:fill w:fldCharType w:fmt w:followedHyperlink w:hAnchor w:hAnsiTheme w:hRule
w:hint w:horzAnchor w:hyperlink w:leader w:lineRule w:offsetFrom w:orient w:relativeTo w:restart w:t1 w:t2 w:tblpXSpec
w:tblpYSpec w:themeColor w:themeFill w:themeFillShade w:themeFillTint w:themeShade w:themeTint w:tplc w:type w:usb0
w:usb1 w:usb2 w:usb3 w:vAnchor w:vertAnchor w:wrap w:xAlign w:yAlign w:zOrder xml:space")
              (:font "w:ascii w:hAnsi w:eastAsia w:cs" "w:rFonts")
              (:font "w:font w14:font")
              (:font "w:name" "w:font")
              (:name "w:styleId")
              (:own-name "w:name" "w:lsdException")
              (:setting "w:name" "w:compatSetting")
              (:guid "w:fontKey")
              (:uri "w:uri" "w:compatSetting")
              (:bookmark "w:name" "w:bookmarkStart")
              (:bookmark "w:anchor" "w:hyperlink")
              (:shown "w:instr" "w:fldSimple")
              (:word "w:val" "w:bar w:bdo w:bdr w:between w:bottom w:calendar w:characterSpacingControl w:charset
w:color w:dir w:effect w:em w:end w:family w:highlight w:hMerge w:insideH w:insideV w:jc w:left w:lock
w:lvlJc w:multiLevelType w:nsid w:numFmt w:numRestart w:panose1 w:pitch w:pos w:right w:rubyAlign w:shd w:start
w:storeMappedDataAs w:stylePaneFormatFilter w:stylePaneSortMethod w:suff w:tab w:tblLook w:tblOverlap w:textAlignment
w:textDirection w:textboxTightWrap w:tl2br w:tmpl w:top w:tr2bl w:type w:u w:vAlign w:vMerge
w:vertAlign w:view w:zoom")
              (:name "w:val" "w:basedOn w:defaultTableStyle w:link w:name w:next w:numStyleLink w:pStyle w:rStyle
w:styleLink w:tblStyle")
              (:font "w:val" "w:altName")
              (:own-name "w:val" "w:docPartGallery")
              (:date-format "w:val" "w:dateFormat")
              (:signs "w:val" "w:decimalSymbol w:listSeparator w:noLineBreaksAfter w:noLineBreaksBefore")
              (:words "w:val" "w:lvlText")
              (:described "w:val" "w:tblCaption w:tblDescription")
              (:word "w14:val" "w14:ligatures w14:numForm w14:numSpacing w14:prstDash w14:schemeClr w14:srgbClr
w14:checkedState w14:uncheckedState")
              (:word "w14:algn w14:cap w14:cmpd w14:dir w14:path w14:prst w14:prstMaterial w14:rig")
              (:word "m:val" "m:baseJc m:brkBin m:brkBinSub m:defJc m:intLim m:jc m:limLoc m:mcJc m:naryLim m:pos m:scr
m:shp m:sty m:type m:vertJc")
              (:signs "m:val" "m:begChr m:chr m:endChr m:sepChr")
              (:font "m:val" "m:mathFont")
              ;; drawings
              (:word "accent1 accent2 accent3 accent4 accent5 accent6 algn anchor b bg1 bg2 blend bwMode cap
cmpd cstate dir fill flip folHlink fontAlgn hlink horzOverflow i idx l lastClr len panose path pitchFamily prst
prstMaterial r relativeFrom rig strike t tx1 tx2 u vert vertOverflow w wrap wrapText")
              (:language "altLang lang")
              (:guide "gdRefAng gdRefR gdRefX gdRefY maxAng maxR maxX maxY minAng minR minX minY" "a:ahXY a:ahPolar")
              (:guide "hR stAng swAng wR" "a:arcTo")
              (:guide "x y" "a:pt a:pos")
              (:guide "ang b l r t" "a:cxn a:rect")
              (:word "val" "a:schemeClr a:prstClr a:sysClr a:prstDash a:srgbClr")
              (:guide "name" "a:gd")
              (:script "script" "a:font")
              (:guide-formula "fmla" "a:gd")
              (:font "typeface")
              (:signs "char" "a:buChar")
              (:uri "uri" "a:graphicData")
              (:office "name" "a:theme a:clrScheme a:fontScheme a:fmtScheme a:custClr")
              (:picture "name" "wp:docPr wp:cNvPr pic:cNvPr wps:cNvPr wpg:cNvPr wpc:cNvPr")
              (:described "descr title" "wp:docPr wp:cNvPr pic:cNvPr wps:cNvPr wpg:cNvPr wpc:cNvPr")
              ;; the drawings of older Words
              (:word "adjusthandles anchorx anchory angle arrowok aspectratio bilevel colormode cropping dashstyle
editas endarrow endarrowlength endarrowwidth endcap filled fillok filltype fitpath fitshape gradientshapeok grayscale
grouping how imagealignshape imageaspect insetpen insetpenok invx invy joinstyle lightface linestyle metal method
obscured on plane print recolor render rotate rotation selection shadowok shapetype side start startarrow
startarrowlength startarrowwidth stroke stroked strokeok switch text textborder textpathok trim type ungrouping
verticies xscale v:ext o:allowincell o:allowoverlap o:bullet o:button o:bwmode o:bwnormal o:bwpure o:clip o:cliptowrap
o:connectortype o:connecttype o:detectmouseclick o:doubleclicknotify o:extrusionok o:forcedash o:hr o:hralign
o:hrnoshade o:hrstd o:insetmode o:master o:ole o:oleicon o:oned o:preferrelative o:userdrawn o:userhidden")
              (:numbers "adj arcsize backdepth blacklevel brightness control1 control2 coordorigin coordsize cropbottom
cropleft cropright croptop data focus focusposition focussize foredepth from gain gamma imagesize inset limo matrix
offset offset2 opacity origin path points polar radiusrange strokeweight textboxrect to v weight wrapcoords xrange
yrange o:connectangles o:connectlocs o:hrpct o:opacity2 o:tablelimits o:tableproperties"
               "v:shape v:shapetype v:group v:rect v:roundrect v:oval v:line v:polyline v:arc v:curve v:image
v:imagedata v:path v:fill v:stroke v:shadow v:textbox v:h v:background o:extrusion o:skew v:textpath")
              (:numbers "position" "v:h")
              (:colour "chromakey color color2 embosscolor fillcolor recolortarget strokecolor o:borderbottomcolor
o:borderleftcolor o:borderrightcolor o:bordertopcolor")
              (:shape "id" "v:shape v:shapetype v:group v:rect v:roundrect v:oval v:line v:polyline v:arc v:curve
v:image")
              (:shape "o:spid")
              (:shape "type" "v:shape")
              (:formula "eqn" "v:f")
              (:style "style")
              (:words "string" "v:textpath")
              (:described "alt"))
            for within = (and elements (names elements))
            do (dolist (name (names attributes))
                 (let ((known (or (gethash name table) (setf (gethash name table) (make-hash-table :test 'equal)))))
                   (if within
                       (dolist (element within) (setf (gethash element known) kind))
                       (setf (gethash t known) kind))))))
    table)
  "The attributes of a Word document that may hold a word, each a table of the
elements that have it, or T for any, and the kind of value it is there:
:WORD, one of the few words the format has (*DOCX-FORMAT-WORDS*); :NAME, a
style's, and :FONT, a font's, both part of the design; :WORDS, what the document
shows beside a number or behind its text; :SHOWN, what is looked at elsewhere;
:DESCRIBED, what a picture or a table is said to show; and those
DOCX-KNOWN-VALUE tells apart.")

(defparameter *docx-needless-attributes*
  (cl-ppcre:create-scanner "\\A(?:w:rsid.*|w14:(?:paraId|textId)|wp14:(?:anchorId|editId)|o:(?:gfxdata|regroupid))\\z")
  "Matches the attributes that tell one time a Word document was worked on from another: taken out without a word.")

(defparameter *docx-plain-value*
  (cl-ppcre:create-scanner "\\A(?:[-+]?[0-9.]{1,20}(?:%|[a-z]{1,4})?|[0-9][0-9A-Fa-f]{1,7}|true|false|on|off|t|f|)\\z")
  "Matches a value that says nothing of anybody, whatever attribute has it: a
number, a measure, a yes or a no.")

(defun docx-known-address-p (address)
  "True when ADDRESS, that of a namespace, is one of Word's or of the World Wide Web Consortium's."
  (cl-ppcre:scan #.(concatenate 'string "\\A(?:http://schemas\\.(?:microsoft|openxmlformats)\\.(?:com|org)/|"
                                        "http://purl\\.oclc\\.org/ooxml/|urn:schemas-microsoft-com:|"
                                        "http://www\\.w3\\.org/)[\\w./:-]*\\z")
                 address))

(defparameter *docx-known-style-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\A\\s*(?:mso-[a-z-]+|position|width|height|margin(?:-[a-z]+)?|"
                        "left|top|right|bottom|z-index|rotation|flip|visibility|text-align|"
                        "layout-flow|v-[a-z-]+|font-(?:size|weight|style|variant)):"
                        "([\\w.%# -]{0,40})\\z"))
  "Matches one part of the style of an older Word's drawing that says a place, a size or a look of letters.")

(defun docx-known-style (style)
  "STYLE, the style attribute of an older Word's drawing, with what it says of place, size and letters alone."
  (format nil "~{~a~^;~}"
          (remove-if-not (lambda (part)
                           (cl-ppcre:register-groups-bind (value) (*docx-known-style-scanner* part)
                             (every #'docx-format-word-p (cl-ppcre:all-matches-as-strings "\\S+" value))))
                         (cl-ppcre:split ";" style))))

(defun docx-import-bookmark (name)
  "The name a template has for the bookmark NAME of the document it is made from:
NAME when Word itself made it up or it is such a one already, else place_1,
place_2 and on, after those the document has."
  (cond ((cl-ppcre:scan "\\A(?:_(?:Toc|Ref|Hlk|PAGEREF)\\d+|_GoBack|place_\\d{1,9})\\z" name) name)
        (t (alexandria:ensure-gethash
            (list :bookmark) (template-import-names *template-import*)
            (let ((last 0))
              (when *office-reading*
                (loop for (part . holds) in (docx-text-parts)
                      unless (member :unread holds) do
                  (cl-ppcre:do-register-groups ((#'parse-integer number))
                      ("[\"' ]place_(\\d{1,9})[\"' ]" (or (office-reading-text part :keep nil) ""))
                    (setf last (max last number)))))
              last))
           (template-import-own-name :bookmark name "place_~d"))))

(defun docx-format-word-p (word)
  "True when WORD is one the format of Word documents has for its values, in any
case (*DOCX-FORMAT-WORDS*), or a number or a measure, also in hexadecimal digits."
  (or (gethash (string-downcase word) *docx-format-words*)
      (cl-ppcre:scan *docx-plain-value* word)
      (cl-ppcre:scan "\\A(?=[A-Fa-f]*\\d)[0-9A-Fa-f]{1,20}\\z|\\A(?:[A-F]{2}|[A-F]{6}|[A-F]{8})\\z" word)))

(defun docx-guide-p (word)
  "True when WORD is what a drawing in a Word document calls a place or a length: a
number, or a name as Word gives them (w, hc, x1, connsiteX0, adj) or LibreOffice (textAreaLeft)."
  (cl-ppcre:scan #.(concatenate 'string "\\A(?:[-+]?[\\d.]{1,16}|\\d{0,2}[A-Za-z]{1,2}|(?:max|min)?adj(?:\\d{1,2})?|"
                                "\\d?cd\\d{1,2}|(?:connsite[XY]|[A-Za-z]{1,3})\\d{1,6}|"
                                "textArea(?:Left|Top|Right|Bottom)|GluePoint\\d{1,5}[XY])\\z")
                 word))

(defparameter *docx-formula-word*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\A(?:[*+][-/*]|\\+/|\\?:|abs|val|sum|prod(?:uct)?|mid|min|max|if|sqrt|mod|pin|sin|cos|tan|"
                        "[cs]?at2|(?:cos|sin)?atan2|sumangle|ellipse|[#@]\\d{1,5}|width|height|[xy]center|[xy]limo|"
                        "hasstroke|hasfill|pixellinewidth|linedrawn|pixelLineWidth|lineDrawn|"
                        "(?:pixel|emu)(?:Width|Height|width|height)2?)\\z"))
  "Matches a word of the formulas a drawing in a Word document is made by.")

(defun docx-guide-name (name)
  "What a template calls the place or length NAME of a shape in a Word document:
as it is where a program gave it (DOCX-GUIDE-P), else a name of the template's own,
the same wherever the shape uses it."
  (if (docx-guide-p name) name (template-import-own-name :guide name "own_~d")))

(defun docx-guide-formula (formula)
  "FORMULA, the sum a place in a shape of a Word document is worked out by (*/ w
1 2), with the places it uses called as the template calls them; NIL when it
begins with no operation the format has."
  (let ((words (cl-ppcre:all-matches-as-strings "\\S+" formula)))
    (and (member (first words)
                 '("*/" "+-" "+/" "?:" "abs" "at2" "cat2" "cos" "max" "min" "mod" "pin" "sat2" "sin" "sqrt" "tan"
                   "val")
                 :test #'equal)
         (format nil "~a~{ ~a~}" (first words) (mapcar #'docx-guide-name (rest words))))))

(defparameter *docx-required*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (elements . attributes) in
          '((("a:gd") ("fmla" . "val 0")) (("v:f") ("eqn" . "val 0"))
            (("a:off" "a:chOff" "a:pt" "a:pos" "wp:simplePos" "wp:start" "wp:lineTo") ("x" . "0") ("y" . "0"))
            (("a:ext" "a:chExt" "wp:extent") ("cx" . "0") ("cy" . "0"))
            (("a:rect" "wp:effectExtent") ("l" . "0") ("t" . "0") ("r" . "0") ("b" . "0"))
            (("a:arcTo") ("wR" . "0") ("hR" . "0") ("stAng" . "0") ("swAng" . "0"))
            (("a:cxn") ("ang" . "0")) (("a:gs") ("pos" . "0")) (("a:ds") ("d" . "100000") ("sp" . "100000"))
            (("a:prstGeom") ("prst" . "rect")) (("a:prstTxWarp") ("prst" . "textNoShape"))
            (("a:prstDash") ("val" . "solid")) (("a:srgbClr") ("val" . "000000")) (("a:schemeClr") ("val" . "tx1"))
            (("a:sysClr") ("val" . "windowText")) (("a:prstClr") ("val" . "black"))
            (("a:tint" "a:shade" "a:alpha" "a:lumMod" "a:lumOff" "a:satMod" "a:satOff" "a:hueMod" "a:hueOff")
             ("val" . "0"))
            (("a:scrgbClr") ("r" . "0") ("g" . "0") ("b" . "0"))
            (("a:hslClr") ("hue" . "0") ("sat" . "0") ("lum" . "0"))
            (("a:camera" "a14:camera") ("prst" . "orthographicFront"))
            (("a:lightRig") ("rig" . "threePt") ("dir" . "t"))
            (("a:rot") ("lat" . "0") ("lon" . "0") ("rev" . "0")) (("a:buAutoNum") ("type" . "arabicPeriod"))
            (("a:buChar") ("char" . "•")) (("a:font") "script")
            (("wp:docPr" "wp:cNvPr" "pic:cNvPr" "wps:cNvPr" "wpg:cNvPr" "wpc:cNvPr") ("id" . "0"))
            (("wp:positionH" "wp:positionV") ("relativeFrom" . "page"))
            (("wp:wrapSquare" "wp:wrapTight" "wp:wrapThrough") ("wrapText" . "bothSides"))
            (("wp:anchor") ("relativeHeight" . "0") ("behindDoc" . "0") ("locked" . "0") ("layoutInCell" . "1")
             ("allowOverlap" . "1"))
            (("w:fldChar") "w:fldCharType") (("w:abstractNum") "w:abstractNumId") (("w:num") "w:numId")
            (("w:lvl" "w:lvlOverride") "w:ilvl") (("w:tab") "w:pos") (("w:bookmarkStart" "w:bookmarkEnd") "w:id"))
          do (dolist (element elements)
               (dolist (attribute attributes)
                 (destructuring-bind (name . value) (alexandria:ensure-cons attribute)
                   (setf (gethash (list element name) table) (or value :whole))))))
    table)
  "The attributes the Word format requires of an element and whose value may go,
as (ELEMENT NAME): with what the element has instead, or :WHOLE where it goes
with the attribute, as one whose w:val goes does.")

(defparameter *docx-line-part*
  (cl-ppcre:create-scanner
   (concatenate 'string "[^A-Za-z\\\\/:]+|(?<![A-Za-z])(?:center|long|short|auto|none|"
                        "(?:top|bottom)?(?:[Ll]eft|[Rr]ight)|top|bottom|pt|in|cm|mm|pc|px|pi|emu|fd?|"
                        ;; a command with no numbers after it may stand right before another
                        "(?:x|e|nf|ns)*(?:x|e|nf|ns|[mlctrv]|ae|al|at|ar|wa|wr|qx|qy|qb|h[a-i]))(?![A-Za-z])"))
  "Matches a part of the numbers a drawing in a Word document is placed and drawn
by, with the letters between them (OFFICE-MADE-OF-P).")

(defun docx-known-value (kind value)
  "VALUE, that of an attribute of KIND (*DOCX-KNOWN-ATTRIBUTES*), as a template
has it, or NIL when it is none of its kind."
  (flet ((fits (regex) (and (cl-ppcre:scan regex value) value)))
    (ecase kind
      (:word (and (every #'docx-format-word-p (cl-ppcre:split " " value)) value))
      (:language (fits *office-language*))
      ;; what a program calls a part or a namespace by
      (:key (fits "\\A[A-Za-z0-9_.-]{1,40}(?: [a-z0-9]{1,8}){0,8}\\z"))
      (:name (template-design-name value :styles))
      (:font (template-design-name value :fonts))
      (:own-name (and (office-own-style-p value) value))
      (:setting (fits #.(concatenate 'string "\\A(?:compatibilityMode|overrideTableStyleFontSizeAndJustification|"
                                     "enableOpenTypeFeatures|doNotFlipMirrorIndents|"
                                     "differentiateMultirowTableHeaders|useWord2013TrackBottomHyphenation|"
                                     "allowHyphenationAtTrackBottom|allowSpaceOfSameStyleInTable)\\z")))
      (:date-format (and (docx-known-date-format-p value) value))
      (:signs (fits "\\A[^A-Za-z0-9]*\\z|\\A.\\z"))
      (:words (template-shown-words value))
      (:shown value)
      (:described (template-described value))
      (:script (fits #.(concatenate 'string "\\A(?:Arab|Armn|Beng|Bopo|Bugi|Cans|Cher|Deva|Ethi|Geor|Gujr|Guru|Hang|"
                                    "Hans|Hant|Hebr|Java|Jpan|Khmr|Knda|Laoo|Lisu|Mlym|Mong|Mymr|Nkoo|Olck|Orya|Osma|"
                                    "Phag|Sinh|Sora|Syrc|Syre|Syrj|Syrn|Tale|Talu|Taml|Telu|Tfng|Thaa|Thai|Tibt|Uigh|"
                                    "Viet|Yiii)\\z")))
      (:guide (docx-guide-name value))
      (:guide-formula (docx-guide-formula value))
      (:guid (fits "\\A\\{[0-9A-Fa-f-]{36}\\}\\z"))
      (:uri (and (docx-known-address-p value) value))
      (:office "Office")
      (:picture "Picture")
      (:bookmark (docx-import-bookmark value))
      ;; lists of numbers, with the letters that draw a line between
      (:numbers (and (office-made-of-p *docx-line-part* value) value))
      (:formula (and (every (lambda (word) (or (docx-guide-p word) (cl-ppcre:scan *docx-formula-word* word)))
                            (cl-ppcre:all-matches-as-strings "\\S+" value))
                     value))
      (:colour (cl-ppcre:register-groups-bind (name)
                   ("\\A([A-Za-z]{1,24}|#?[0-9A-Fa-f]{3,8})(?: [a-z]{1,12}(?:\\(\\d+\\))?)?(?: \\[\\d+\\])?\\z" value)
                 (and (or (docx-format-word-p name) (char= (char value 0) #\#)) value)))
      (:shape (fits "\\A#?(?:_x0000_[a-z]+\\d+|shape_\\d+|(?:PowerPlusWaterMarkObject|WordPictureWatermark)\\d+)\\z"))
      (:style (docx-known-style value)))))

(defun docx-check-prefix (prefix address)
  "Refuse the Word document being imported when it writes the names of the
namespace at ADDRESS, one a template keeps, with PREFIX, not the one every word
processor has for it, or uses that one for another: what it says could not be told."
  (let ((own (gethash address *ooxml-namespaces*)))
    (when (if own
              (and (gethash own *docx-known-prefixes*) (string/= own prefix))
              (and (gethash prefix *docx-known-prefixes*) (not (docx-known-address-p address))))
      (refuse "The document~@[ in ~a~] writes the names of ~a with the prefix ~s, as no office program does: ~
nothing made"
              *template-import-part* address prefix))))

(defun docx-known-tag (name tag)
  "TAG, the opening tag of the element NAME of a Word document, with the
attributes alone that are known to name nobody, each other one noted
\(TEMPLATE-IMPORT-TOOK); NIL when the element is nothing without what went."
  (let ((kept '()) (whole t) (prefixes '()))
    (flet ((keep (attribute value written)
             (unless (string= value written) (setf whole nil))
             (push attribute kept)
             (push value kept))
           (take (attribute)
             (setf whole nil)
             (unless (cl-ppcre:scan *docx-needless-attributes* attribute)
               (template-import-took :words (if (cl-ppcre:scan ":val\\z" attribute)
                                                     name
                                                     (format nil "~a of ~a" attribute name))))))
      (let ((start (1+ (length name))) (end (- (length tag) 1)))
        ;; the namespaces first: what is named by their prefixes may stand before them
        (when (search "xmlns" tag)
          (xml-map-attributes (lambda (attribute value)
                                (when (and (uiop:string-prefix-p "xmlns:" attribute) (docx-known-address-p value))
                                  (push (subseq attribute 6) prefixes)))
                              tag start end))
        (xml-map-attributes
         (lambda (attribute written)
           (let* ((value (xml-text-value written)) (known (gethash attribute *docx-known-attributes*))
                  (kind (and known (or (gethash name known) (gethash t known)))))
             (cond ((uiop:string-prefix-p "xmlns" attribute)
                    (if (docx-known-address-p value) (keep attribute value value) (take "xmlns")))
                   ((or (string= attribute "mc:Ignorable") (string= attribute "Requires"))
                    ;; a prefix with no namespace would make Word refuse the document
                    (keep attribute
                          (if (string= attribute "Requires")
                              (or (docx-known-value :key value) "")
                              (format nil "~{~a~^ ~}" (intersection (cl-ppcre:split "\\s+" value) prefixes
                                                                    :test #'string=)))
                          value))
                   ((uiop:string-prefix-p "r:" attribute)
                    (if (docx-known-value :key value) (keep attribute value value) (take attribute)))
                   ((cl-ppcre:scan *docx-needless-attributes* attribute) (take attribute))
                   ((and (null kind) (cl-ppcre:scan *docx-plain-value* value)) (keep attribute value value))
                   (t (let ((new (and kind (or (docx-known-value kind value)
                                               (and (cl-ppcre:scan *docx-plain-value* value) value)))))
                        (cond ((setf new (or new (let ((required (gethash (list name attribute) *docx-required*)))
                                                   (when required (take attribute))
                                                   (when (eq required :whole) (return-from docx-known-tag nil))
                                                   required)))
                               (keep attribute new value))
                              ((or (cl-ppcre:scan ":val\\z" attribute) (eq kind :own-name))
                               (take attribute)
                               (return-from docx-known-tag nil))
                              (t (take attribute))))))))
         tag start end))
      (if whole
          tag
          (format nil "<~a~:{ ~a=\"~a\"~}~:[~;/~]>" name
                  (loop for (value attribute) on kept by #'cddr
                        for pairs = (cons (list attribute (xml-escape value)) pairs)
                        finally (return pairs))
                  (uiop:string-suffix-p tag "/>"))))))

(defun docx-import-known (xml)
  "XML, a part of a Word document being imported, with what is known to name
nobody alone (this file's header): the rest taken out, each thing noted."
  (office-change-elements
   xml
   (lambda (name tag)
     (when (search "xmlns" tag)
       (xml-map-attributes (lambda (attribute value)
                             (when (uiop:string-prefix-p "xmlns" attribute)
                               (docx-check-prefix (subseq attribute (min 6 (length attribute)))
                                                  (xml-text-value value))))
                           tag (1+ (length name)) (1- (length tag))))
     (let ((never (gethash name *docx-never-kept*))
           (prefix (subseq name 0 (or (position #\: name) 0))))
       (cond (never
              (when (stringp never) (template-import-note never))
              :drop)
             ;; what a program had marked words as, the words kept
             ((member name '("w:smartTag" "w:customXml") :test #'string=) :unwrap)
             ;; a diagram or a chart goes with what holds it, never leaving a frame of nothing
             ((and (string= name "a:graphicData")
                   (not (cl-ppcre:scan "/(?:picture|wordprocessing(?:Shape|Group|Canvas))\\z"
                                       (or (xml-value tag name "uri") ""))))
              (template-import-note "its charts and diagrams left out")
              '(:mark :unknown-drawing))
             ((string= name "w:drawing")
              (list :ask tag (lambda (names marks)
                               (declare (ignore names))
                               (not (member :unknown-drawing marks)))))
             ((or (not (gethash prefix *docx-known-prefixes*))
                  (and (string= prefix "w14") (not (gethash name *docx-known-later-elements*))))
              (unless (cl-ppcre:scan "\\A(?:w1[4-9]\\w*|sl)\\z" prefix) (template-import-took :words name))
              :drop)
             (t (or (docx-known-tag name tag) :drop)))))
   :words-p #'docx-known-words-p))

;;; Fields

(defparameter *docx-known-fields*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (kind . names) in
          '((:kept "PAGE" "NUMPAGES" "SECTIONPAGES" "SECTION" "LISTNUM" "AUTONUM" "AUTONUMLGL" "AUTONUMOUT")
            (:named "SEQ" "STYLEREF" "TOC" "SYMBOL")
            (:bookmark "REF" "PAGEREF" "NOTEREF")
            (:today "DATE" "TIME")
            (:dated "CREATEDATE" "SAVEDATE" "PRINTDATE")
            (:author "AUTHOR" "LASTSAVEDBY" "USERNAME" "LASTAUTHOR")
            (:title "TITLE")
            (:fact "SUBJECT" "KEYWORDS" "COMMENTS")
            (:fetched "INCLUDEPICTURE" "INCLUDETEXT" "INCLUDE")
            (:as-text "CITATION" "BIBLIOGRAPHY" "=" "EQ")
            ;; what tells of the writer or of where the document is, in its text too
            (:telling "FILENAME" "TEMPLATE" "USERINITIALS" "USERADDRESS"))
          do (dolist (name names) (setf (gethash name table) kind)))
    table)
  "The fields of a Word document an import knows, each with what a template made
from it has in its place: the field itself, with no words but those of the
format (:KEPT), names of its design (:NAMED) or a bookmark (:BOOKMARK); the day a
report opens (:TODAY); a place for the new note's date (:DATED), author, title or
fact; the field where it fetches from the web and what it last showed where not
\(:FETCHED); what it last showed (:AS-TEXT). One the table has not is taken out with what it
showed, as one :TELLING is.")

(defun docx-known-field (instruction)
  "What the field of INSTRUCTION is to an import, two values: its kind
\(*DOCX-KNOWN-FIELDS*), NIL when it is not known, and the fact it shows when it
is a :FACT. INFO and DOCPROPERTY are read as the fact they name."
  (let* ((name (docx-field-name instruction)) (kind (gethash name *docx-known-fields*)))
    (cond ((member name '("INFO" "DOCPROPERTY" "DOCVARIABLE") :test #'string=)
           (let* ((fact (find-if-not (lambda (word) (char= (char word 0) #\\)) (rest (docx-field-words instruction))))
                  (fact (and fact (string-trim " \"" fact)))
                  (known (and fact (string/= name "DOCVARIABLE")
                              (gethash (remove #\Space (string-upcase fact)) *docx-known-fields*))))
             (cond ((or (null fact) (string= fact "")) nil)
                   ((member known '(:author :title :dated :telling)) known)
                   (t (values :fact fact)))))
          ((eq kind :fact) (values kind (string-capitalize name)))
          ;; those that run something or fetch from elsewhere are kept as their text
          ((docx-field-imported instruction) (or kind :as-text))
          (t kind))))

(defun docx-known-date-format-p (format)
  "True when FORMAT, how a Word field writes a date, is of the letters of dates and the short words between them."
  (every (lambda (word)
           (cl-ppcre:scan #.(concatenate 'string "\\A(?:d{1,4}|M{1,4}|y{1,4}|[hH]{1,2}|m{1,2}|s{1,2}|"
                                                 "(?i:am|pm|a|p|den|der|de|del|of|the|at|kl|um|uhr|le|st|nd|rd|th))\\z")
                         word))
         (cl-ppcre:all-matches-as-strings "[^\\W\\d_]+" format)))

(defparameter *docx-number-forms*
  (cl-ppcre:create-scanner
   (concatenate 'string "(?i)\\A(?:(?:merge|char)format(?:inet)?|arabic(?:dash)?|roman|"
                        "alphabetic|ordinal|cardtext|ordtext|hex|dollartext|upper|lower|"
                        "firstcap|caps)\\z"))
  "Matches the ways a field may write a number or its words, after \\*.")

(defun docx-named-in-field (words)
  "WORDS, what a field of a Word document names of its design (a style, a kind of
caption, a level, a mark between numbers), noted when they may name somebody; NIL
when they say where a file is."
  (when (template-design-name words)
    (dolist (name (cl-ppcre:split "[,;]" words) words)
      (when (or (cl-ppcre:scan "[^\\W\\d_]{2}" name) (cl-ppcre:scan *office-long-number* name))
        (template-design-name name :styles)))))

(defun docx-known-instruction (instruction kind)
  "INSTRUCTION, a Word field's of KIND (*DOCX-KNOWN-FIELDS*), as a string of the
words of it that name nobody: a switch goes with an argument that may."
  (let ((words (docx-field-words instruction)) (kept '()) (first t))
    (flet ((bare (word) (string-trim "\"" word))
           (switch-p (word) (char= (char word 0) #\\)))
      (push (pop words) kept)
      (loop while words
            do (let* ((word (pop words))
                      (argument (and (switch-p word) words (not (switch-p (first words))) (bare (first words)))))
                 (cond ((cl-ppcre:scan "\\A\\\\\\*" word)
                        (let ((form (or argument (subseq word 2))))
                          (when argument (pop words))
                          (when (cl-ppcre:scan *docx-number-forms*
                                               form)
                            (push (format nil "\\* ~a" form) kept))))
                       ((string= word "\\@")
                        (when argument
                          (pop words)
                          (when (docx-known-date-format-p argument) (push (format nil "\\@ \"~a\"" argument) kept))))
                       ((string= word "\\#")
                        (when argument
                          (pop words)
                          (unless (cl-ppcre:scan "[A-Za-wyz]{2}" argument)
                            (push (format nil "\\# \"~a\"" argument) kept))))
                       ((switch-p word)
                        (when (cl-ppcre:scan "\\A\\\\[A-Za-z!]{1,2}\\z" word)
                          (cond ((or (null argument) (not (member kind '(:named :bookmark)))) (push word kept))
                                ;; a name of the design, a level, a mark between numbers
                                ((and (eq kind :named) (docx-named-in-field argument))
                                 (push (format nil "~a ~a" word (pop words)) kept))
                                ((and (eq kind :bookmark) (not (cl-ppcre:scan "\\w" argument)))
                                 (push (format nil "~a ~a" word (pop words)) kept))
                                (t (pop words)))))
                       ((and first (eq kind :bookmark))
                        (let ((name (docx-import-bookmark (bare word)))) (when name (push name kept))))
                       ((and (eq kind :named) (docx-named-in-field (bare word))) (push word kept)))
                 (unless (switch-p word) (setf first nil)))))
    (format nil "~{~a~^ ~}" (nreverse kept))))
