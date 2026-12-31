;;;; test/foreign-words.lisp --- Every word of a file made elsewhere told, and none of them taken for markup.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each table below lists the ways a kind of file can hold words, a line for
;;;; each, MARK standing where a word goes. One file is made of a whole table,
;;;; each MARK a word of its own, and every one of them must be in what is read.
;;;; A way not thought of before is one more line.

(in-package #:tuatara.tests)

(define-test foreign-words
  :description "Office files, OpenDocument files and LaTeX documents holding every construct their readers know,
and some they are not likely to: each word is in the note read or said to be left out, whatever part it stands in,
and words that look like Org's own marks never become them.")

(defun marks-filled (xml word)
  "XML with each MARK in it as WORD, a function of no arguments, gives it."
  (cl-ppcre:regex-replace-all "MARK" xml (lambda (match) (declare (ignore match)) (funcall word)) :simple-calls t))

(defun ways-filled (ways)
  "WAYS, each (NAME XML), as two values: the XML of each with a word of its own
for each MARK, and a list of (WORD . NAME) of the words given."
  (let ((words '()) (n 0))
    (values (loop for (name xml) in ways
                  collect (marks-filled xml (lambda ()
                                              (let ((word (format nil "kea~dx" (incf n))))
                                                (push (cons word name) words)
                                                word))))
            (nreverse words))))

(defun ways-not-told (words note)
  "The names of WORDS, as WAYS-FILLED gives them, that NOTE does not hold."
  (remove-duplicates (loop for (word . name) in words unless (search word note) collect name) :test #'equal))

;;; Word documents

(defparameter *docx-words-namespaces*
  "xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships' xmlns:m='http://schemas.openxmlformats.org/officeDocument/2006/math' xmlns:mc='http://schemas.openxmlformats.org/markup-compatibility/2006' xmlns:wp='http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main' xmlns:pic='http://schemas.openxmlformats.org/drawingml/2006/picture' xmlns:wps='http://schemas.microsoft.com/office/word/2010/wordprocessingShape' xmlns:c='http://schemas.openxmlformats.org/drawingml/2006/chart' xmlns:dgm='http://schemas.openxmlformats.org/drawingml/2006/diagram' xmlns:v='urn:schemas-microsoft-com:vml' xmlns:o='urn:schemas-microsoft-com:office:office'"
  "The namespaces of the parts of the Word documents these tests make.")

(defparameter *docx-word-ways*
  '(("text" "<w:p><w:r><w:t>MARK</w:t></w:r></w:p>")
    ("words between the text of a run" "<w:p><w:r><w:t>MARK</w:t><w:tab/><w:t>MARK</w:t><w:br/><w:t>MARK</w:t><w:cr/><w:t>MARK</w:t><w:br w:type='page'/><w:t>MARK</w:t><w:noBreakHyphen/><w:t>MARK</w:t></w:r></w:p>")
    ("text of every look" "<w:p><w:r><w:rPr><w:b/><w:i/><w:u w:val='single'/><w:strike/></w:rPr><w:t>MARK</w:t></w:r><w:r><w:rPr><w:vertAlign w:val='superscript'/></w:rPr><w:t>MARK</w:t></w:r><w:r><w:rPr><w:vertAlign w:val='subscript'/></w:rPr><w:t>MARK</w:t></w:r><w:r><w:rPr><w:dstrike/></w:rPr><w:t>MARK</w:t></w:r></w:p>")
    ("hidden text" "<w:p><w:r><w:rPr><w:vanish/></w:rPr><w:t>MARK</w:t></w:r><w:r><w:rPr><w:webHidden/><w:color w:val='FFFFFF'/></w:rPr><w:t>MARK</w:t></w:r></w:p>")
    ("a heading" "<w:p><w:pPr><w:outlineLvl w:val='1'/></w:pPr><w:r><w:t>MARK</w:t></w:r></w:p>")
    ("a title" "<w:p><w:pPr><w:pStyle w:val='Title'/></w:pPr><w:r><w:t>MARK</w:t></w:r></w:p>")
    ("a caption and its table" "<w:p><w:pPr><w:pStyle w:val='Caption'/></w:pPr><w:r><w:t>MARK</w:t></w:r></w:p><w:tbl><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:tbl>")
    ("an item of a list" "<w:p><w:pPr><w:numPr><w:ilvl w:val='0'/><w:numId w:val='1'/></w:numPr></w:pPr><w:r><w:t>MARK</w:t></w:r></w:p>")
    ("a table in a table's cell" "<w:tbl><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p><w:tbl><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:tbl><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:tbl>")
    ("merged, deleted and inserted rows and cells" "<w:tbl><w:tr><w:trPr><w:ins w:id='1' w:author='Ann'/></w:trPr><w:tc><w:tcPr><w:gridSpan w:val='2'/></w:tcPr><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr><w:tr><w:trPr><w:del w:id='2' w:author='Ann'/></w:trPr><w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:tbl>")
    ("rows and cells in controls" "<w:tbl><w:sdt><w:sdtContent><w:tr><w:sdt><w:sdtContent><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:sdtContent></w:sdt></w:tr></w:sdtContent></w:sdt><w:customXml><w:tr><w:customXml><w:tc><w:customXml><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:customXml></w:tc></w:customXml></w:tr></w:customXml></w:tbl>")
    ("rows in every element that stands around them" "<w:tbl><mc:AlternateContent><mc:Choice Requires='wps'><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></mc:Choice><mc:Fallback><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></mc:Fallback></mc:AlternateContent><w:smartTag><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:smartTag><w:ins w:id='1' w:author='Ann'><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:ins><w:del w:id='2' w:author='Bo'><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:del><w:sdt><w:sdtContent><mc:AlternateContent><mc:Choice Requires='wps'><w:customXml><w:ins w:id='1' w:author='Ann'><w:smartTag><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:smartTag></w:ins></w:customXml></mc:Choice><mc:Fallback></mc:Fallback></mc:AlternateContent></w:sdtContent></w:sdt><w:ins w:id='1' w:author='Ann'><mc:AlternateContent><mc:Choice Requires='wps'><w:sdt><w:sdtContent><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:sdtContent></w:sdt></mc:Choice><mc:Fallback><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></mc:Fallback></mc:AlternateContent></w:ins><mc:AlternateContent><mc:Fallback><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></mc:Fallback></mc:AlternateContent></w:tbl>")
    ("cells in every element that stands around them" "<w:tbl><w:tr><mc:AlternateContent><mc:Choice Requires='wps'><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></mc:Choice><mc:Fallback><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></mc:Fallback></mc:AlternateContent><w:smartTag><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:smartTag><w:ins w:id='1' w:author='Ann'><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:ins><w:del w:id='2' w:author='Bo'><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:del><w:sdt><w:sdtContent><mc:AlternateContent><mc:Choice Requires='wps'><w:customXml><w:ins w:id='1' w:author='Ann'><w:smartTag><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:smartTag></w:ins></w:customXml></mc:Choice><mc:Fallback></mc:Fallback></mc:AlternateContent></w:sdtContent></w:sdt></w:tr></w:tbl>")
    ("paragraphs in every element that stands around them" "<w:smartTag><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:smartTag><w:ins w:id='1' w:author='Ann'><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:ins><mc:AlternateContent><mc:Choice Requires='wps'><w:sdt><w:sdtContent><w:customXml><mc:AlternateContent><mc:Choice Requires='wps'><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Choice><mc:Fallback><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent></w:customXml></w:sdtContent></w:sdt></mc:Choice><mc:Fallback><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent><w:sdt><w:sdtContent><w:ins w:id='1' w:author='Ann'><mc:AlternateContent><mc:Choice Requires='wps'><w:smartTag><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:smartTag></mc:Choice><mc:Fallback></mc:Fallback></mc:AlternateContent></w:ins></w:sdtContent></w:sdt><w:del w:id='2' w:author='Bo'><w:sdt><w:sdtContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:sdtContent></w:sdt></w:del>")
    ("and in a cell" "<w:tbl><w:tr><w:tc><w:smartTag><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:smartTag><w:ins w:id='1' w:author='Ann'><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:ins><mc:AlternateContent><mc:Choice Requires='wps'><w:sdt><w:sdtContent><w:customXml><mc:AlternateContent><mc:Choice Requires='wps'><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Choice><mc:Fallback><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent></w:customXml></w:sdtContent></w:sdt></mc:Choice><mc:Fallback><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent><w:sdt><w:sdtContent><w:ins w:id='1' w:author='Ann'><mc:AlternateContent><mc:Choice Requires='wps'><w:smartTag><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:smartTag></mc:Choice><mc:Fallback></mc:Fallback></mc:AlternateContent></w:ins></w:sdtContent></w:sdt><w:del w:id='2' w:author='Bo'><w:sdt><w:sdtContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:sdtContent></w:sdt></w:del><w:tbl><mc:AlternateContent><mc:Choice Requires='wps'><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></mc:Choice><mc:Fallback><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></mc:Fallback></mc:AlternateContent><w:smartTag><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:smartTag></w:tbl></w:tc></w:tr></w:tbl>")
    ("elements not known around everything" "<w:bogus><w:p><w:r><w:t>MARK</w:t></w:r></w:p><w:tbl><w:bogus><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr><w:tr><w:bogus><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:bogus></w:tr></w:bogus></w:tbl></w:bogus><w:p><w:bogus><w:r><w:bogus><w:t>MARK</w:t></w:bogus></w:r></w:bogus></w:p>")
    ("words between rows and cells, and runs in no paragraph" "<w:tbl><w:p><w:r><w:t>MARK</w:t></w:r></w:p><w:tr><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tbl><w:r><w:t>MARK</w:t></w:r><w:tbl><w:tr><w:tc><w:r><w:t>MARK</w:t></w:r><w:bogus><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:bogus></w:tc></w:tr></w:tbl>")
    ("a control of paragraphs" "<w:sdt><w:sdtContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p><w:tbl><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:tbl></w:sdtContent></w:sdt>")
    ("elements around runs" "<w:p><w:smartTag><w:r><w:t>MARK</w:t></w:r></w:smartTag><w:sdt><w:sdtContent><w:r><w:t>MARK</w:t></w:r></w:sdtContent></w:sdt><w:customXml><w:r><w:t>MARK</w:t></w:r></w:customXml><w:bdo w:val='rtl'><w:r><w:t>MARK</w:t></w:r></w:bdo><w:dir w:val='rtl'><w:r><w:t>MARK</w:t></w:r></w:dir></w:p>")
    ("tracked changes" "<w:p><w:ins w:id='3' w:author='Ann'><w:r><w:t>MARK</w:t></w:r></w:ins><w:del w:id='4' w:author='Bo'><w:r><w:delText>MARK</w:delText></w:r></w:del><w:moveFrom w:id='5' w:author='Bo'><w:r><w:t>MARK</w:t></w:r></w:moveFrom><w:moveTo w:id='6' w:author='Bo'><w:r><w:t>MARK</w:t></w:r></w:moveTo></w:p>")
    ("a link to elsewhere" "<w:p><w:hyperlink r:id='rIdLink'><w:r><w:t>MARK</w:t></w:r></w:hyperlink></w:p>")
    ("a link to a place" "<w:p><w:hyperlink w:anchor='here'><w:r><w:t>MARK</w:t></w:r></w:hyperlink></w:p>")
    ("a simple field" "<w:p><w:fldSimple w:instr=' INCLUDETEXT MARK '><w:r><w:t>MARK</w:t></w:r></w:fldSimple></w:p>")
    ("a field in runs" "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText> INCLUDETEXT \"MARK\" </w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>MARK</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>")
    ("a field never ended" "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText> ASK \"MARK\" </w:instrText></w:r></w:p>")
    ("an instruction in no field" "<w:p><w:r><w:instrText>QUOTE MARK</w:instrText></w:r></w:p>")
    ("a link written as a field, with a tip" "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText> HYPERLINK \"https://example.org/MARK\" \\o \"MARK\" </w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>MARK</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>")
    ("a word and its reading" "<w:p><w:r><w:ruby><w:rt><w:r><w:t>MARK</w:t></w:r></w:rt><w:rubyBase><w:r><w:t>MARK</w:t></w:r></w:rubyBase></w:ruby></w:r></w:p>")
    ("a symbol and its font" "<w:p><w:r><w:sym w:font='MARK' w:char='F0FC'/></w:r></w:p>")
    ("an equation" "<w:p><m:oMath><m:r><m:t>MARK</m:t></m:r><m:f><m:num><m:r><m:t>MARK</m:t></m:r></m:num><m:den><m:r><m:t>MARK</m:t></m:r></m:den></m:f><m:sSubSup><m:e><m:r><m:t>MARK</m:t></m:r></m:e><m:sub><m:r><m:t>MARK</m:t></m:r></m:sub><m:sup><m:r><m:t>MARK</m:t></m:r></m:sup></m:sSubSup><m:rad><m:deg><m:r><m:t>MARK</m:t></m:r></m:deg><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:rad></m:oMath></w:p>")
    ("more of an equation" "<w:p><m:oMathPara><m:oMath><m:nary><m:sub><m:r><m:t>MARK</m:t></m:r></m:sub><m:sup><m:r><m:t>MARK</m:t></m:r></m:sup><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:nary><m:d><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:d><m:m><m:mr><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:mr></m:m><m:eqArr><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:eqArr><m:func><m:fName><m:r><m:t>MARK</m:t></m:r></m:fName><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:func><m:limLow><m:e><m:r><m:t>MARK</m:t></m:r></m:e><m:lim><m:r><m:t>MARK</m:t></m:r></m:lim></m:limLow><m:limUpp><m:e><m:r><m:t>MARK</m:t></m:r></m:e><m:lim><m:r><m:t>MARK</m:t></m:r></m:lim></m:limUpp><m:sPre><m:sub><m:r><m:t>MARK</m:t></m:r></m:sub><m:sup><m:r><m:t>MARK</m:t></m:r></m:sup><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:sPre><m:acc><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:acc><m:bar><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:bar><m:groupChr><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:groupChr><m:borderBox><m:e><m:r><m:t>MARK</m:t></m:r></m:e></m:borderBox></m:oMath></m:oMathPara></w:p>")
    ("Word's own text in an equation" "<w:p><m:oMath><m:r><w:t>MARK</w:t></m:r><w:ins w:id='7' w:author='Ann'><m:r><m:t>MARK</m:t></m:r></w:ins></m:oMath></w:p>")
    ("an equation between paragraphs" "<m:oMathPara><m:oMath><m:r><m:t>MARK</m:t></m:r></m:oMath></m:oMathPara>")
    ("a choice between paragraphs" "<mc:AlternateContent><mc:Choice Requires='wps'><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Choice></mc:AlternateContent>")
    ("a choice in a paragraph" "<w:p><mc:AlternateContent><mc:Choice Requires='wps'><w:r><w:t>MARK</w:t></w:r></mc:Choice></mc:AlternateContent><w:r><mc:AlternateContent><mc:Fallback><w:t>MARK</w:t></mc:Fallback></mc:AlternateContent></w:r></w:p>")
    ("a drawn text box" "<w:p><w:r><w:drawing><wp:inline><a:graphic><a:graphicData uri='x'><wps:wsp><wps:txbx><w:txbxContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p><w:p><w:r><w:t>MARK</w:t></w:r></w:p><w:tbl><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:tbl></w:txbxContent></wps:txbx></wps:wsp></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
    ("an older text box" "<w:p><w:r><w:pict><v:shape><v:textbox><w:txbxContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:txbxContent></v:textbox></v:shape></w:pict></w:r></w:p>")
    ("a link's tip" "<w:p><w:hyperlink w:anchor='here' w:tooltip='MARK'><w:r><w:t>MARK</w:t></w:r></w:hyperlink><w:hyperlink r:id='rIdLink' w:tooltip='MARK'><w:r><w:t>MARK</w:t></w:r></w:hyperlink></w:p>")
    ("a form's list" "<w:p><w:r><w:fldChar w:fldCharType='begin'><w:ffData><w:name w:val='MARK'/><w:entryMacro w:val='MARK'/><w:exitMacro w:val='MARK'/><w:helpText w:type='text' w:val='MARK'/><w:statusText w:type='text' w:val='MARK'/><w:ddList><w:listEntry w:val='MARK'/><w:listEntry w:val='MARK'/></w:ddList></w:ffData></w:fldChar></w:r><w:r><w:instrText> FORMDROPDOWN </w:instrText></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>")
    ("a form's text" "<w:p><w:r><w:fldChar w:fldCharType='begin'><w:ffData><w:name w:val='MARK'/><w:entryMacro w:val='MARK'/><w:exitMacro w:val='MARK'/><w:helpText w:type='text' w:val='MARK'/><w:statusText w:type='text' w:val='MARK'/><w:textInput><w:default w:val='MARK'/></w:textInput></w:ffData></w:fldChar></w:r><w:r><w:instrText> FORMTEXT </w:instrText></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>")
    ("a control's title and choices" "<w:sdt><w:sdtPr><w:alias w:val='MARK'/><w:tag w:val='MARK'/><w:dropDownList><w:listItem w:displayText='MARK' w:value='MARK'/></w:dropDownList></w:sdtPr><w:sdtContent><w:p><w:sdt><w:sdtPr><w:alias w:val='MARK'/></w:sdtPr><w:sdtContent><w:r><w:t>MARK</w:t></w:r></w:sdtContent></w:sdt></w:p></w:sdtContent></w:sdt>")
    ("a table's title and description" "<w:tbl><w:tblPr><w:tblCaption w:val='MARK'/><w:tblDescription w:val='MARK'/></w:tblPr><w:sdt><w:sdtPr><w:alias w:val='MARK'/></w:sdtPr><w:sdtContent><w:tr><w:tc><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:tc></w:tr></w:sdtContent></w:sdt></w:tbl>")
    ("a picture's own description and its link's tip" "<w:p><w:r><w:drawing><wp:inline><wp:docPr id='1' name='Picture 1'><a:hlinkClick tooltip='MARK'/></wp:docPr><a:graphic><a:graphicData uri='x'><pic:pic><pic:nvPicPr><pic:cNvPr id='1' name='n' title='MARK' descr='MARK'/></pic:nvPicPr><pic:blipFill><a:blip r:embed='rIdPicture'/></pic:blipFill></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
    ("an older picture's title" "<w:p><w:r><w:pict><v:shape title='MARK' alt='MARK'><v:imagedata r:id='rIdPicture' o:title='MARK'/></v:shape></w:pict></w:r></w:p>")
    ("what an older program shows instead, in a run" "<w:p><w:r><mc:AlternateContent><mc:Choice Requires='wps'><w:t>MARK</w:t></mc:Choice><mc:Fallback><w:pict><v:shape alt='MARK'><v:textbox><w:txbxContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:txbxContent></v:textbox></v:shape></w:pict></mc:Fallback></mc:AlternateContent></w:r></w:p>")
    ("what an older program shows instead, elsewhere" "<w:p><mc:AlternateContent><mc:Choice Requires='wps'><w:r><w:t>MARK</w:t></w:r></mc:Choice><mc:Fallback><w:r><w:t>MARK</w:t></w:r></mc:Fallback></mc:AlternateContent></w:p><mc:AlternateContent><mc:Choice Requires='wps'><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Choice><mc:Fallback><w:p><w:r><w:t>MARK</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent>")
    ("fields that number or refer" "<w:p><w:fldSimple w:instr=' TC &quot;MARK&quot; '/><w:fldSimple w:instr=' STYLEREF MARK '><w:r><w:t>MARK</w:t></w:r></w:fldSimple><w:fldSimple w:instr=' HYPERLINK \\l &quot;MARK&quot; \\o &quot;MARK&quot; '><w:r><w:t>MARK</w:t></w:r></w:fldSimple></w:p>")
    ("a picture's description" "<w:p><w:r><w:drawing><wp:inline><wp:docPr id='1' name='Picture 1' descr='MARK'/><a:graphic><a:graphicData uri='x'><pic:pic><pic:blipFill><a:blip r:embed='rIdPicture'/></pic:blipFill></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
    ("a picture's title" "<w:p><w:r><w:drawing><wp:inline><wp:docPr id='1' name='Picture 1' title='MARK'/></wp:inline></w:drawing></w:r></w:p>")
    ("a picture's title beside its description" "<w:p><w:r><w:drawing><wp:inline><wp:docPr id='1' name='Picture 1' title='MARK' descr='MARK'/></wp:inline></w:drawing></w:r></w:p>")
    ("a text box's description" "<w:p><w:r><w:drawing><wp:inline><wp:docPr id='1' name='Box' descr='MARK'/><a:graphic><a:graphicData uri='x'><wps:wsp><wps:txbx><w:txbxContent><w:p><w:r><w:t>MARK</w:t></w:r></w:p></w:txbxContent></wps:txbx></wps:wsp></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
    ("words drawn as a shape" "<w:p><w:r><w:pict><v:shape id='PowerPlusWaterMarkObject1'><v:textpath string='MARK'/></v:shape></w:pict></w:r></w:p>")
    ("an older picture's description" "<w:p><w:r><w:pict><v:shape alt='MARK'><v:imagedata r:id='rIdPicture' o:title='x'/></v:shape></w:pict></w:r></w:p>")
    ("a chart's words" "<w:p><w:r><w:drawing><wp:inline><a:graphic><a:graphicData uri='http://schemas.openxmlformats.org/drawingml/2006/chart'><c:chart r:id='rIdChart'/></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
    ("a diagram's words" "<w:p><w:r><w:drawing><wp:inline><a:graphic><a:graphicData uri='http://schemas.openxmlformats.org/drawingml/2006/diagram'><dgm:relIds r:dm='rIdDiagram'/></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")
    ("a piece of another document" "<w:altChunk r:id='rIdChunk'/>")
    ("text by a mark of place, and a bookmark" "<w:p><w:bookmarkStart w:id='1' w:name='x'/><w:r><w:t>MARK</w:t></w:r><w:r><w:ptab w:relativeTo='margin' w:alignment='right' w:leader='none'/><w:t>MARK</w:t></w:r><w:bookmarkEnd w:id='1'/><w:proofErr w:type='spellStart'/></w:p>"))
  "The ways the body, a header, a note, a text box or a cell of a Word document
can hold words, each (NAME XML).")

(defparameter *docx-word-places*
  '(("the body" "word/document.xml" "~a")
    ("a cell" "word/document.xml" "<w:tbl><w:tr><w:tc>~a</w:tc></w:tr></w:tbl>")
    ("a control" "word/document.xml" "<w:sdt><w:sdtContent>~a</w:sdtContent></w:sdt>")
    ("a text box" "word/document.xml" "<w:p><w:r><w:pict><v:shape><v:textbox><w:txbxContent>~a</w:txbxContent></v:textbox></v:shape></w:pict></w:r></w:p>")
    ("a footnote" "word/footnotes.xml" "<w:footnote w:id='1'>~a</w:footnote>")
    ("an endnote" "word/endnotes.xml" "<w:endnote w:id='1'>~a</w:endnote>")
    ("a comment" "word/comments.xml" "<w:comment w:id='1' w:author='Kim'>~a</w:comment>")
    ("a header" "word/header1.xml" "~a")
    ("a footer" "word/footer1.xml" "~a"))
  "Where in a Word document the words of *DOCX-WORD-WAYS* can stand, each (NAME
PART FORMAT), the control FORMAT putting them in the place.")

(defun docx-words-relations (more)
  "The relations of each part of the Word documents these tests make that holds text, and MORE, XML."
  (format nil "<Relationships ~a>~:{<Relationship Id='rId~a' Type='~a/~a' Target='~a'~@[ TargetMode='~a'~]/>~}~a</Relationships>"
          *ooxml-test-relations*
          (loop for (id type target mode) in '(("Link" "hyperlink" "https://example.org/kea" "External")
                                               ("Picture" "image" "media/image1.png")
                                               ("Chart" "chart" "charts/chart1.xml")
                                               ("Diagram" "diagramData" "diagrams/data1.xml")
                                               ("Chunk" "aFChunk" "chunk1.html")
                                               ("Footnotes" "footnotes" "footnotes.xml")
                                               ("Endnotes" "endnotes" "endnotes.xml")
                                               ("Comments" "comments" "comments.xml")
                                               ("Header" "header" "header1.xml") ("Footer" "footer" "footer1.xml"))
                collect (list id *ooxml-test-types* type target mode))
          more))

(defun docx-words-parts (place body &key (extra "word") (parts '()) (relations ""))
  "The parts of a Word document whose PLACE, one of *DOCX-WORD-PLACES*, holds
BODY, XML; its chart and its diagram say EXTRA; PARTS
more of its parts, RELATIONS more relations of each."
  (destructuring-bind (part control) (rest place)
    (let ((held (format nil control body)))
      (flet ((text-part (name root standard)
               (cons name (format nil "<w:~a ~a>~a</w:~a>" root *docx-words-namespaces*
                                  (if (string= name part) held standard) root))))
        (append
         parts
         (list (cons "word/document.xml"
                     (format nil "<w:document ~a><w:body>~a<w:p><w:r><w:footnoteReference w:id='1'/><w:endnoteReference w:id='1'/><w:commentReference w:id='1'/></w:r></w:p><w:sectPr><w:headerReference r:id='rIdHeader'/><w:footerReference r:id='rIdFooter'/></w:sectPr></w:body></w:document>"
                             *docx-words-namespaces* (if (string= part "word/document.xml") held "")))
               (text-part "word/footnotes.xml" "footnotes" "")
               (text-part "word/endnotes.xml" "endnotes" "")
               (text-part "word/comments.xml" "comments" "")
               (text-part "word/header1.xml" "hdr" "<w:p/>")
               (text-part "word/footer1.xml" "ftr" "<w:p/>")
               (cons "word/charts/chart1.xml"
                     (format nil "<c:chartSpace ~a><c:chart><c:title><c:tx><c:rich><a:p><a:r><a:t>~a</a:t></a:r></a:p></c:rich></c:tx></c:title><c:ser><c:tx><c:strRef><c:strCache><c:pt idx='0'><c:v>~:*~a</c:v></c:pt></c:strCache></c:strRef></c:tx></c:ser></c:chart></c:chartSpace>"
                             *docx-words-namespaces* extra))
               (cons "word/diagrams/data1.xml"
                     (format nil "<dgm:dataModel ~a><dgm:ptLst><dgm:pt><dgm:t><a:p><a:r><a:t>~a</a:t></a:r></a:p></dgm:t></dgm:pt></dgm:ptLst></dgm:dataModel>"
                             *docx-words-namespaces* extra))
               (cons "word/chunk1.html" "<p>chunk</p>") (cons "word/media/image1.png" "x"))
         (loop for name in '("document" "footnotes" "endnotes" "comments" "header1" "footer1")
               collect (cons (format nil "word/_rels/~a.xml.rels" name) (docx-words-relations relations))))))))

(defun docx-words-note (place body &rest arguments)
  "The note read from the Word document DOCX-WORDS-PARTS makes of PLACE, BODY and ARGUMENTS."
  (apply #'docx-test-note (apply #'docx-words-parts place body arguments)))

(define-test (foreign-words word-documents-lose-no-word)
  ;; every way of holding words, in every place that can hold it
  (dolist (place *docx-word-places*)
    (multiple-value-bind (xml words) (ways-filled *docx-word-ways*)
      (is equal '() (ways-not-told words (docx-words-note place (format nil "~{~a~}" xml))) "~a" (first place)))))

(defparameter *docx-core-ways*
  '(("the title" "dc:title") ("the subject" "dc:subject") ("who made it" "dc:creator") ("its description" "dc:description")
    ("its keywords" "cp:keywords") ("its category" "cp:category") ("its status" "cp:contentStatus")
    ("who changed it last" "cp:lastModifiedBy") ("its version" "cp:version") ("its identifier" "dc:identifier")
    ("its language" "dc:language") ("its revision" "cp:revision") ("when it was printed" "cp:lastPrinted"))
  "What an Office file says of itself in docProps/core.xml, each (NAME ELEMENT).")

(defparameter *docx-app-ways*
  '(("the company" "Company") ("the program" "Application") ("the template" "Template") ("the manager" "Manager")
    ("the base of its links" "HyperlinkBase"))
  "What an Office file says of itself in docProps/app.xml, each (NAME ELEMENT).")

(defun office-facts-parts (core app)
  "The parts docProps/core.xml and docProps/app.xml holding the XML CORE and APP."
  (list (cons "docProps/core.xml"
              (format nil "<cp:coreProperties xmlns:cp='http://schemas.openxmlformats.org/package/2006/metadata/core-properties' xmlns:dc='http://purl.org/dc/elements/1.1/'>~a</cp:coreProperties>"
                      core))
        (cons "docProps/app.xml"
              (format nil "<Properties xmlns='http://schemas.openxmlformats.org/officeDocument/2006/extended-properties'>~a</Properties>"
                      app))))

(defun fact-ways (ways)
  "WAYS, each (NAME ELEMENT), as WAYS-FILLED takes them: ELEMENT holding a MARK."
  (loop for (name element) in ways collect (list name (format nil "<~a>MARK</~:*~a>" element))))

(define-test (foreign-words word-documents-facts-and-loose-notes-told)
  ;; what the file says of itself; the notes and comments nothing in its text refers to; the words of its other parts
  (multiple-value-bind (xml words)
      (ways-filled (append (fact-ways *docx-core-ways*) (fact-ways *docx-app-ways*)))
    (let ((note (docx-words-note (first *docx-word-places*) ""
                                 :parts (office-facts-parts
                                         (format nil "~{~a~}" (subseq xml 0 (length *docx-core-ways*)))
                                         (format nil "~{~a~}" (nthcdr (length *docx-core-ways*) xml))))))
      (is equal '() (ways-not-told words note))))
  (loop for (part inside) in '(("word/footnotes.xml" "<w:footnote w:id='7'><w:p><w:r><w:t>kea loose</w:t></w:r></w:p></w:footnote>")
                               ("word/endnotes.xml" "<w:endnote w:id='7'><w:p><w:r><w:t>kea loose</w:t></w:r></w:p></w:endnote>")
                               ("word/comments.xml" "<w:comment w:id='7' w:author='Kim'><w:p><w:r><w:t>kea loose</w:t></w:r></w:p></w:comment>"))
        do (true (search "kea loose" (docx-words-note (list "loose" part "~a") inside)) "~a" part))
  (loop for name in '("word/settings.xml" "word/glossary/document.xml" "customXml/item1.xml" "docProps/custom.xml"
                      "word/header9.xml" "word/people.xml")
        do (true (search name (docx-words-note (first *docx-word-places*) ""
                                               :parts (list (cons name "<w:x xmlns:w='x'><w:t>kea</w:t></w:x>"))))
                 "~a" name)))

(define-test (foreign-words word-documents-words-aside-are-told)
  ;; variables, what a field left out says, a box checked or not, and the kept data of fields
  (let ((note (docx-words-note (first *docx-word-places*)
                               (format nil "~{~a~}~{<w:p><w:fldSimple w:instr='~a'/></w:p>~}"
                                       (loop for state in '("<w:default w:val='1'/>" "<w:default w:val='1'/><w:checked w:val='0'/>")
                                             collect (format nil "<w:p><w:r><w:fldChar w:fldCharType='begin'><w:fldData>a2Vh</w:fldData><w:ffData><w:checkBox>~a</w:checkBox></w:ffData></w:fldChar></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>"
                                                             state))
                                       '("PAGE \\* MERGEFORMAT" "TOC \\o \"1-3\" \\h" "PAGEREF _Toc12 \\h" "DATE \\@ \"d MMMM\""
                                         "SEQ Kea \\* ARABIC" "SEQ Kea \\* ARABIC"))
                               :parts (list (cons "word/settings.xml"
                                                  (format nil "<w:settings ~a><w:docVars><w:docVar w:name='client' w:val='Weka &#x202E;Ltd'/></w:docVars></w:settings>"
                                                          *docx-words-namespaces*))))))
    (note-holds note "- Document variables :: client = Weka <202E>Ltd" "- Fields that number or refer :: SEQ Kea "
                "[form field: checked]" "[form field: not checked]"
                "word/document.xml (2 fields' own data)")
    (dolist (field '("PAGE" "TOC" "DATE")) (false (search field note) "~a" field))))

(define-test (foreign-words another-form-of-the-same-words-is-not-told-again)
  ;; Word writes a text box twice: the same words, however they are cut, are there once
  (let ((note (docx-words-note (first *docx-word-places*)
                               "<w:p><w:r><mc:AlternateContent><mc:Choice Requires='wps'><w:drawing><wp:inline><a:graphic><a:graphicData uri='x'><wps:wsp><wps:txbx><w:txbxContent><w:p><w:r><w:t>weka moa</w:t></w:r></w:p></w:txbxContent></wps:txbx></wps:wsp></a:graphicData></a:graphic></wp:inline></w:drawing></mc:Choice><mc:Fallback><w:pict><v:shape><v:textbox><w:txbxContent><w:p><w:r><w:t>weka </w:t></w:r><w:r><w:t>moa</w:t></w:r></w:p></w:txbxContent></v:textbox></v:shape></w:pict></mc:Fallback></mc:AlternateContent></w:r></w:p>")))
    (is = 1 (cl-ppcre:count-matches "weka" note) "~a" note)
    (false (search "for other programs" note))))

(define-test (foreign-words rows-and-cells-in-other-elements-read-once)
  (dolist (place *docx-word-places*)
    (let ((note (docx-words-note place "<w:tbl><mc:AlternateContent><mc:Choice Requires='wps'><w:tr><w:tc><w:p><w:r><w:t>weka</w:t></w:r></w:p></w:tc></w:tr></mc:Choice><mc:Fallback><w:tr><w:tc><w:p><w:r><w:t>weka</w:t></w:r></w:p></w:tc></w:tr></mc:Fallback></mc:AlternateContent><w:tr><mc:AlternateContent><mc:Choice Requires='wps'><w:tc><w:p><w:r><w:t>moa</w:t></w:r></w:p></w:tc></mc:Choice><mc:Fallback><w:tc><w:p><w:r><w:t>moa</w:t></w:r></w:p></w:tc></mc:Fallback></mc:AlternateContent></w:tr></w:tbl><mc:AlternateContent><mc:Choice Requires='wps'><w:p><w:r><w:t>kaka</w:t></w:r></w:p></mc:Choice><mc:Fallback><w:p><w:r><w:t>kaka</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent>")))
      (dolist (word '("weka" "moa" "kaka"))
        (is = 1 (cl-ppcre:count-matches word note) "~a, ~a: ~a" (first place) word note))
      (false (search "for other programs" note) "~a" (first place))))
  ;; one put in or taken out with the element around it is marked so
  (let ((note (docx-words-note (first *docx-word-places*) "<w:tbl><w:tr><w:tc><w:p><w:r><w:t>kea</w:t></w:r></w:p></w:tc></w:tr><w:ins w:id='1' w:author='Ann'><w:tr><w:tc><w:p><w:r><w:t>weka</w:t></w:r></w:p></w:tc></w:tr></w:ins><w:tr><w:del w:id='2' w:author='Bo'><w:tc><w:p><w:r><w:t>moa</w:t></w:r></w:p></w:tc></w:del></w:tr></w:tbl>")))
    (note-holds note "_weka_" "+moa+")))

(define-test (foreign-words what-stands-around-rows-is-told-once)
  ;; of a table in a cell too: its controls and what older programs show
  (let* ((table (format nil "<w:tbl><w:tblPr><w:tblCaption w:val='kaka'/></w:tblPr><w:sdt><w:sdtPr><w:alias w:val='kiwi'/></w:sdtPr><w:sdtContent>~a</w:sdtContent></w:sdt><mc:AlternateContent><mc:Choice Requires='wps'>~:*~a</mc:Choice><mc:Fallback>~a</mc:Fallback></mc:AlternateContent></w:tbl>"
                        "<w:tr><w:tc><w:p><w:r><w:t>weka</w:t></w:r></w:p></w:tc></w:tr>" "<w:tr><w:tc><w:p><w:r><w:t>tui</w:t></w:r></w:p></w:tc></w:tr>"))
         (inside table))
    (dotimes (depth 3)
      (let ((note (docx-words-note (first *docx-word-places*) inside)))
        (dolist (word '("kaka" "kiwi" "tui"))
          (is = 1 (cl-ppcre:count-matches word note) "~a, ~d deep: ~a" word depth note)))
      (setf inside (format nil "<w:tbl><w:tr><w:tc>~a<w:p/></w:tc></w:tr></w:tbl>" inside)))))

(define-test (foreign-words marks-of-the-reader-itself-make-no-link)
  ;; a [ before what the reader writes in brackets would begin a link with it
  (dolist (xml '("<w:r><w:t>[</w:t></w:r><w:r><w:fldChar w:fldCharType='begin'><w:ffData><w:name w:val='zz'/></w:ffData></w:fldChar></w:r><w:r><w:t>]</w:t></w:r>"
                 "<w:r><w:t>[</w:t></w:r><w:r><w:footnoteReference w:id='1'/></w:r><w:r><w:t>]</w:t></w:r>"
                 "<w:r><w:t>[</w:t></w:r><w:ins w:id='1' w:author='A'><w:r><w:tab/></w:r></w:ins><w:r><w:t>]</w:t></w:r>"
                 "<w:r><w:t>[</w:t></w:r><w:fldSimple w:instr='ASK zz'/><w:r><w:t>]</w:t></w:r>"
                 "<w:r><w:t>[</w:t></w:r><w:r><w:object/></w:r><w:r><w:t>]</w:t></w:r>"
                 "<w:r><w:t>[</w:t></w:r><w:sdt><w:sdtPr><w:alias w:val='zz'/></w:sdtPr></w:sdt><w:r><w:t>]</w:t></w:r>"
                 "<w:r><w:t>[</w:t></w:r><m:oMath><m:r><m:t>x</m:t></m:r></m:oMath><w:r><w:t>]</w:t></w:r>"))
    (let ((note (docx-words-note (first *docx-word-places*) (format nil "<w:p>~a</w:p>" xml))))
      (false (cl-ppcre:scan "\\[\\[" note) "~a: ~a" xml note)))
  (false (cl-ppcre:scan "\\[\\[" (odf-test-note "text" "<text:p>[<text:note><text:note-body><text:p>kea</text:p></text:note-body></text:note>]</text:p>"))))

(define-test (foreign-words notes-of-one-id-are-all-told)
  (loop for (what part element) in '(("a footnote" "word/footnotes.xml" "footnote") ("a comment" "word/comments.xml" "comment"))
        for note = (docx-words-note (list what part "~a")
                                    (format nil "~{<w:~a w:id='1'><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:~2:*~a>~*~}"
                                            (list element "weka" element "moa" element "tui")))
        do (note-holds note "weka" "moa" "tui")))

(define-test (foreign-words data-of-fields-hides-no-other-words)
  ;; a part not shown that holds some says its other words too; one not whole is counted as written
  (flet ((line (xml)
           (cl-ppcre:scan-to-strings
            "word/other.*" (not-shown-line (docx-words-note (first *docx-word-places*) "<w:p/>"
                                                            :parts (list (cons "word/other.xml" (format nil "<w:x ~a>~a</w:x>" *docx-words-namespaces* xml))))))))
    (is string= "word/other.xml (1 field's own data)" (line "<w:fldData>AAAA</w:fldData>"))
    (is string= "word/other.xml (1 field's own data, 1 piece of text)" (line "<w:fldData>AAAA</w:fldData><w:t>kea</w:t>"))
    (is string= "word/other.xml (2 fields' own data)" (line "<w:fldData>AAAA</w:fldData><w:fldData>AA"))))

(define-test (foreign-words notes-given-in-two-forms-are-told)
  ;; a footnote or a comment in a choice: the newer form is read, and that the other says something else is told
  (loop for (what part element) in '(("a footnote" "word/footnotes.xml" "footnote") ("an endnote" "word/endnotes.xml" "endnote")
                                     ("a comment" "word/comments.xml" "comment"))
        do (loop for (other told-p) in '(("moa" t) ("weka" nil))
                 for form = "<w:~a w:id='1'><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:~2:*~a>"
                 for note = (docx-words-note (list what part "~a")
                                             (format nil "<mc:AlternateContent><mc:Choice Requires='wps'>~a</mc:Choice><mc:Fallback>~a</mc:Fallback></mc:AlternateContent>"
                                                     (format nil form element "weka") (format nil form element other)))
                 do (is = 1 (cl-ppcre:count-matches "weka" note) "~a: ~a" what note)
                    (is eq told-p (and (search (format nil "~a (1 note with other words for other programs)" part) note) t)
                        "~a: ~a" what note))))

(define-test (foreign-words notes-of-a-full-note-not-called-loose)
  ;; what refers to a footnote may stand in the words left out where the note is full
  (let ((parts (docx-words-parts (first *docx-word-places*)
                                 (format nil "<w:p><w:r><w:t>~a</w:t></w:r></w:p><w:p><w:r><w:t>end</w:t></w:r></w:p>"
                                         (make-string 3000 :initial-element #\k)))))
    (setf (cdr (assoc "word/footnotes.xml" parts :test #'string=))
          (format nil "<w:footnotes ~a><w:footnote w:id='1'><w:p><w:r><w:t>kea</w:t></w:r></w:p></w:footnote></w:footnotes>"
                  *docx-words-namespaces*))
    (let ((note (let ((tuatara.defaults::*office-note-size-limit* 2000)) (apply #'docx-test-note parts))))
      (true (search "The rest is left out" note) "~a" note)
      (false (search "Notes nothing in the text refers to" note) "~a" note)
      (is = 1 (cl-ppcre:count-matches "The rest is left out" note) "~a" note))))

;;; OpenDocument files

(defparameter *odt-word-ways*
  '(("a paragraph" "<text:p>MARK<text:s text:c='2'/>MARK<text:tab/>MARK<text:line-break/>MARK</text:p>")
    ("a heading" "<text:h text:outline-level='2'>MARK</text:h>")
    ("a title" "<text:p text:style-name='Title'>MARK</text:p>")
    ("spans" "<text:p><text:span text:style-name='x'>MARK<text:span>MARK</text:span></text:span></text:p>")
    ("hidden text" "<text:p>a<text:hidden-text text:condition='1' text:string-value='MARK'/></text:p>")
    ("a list and what its items hold" "<text:list><text:list-header><text:p>MARK</text:p></text:list-header><text:list-item><text:h>MARK</text:h><text:p>MARK</text:p><text:list><text:list-item><text:p>MARK</text:p></text:list-item></text:list></text:list-item></text:list>")
    ("a numbered paragraph" "<text:numbered-paragraph><text:p>MARK</text:p></text:numbered-paragraph>")
    ("a table, its header rows and groups" "<table:table><table:table-header-rows><table:table-row><table:table-cell><text:p>MARK</text:p></table:table-cell></table:table-row></table:table-header-rows><table:table-row-group><table:table-rows><table:table-row><table:table-cell><text:p>MARK</text:p><text:list><text:list-item><text:p>MARK</text:p></text:list-item></text:list></table:table-cell></table:table-row></table:table-rows></table:table-row-group></table:table>")
    ("a covered cell" "<table:table><table:table-row><table:table-cell><text:p>a</text:p></table:table-cell><table:covered-table-cell><text:p>MARK</text:p></table:covered-table-cell></table:table-row></table:table>")
    ("a table in a cell" "<table:table><table:table-row><table:table-cell><table:table table:is-sub-table='true'><table:table-row><table:table-cell><text:p>MARK</text:p></table:table-cell></table:table-row></table:table></table:table-cell></table:table-row></table:table>")
    ("a section" "<text:section text:name='s'><text:p>MARK</text:p></text:section>")
    ("a hidden section" "<text:section text:name='MARK' text:display='none'><text:p>MARK</text:p></text:section>")
    ("a table of contents" "<text:table-of-content><text:index-body><text:index-title><text:p>MARK</text:p></text:index-title><text:p>MARK</text:p></text:index-body></text:table-of-content>")
    ("a link" "<text:p><text:a xlink:href='https://example.org/MARK'>MARK</text:a><text:a xlink:href='#here'>MARK</text:a></text:p>")
    ("a footnote and an endnote" "<text:p>a<text:note text:note-class='footnote'><text:note-citation>1</text:note-citation><text:note-body><text:p>MARK</text:p><text:list><text:list-item><text:p>MARK</text:p></text:list-item></text:list></text:note-body></text:note><text:note text:note-class='endnote'><text:note-body><text:p>MARK</text:p></text:note-body></text:note></text:p>")
    ("a comment" "<text:p>a<office:annotation><dc:creator>MARK</dc:creator><dc:date>2026-01-02</dc:date><text:p>MARK</text:p></office:annotation></text:p>")
    ("a list in a comment" "<text:p>a<office:annotation><dc:creator>Kim</dc:creator><text:p>MARK</text:p><text:list><text:list-item><text:p>MARK</text:p></text:list-item></text:list></office:annotation></text:p>")
    ("a text box" "<text:p><draw:frame draw:name='b'><draw:text-box><text:p>MARK</text:p><table:table><table:table-row><table:table-cell><text:p>MARK</text:p></table:table-cell></table:table-row></table:table></draw:text-box></draw:frame></text:p>")
    ("shapes, alone and in groups" "<draw:g><draw:custom-shape><text:p>MARK</text:p></draw:custom-shape><draw:g><draw:rect><text:p>MARK</text:p></draw:rect><draw:line><text:p>MARK</text:p></draw:line></draw:g></draw:g><text:p><draw:caption><text:p>MARK</text:p></draw:caption></text:p>")
    ("the descriptions of groups" "<text:p><draw:g><svg:title>MARK</svg:title><svg:desc>MARK</svg:desc><draw:g><svg:desc>MARK</svg:desc><draw:rect><svg:title>MARK</svg:title><text:p>MARK</text:p></draw:rect></draw:g></draw:g></text:p>")
    ("a picture's description" "<text:p><draw:frame draw:name='n'><draw:image xlink:href='Pictures/1.png'/><svg:desc>MARK</svg:desc></draw:frame></text:p>")
    ("a picture's title" "<text:p><draw:frame draw:name='n'><draw:image xlink:href='Pictures/1.png'/><svg:title>MARK</svg:title></draw:frame></text:p>")
    ("a picture's title beside its description" "<text:p><draw:frame draw:name='n'><draw:image xlink:href='Pictures/1.png'/><svg:title>MARK</svg:title><svg:desc>MARK</svg:desc></draw:frame></text:p>")
    ("a text box's description" "<text:p><draw:frame draw:name='n'><draw:text-box><text:p>MARK</text:p></draw:text-box><svg:desc>MARK</svg:desc></draw:frame></text:p>")
    ("a word and its reading" "<text:p><text:ruby><text:ruby-base>MARK</text:ruby-base><text:ruby-text>MARK</text:ruby-text></text:ruby></text:p>")
    ("fields" "<text:p><text:date>MARK</text:date><text:author-name>MARK</text:author-name><text:placeholder>MARK</text:placeholder><text:user-field-get>MARK</text:user-field-get><text:reference-ref>MARK</text:reference-ref><text:meta-field>MARK</text:meta-field><text:meta>MARK</text:meta><text:some-new-element>MARK</text:some-new-element></text:p>")
    ("text on a condition" "<text:p><text:conditional-text text:condition='MARK' text:string-value-if-true='MARK' text:string-value-if-false='MARK'>MARK</text:conditional-text><text:hidden-paragraph text:condition='MARK'/></text:p>")
    ("elements around paragraphs" "<text:some-new-element><text:p>MARK</text:p></text:some-new-element>"))
  "The ways an OpenDocument text can hold words, each (NAME XML).")

(defparameter *odt-word-places*
  '(("the body" "~a" nil)
    ("a section" "<text:section text:name='s'>~a</text:section>" nil)
    ("a cell" "<table:table><table:table-row><table:table-cell>~a</table:table-cell></table:table-row></table:table>" nil)
    ("a text box" "<text:p><draw:frame><draw:text-box>~a</draw:text-box></draw:frame></text:p>" nil)
    ("a footnote" "<text:p>a<text:note text:note-class='footnote'><text:note-body>~a</text:note-body></text:note></text:p>" nil)
    ("a header" "~a" t))
  "Where in an OpenDocument text the words of *ODT-WORD-WAYS* can stand, each
(NAME FORMAT HEADER), HEADER true for one of a page style.")

(defun odt-words-note (place &rest bodies)
  "The note read from an OpenDocument text with a PLACE, one of *ODT-WORD-PLACES*, for each of BODIES, XML."
  (destructuring-bind (control header) (rest place)
    (let ((held (loop for body in bodies collect (format nil control body))))
      (if header
          (odf-test-note "text" "<text:p>a</text:p>"
                         :styles (format nil "<office:master-styles>~{<style:master-page style:name='Standard'><style:header>~a</style:header></style:master-page>~}</office:master-styles>"
                                         held))
          (odf-test-note "text" (format nil "~{~a~}" held))))))

(define-test (foreign-words opendocument-texts-lose-no-word)
  ;; every way of holding words, in every place that can hold it
  (dolist (place *odt-word-places*)
    (multiple-value-bind (xml words) (ways-filled *odt-word-ways*)
      (is equal '() (ways-not-told words (apply #'odt-words-note place xml)) "~a" (first place)))))

(defparameter *ods-word-ways*
  '(("a cell's words" "<table:table-cell office:value-type='string'><text:p>MARK</text:p><text:p>MARK</text:p></table:table-cell>")
    ("a cell's value alone" "<table:table-cell office:value-type='string' office:string-value='MARK'/>")
    ("a cell's parts" "<table:table-cell office:value-type='string'><text:p><text:span>MARK</text:span><text:a xlink:href='https://example.org/MARK'>MARK</text:a></text:p></table:table-cell>")
    ("a cell's formula" "<table:table-cell table:formula='of:=\"MARK\"' office:value-type='string'><text:p>MARK</text:p></table:table-cell>")
    ("a cell's comment" "<table:table-cell office:value-type='string'><office:annotation><dc:creator>MARK</dc:creator><text:p>MARK</text:p></office:annotation><text:p>MARK</text:p></table:table-cell>")
    ("a comment on an empty cell" "<table:table-cell><office:annotation><text:p>MARK</text:p><text:list><text:list-item><text:p>MARK</text:p></text:list-item></text:list></office:annotation></table:table-cell>")
    ("a covered cell" "<table:covered-table-cell office:value-type='string'><text:p>MARK</text:p></table:covered-table-cell>")
    ("a shape in a cell" "<table:table-cell><draw:custom-shape><text:p>MARK</text:p></draw:custom-shape></table:table-cell>"))
  "The ways a cell of an OpenDocument spreadsheet can hold words, each (NAME XML).")

(defparameter *odp-word-ways*
  '(("the title" "<draw:frame presentation:class='title'><draw:text-box><text:p>MARK</text:p></draw:text-box></draw:frame>")
    ("text" "<draw:frame presentation:class='outline'><draw:text-box><text:list><text:list-item><text:p>MARK</text:p><text:list><text:list-item><text:p>MARK</text:p></text:list-item></text:list></text:list-item></text:list></draw:text-box></draw:frame>")
    ("shapes in groups" "<draw:g><draw:custom-shape><text:p>MARK</text:p></draw:custom-shape><draw:g><draw:connector><text:p>MARK</text:p></draw:connector></draw:g></draw:g>")
    ("the descriptions of shapes" "<draw:g><svg:title>MARK</svg:title><draw:g><svg:desc>MARK</svg:desc><draw:rect><svg:desc>MARK</svg:desc></draw:rect></draw:g></draw:g><draw:frame presentation:class='title'><draw:text-box/><svg:title>MARK</svg:title></draw:frame>")
    ("a table" "<draw:frame><table:table><table:table-row><table:table-cell><text:p>MARK</text:p></table:table-cell></table:table-row></table:table><draw:image xlink:href='Pictures/1.png'/></draw:frame>")
    ("a picture" "<draw:frame><draw:image xlink:href='Pictures/1.png'/><svg:title>MARK</svg:title><svg:desc>MARK</svg:desc></draw:frame>")
    ("side words" "<draw:frame presentation:class='footer'><draw:text-box><text:p>MARK</text:p></draw:text-box></draw:frame>")
    ("a comment" "<office:annotation><dc:creator>MARK</dc:creator><text:p>MARK</text:p></office:annotation>")
    ("the notes" "<presentation:notes><draw:frame presentation:class='notes'><draw:text-box><text:p>MARK</text:p></draw:text-box></draw:frame></presentation:notes>")
    ("a shape of the notes' own" "<presentation:notes><draw:custom-shape><text:p>MARK</text:p></draw:custom-shape><draw:frame><draw:text-box><text:p>MARK</text:p></draw:text-box></draw:frame></presentation:notes>"))
  "The ways a page of an OpenDocument presentation can hold words, each (NAME XML).")

(define-test (foreign-words opendocument-sheets-and-slides-lose-no-word)
  (multiple-value-bind (xml words) (ways-filled *ods-word-ways*)
    (flet ((note (control) (odf-test-note "spreadsheet"
                                          (format nil "<table:table table:name='A'>~?</table:table>" control
                                                  (list (format nil "~{~a~}" xml))))))
      (dolist (control '("<table:table-row>~a</table:table-row>"
                         "<table:table-row-group><table:table-rows><table:table-row table:visibility='collapse'>~a</table:table-row></table:table-rows></table:table-row-group>"
                         "<table:table-column table:number-columns-repeated='99' table:visibility='collapse'/><table:table-header-rows><table:table-row>~a</table:table-row></table:table-header-rows>"))
        (is equal '() (ways-not-told words (note control)) "~a" control))))
  (multiple-value-bind (xml words) (ways-filled *odp-word-ways*)
    ;; a page for each
    (is equal '() (ways-not-told words (odf-test-note "presentation"
                                                      (format nil "~{<draw:page>~a</draw:page>~}" xml))))))

;;; Workbooks and presentations

(defparameter *xlsx-word-ways*
  '(("a cell's own words" "<c t='inlineStr'><is><t>MARK</t></is></c>")
    ("words in runs" "<c t='inlineStr'><is><r><rPr><b/></rPr><t>MARK</t></r><r><t>MARK</t></r></is></c>")
    ("a formula and its result" "<c t='str'><f>\"MARK\"</f><v>MARK</v></c>")
    ("an error" "<c t='e'><v>MARK</v></c>")
    ("a number" "<c><v>MARK</v></c>")
    ("a string the file does not hold" "<c t='s'><v>MARK</v></c>")
    ("a day" "<c t='d'><v>MARK</v></c>")
    ("a kind not known" "<c t='kea'><v>MARK</v></c>"))
  "The ways a cell of an Excel workbook can hold words, each (NAME XML).")

(defun xlsx-words-note (rows)
  "The note read from an Excel workbook of one sheet, very hidden, of ROWS, XML."
  (xlsx-test-note
   "<sheets><sheet name='kea0x' sheetId='1' state='veryHidden' ns5:id='rId1'/></sheets><definedNames><definedName name='kea00x' hidden='1'>\"kea000x\"</definedName></definedNames>"
   (cons "xl/_rels/workbook.xml.rels"
         (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/></Relationships>"
                 *ooxml-test-relations* *ooxml-test-types*))
   (cons "xl/worksheets/sheet1.xml"
         (format nil "<worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData>~a</sheetData><headerFooter><oddHeader>&amp;Lkea0000x</oddHeader></headerFooter></worksheet>"
                 rows))))

(define-test (foreign-words workbooks-lose-no-word)
  (multiple-value-bind (xml words) (ways-filled *xlsx-word-ways*)
    (dolist (row '("<row>~{~a~}</row>" "<row hidden='1'>~{~a~}</row>"))
      (let ((note (xlsx-words-note (format nil row xml))))
        (is equal '() (ways-not-told words note) "~a" row)
        (note-holds note "kea0x" "kea00x" "kea000x" "kea0000x")))))

(defparameter *slide-word-ways*
  '(("the title" "<p:sp><p:nvSpPr><p:nvPr><p:ph type='title'/></p:nvPr></p:nvSpPr><p:txBody><a:p><a:r><a:t>MARK</a:t></a:r></a:p><a:p><a:r><a:t>MARK</a:t></a:r></a:p></p:txBody></p:sp>")
    ("text, a break and a field" "<p:sp><p:txBody><a:p><a:r><a:t>MARK</a:t></a:r><a:br/><a:r><a:t>MARK</a:t></a:r><a:fld type='slidenum'><a:t>MARK</a:t></a:fld></a:p></p:txBody></p:sp>")
    ("shapes in groups" "<p:grpSp><p:grpSp><p:sp><p:txBody><a:p><a:r><a:t>MARK</a:t></a:r></a:p></p:txBody></p:sp></p:grpSp><p:sp><p:txBody><a:p><a:r><a:t>MARK</a:t></a:r></a:p></p:txBody></p:sp></p:grpSp>")
    ("a table" "<p:graphicFrame><a:graphic><a:graphicData uri='http://schemas.openxmlformats.org/drawingml/2006/table'><a:tbl><a:tr><a:tc><a:txBody><a:p><a:r><a:t>MARK</a:t></a:r></a:p></a:txBody></a:tc></a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>")
    ("a picture's description" "<p:pic><p:nvPicPr><p:cNvPr id='1' name='n' descr='MARK'/></p:nvPicPr></p:pic>")
    ("a picture's title" "<p:pic><p:nvPicPr><p:cNvPr id='1' name='n' title='MARK'/></p:nvPicPr></p:pic>")
    ("a choice" "<mc:AlternateContent><mc:Choice><p:sp><p:txBody><a:p><a:r><a:t>MARK</a:t></a:r></a:p></p:txBody></p:sp></mc:Choice></mc:AlternateContent>")
    ("a group's and a line's description" "<p:grpSp><p:nvGrpSpPr><p:cNvPr id='1' name='n' descr='MARK'/></p:nvGrpSpPr></p:grpSp><p:cxnSp><p:nvCxnSpPr><p:cNvPr id='1' name='n' descr='MARK'/></p:nvCxnSpPr></p:cxnSp>")
    ("a shape's description" "<p:sp><p:nvSpPr><p:cNvPr id='1' name='n' title='MARK' descr='MARK'/></p:nvSpPr></p:sp><p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id='1' name='n' descr='MARK'/></p:nvGraphicFramePr></p:graphicFrame>")
    ("a description in a choice" "<p:sp><mc:AlternateContent><mc:Choice><p:nvSpPr><p:cNvPr id='1' name='n' descr='MARK'/></p:nvSpPr></mc:Choice></mc:AlternateContent></p:sp>")
    ("the descriptions of shapes in shapes" "<p:sp><p:nvSpPr><p:cNvPr id='1' name='n' descr='MARK'/></p:nvSpPr><p:sp><p:nvSpPr><p:cNvPr id='2' name='n' descr='MARK'/></p:nvSpPr></p:sp></p:sp><p:pic><p:pic><p:nvPicPr><p:cNvPr id='3' name='n' descr='MARK'/></p:nvPicPr></p:pic></p:pic>")
    ("a choice for older programs alone" "<mc:AlternateContent><mc:Fallback><p:sp><p:txBody><a:p><a:r><a:t>MARK</a:t></a:r></a:p></p:txBody></p:sp></mc:Fallback></mc:AlternateContent>"))
  "The ways a slide of a PowerPoint presentation can hold words, each (NAME XML).")

(defun pptx-words-note (slides &optional parts)
  "The note read from a PowerPoint presentation of SLIDES, each the XML of its shapes, and more PARTS."
  (let ((p "xmlns:p='http://schemas.openxmlformats.org/presentationml/2006/main' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships' xmlns:mc='http://schemas.openxmlformats.org/markup-compatibility/2006'")
        (numbers (loop for nil in slides for n from 1 collect n)))
    (tuatara.defaults::pptx-read-note
     "test.pptx"
     :octets (apply #'ooxml-test-octets
                    "ppt/presentation.xml"
                    (cons "ppt/presentation.xml"
                          (format nil "<p:presentation ~a><p:sldIdLst>~{<p:sldId r:id='rId~d'/>~}</p:sldIdLst></p:presentation>"
                                  p numbers))
                    (cons "ppt/_rels/presentation.xml.rels"
                          (format nil "<Relationships ~a>~:{<Relationship Id='rId~d' Type='~a/slide' Target='slides/slide~d.xml'/>~}</Relationships>"
                                  *ooxml-test-relations* (loop for n in numbers collect (list n *ooxml-test-types* n))))
                    (append (loop for slide in slides
                                  for n in numbers
                                  collect (cons (format nil "ppt/slides/slide~d.xml" n)
                                        (format nil "<p:sld ~a><p:cSld><p:spTree>~a</p:spTree></p:cSld></p:sld>"
                                                p slide)))
                            parts)))))

(define-test (foreign-words presentations-lose-no-word)
  (multiple-value-bind (xml words) (ways-filled *slide-word-ways*)
    (is equal '() (ways-not-told words (pptx-words-note xml)))))

(defun not-shown-line (note)
  "The line of NOTE that names the parts with words it does not show, or NIL."
  (cl-ppcre:scan-to-strings "(?m)(?<=^- Parts with words not shown here :: ).*$" note))

(define-test (foreign-words workbooks-name-the-parts-not-shown)
  (flet ((note (sheet &rest parts)
           (apply #'xlsx-test-note
                  "<sheets><sheet name='A' sheetId='1' ns5:id='rId1'/></sheets>"
                  (cons "xl/_rels/workbook.xml.rels"
                        (format nil "<Relationships ~a>~:{<Relationship Id='rId~a' Type='~a/~a' Target='~a'/>~}</Relationships>"
                                *ooxml-test-relations*
                                (loop for (id type target) in '((1 "worksheet" "worksheets/sheet1.xml") (2 "styles" "styles.xml")
                                                                (3 "externalLink" "externalLinks/externalLink1.xml"))
                                      collect (list id *ooxml-test-types* type target))))
                  (cons "xl/worksheets/sheet1.xml"
                        (format nil "<worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData><row><c><v>1</v></c></row></sheetData>~a</worksheet>"
                                sheet))
                  parts)))
    ;; what every program writes is nothing to tell of
    (is eq nil (not-shown-line (note "<dataValidations><dataValidation type='list'><formula1>$A$1:$A$3</formula1></dataValidation></dataValidations><hyperlinks><hyperlink ref='A1' location='b'/></hyperlinks>"
                                     '("xl/styles.xml" . "<styleSheet><numFmts><numFmt numFmtId='170' formatCode='0.00'/></numFmts></styleSheet>")
                                     '("xl/theme/theme1.xml" . "<?xml version='1.0'?><a:theme name='Office'><a:font typeface='Kea'/></a:theme>")
                                     '("xl/calcChain.xml" . "<calcChain><c r='A1'/></calcChain>"))))
    (is string= "xl/externalLinks/externalLink1.xml (2 values kept of another workbook, 1 sheet's name of another workbook), xl/pivotCache/pivotCacheDefinition1.xml, xl/styles.xml (1 number format with words), xl/tables/table1.xml, xl/worksheets/sheet1.xml (2 link tips, 1 validation prompt, 1 validation list, 1 format rule with words, 1 scenario, 1 protected range's name)"
        (not-shown-line
         (note "<hyperlinks><hyperlink ref='A1' tooltip='kea'/><hyperlink ref='A2' tooltip='kea'/><hyperlink ref='A3' tooltip=''/></hyperlinks><dataValidations><dataValidation prompt='kea'><formula1>\"kea,moa\"</formula1></dataValidation></dataValidations><conditionalFormatting><cfRule text='kea'/></conditionalFormatting><scenarios><scenario name='kea'/></scenarios><protectedRanges><protectedRange name='kea'/></protectedRanges>"
                           '("xl/styles.xml" . "<styleSheet><numFmts><numFmt numFmtId='170' formatCode=';;;&quot;kea&quot;'/></numFmts></styleSheet>")
                           '("xl/externalLinks/externalLink1.xml" . "<externalLink xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><externalBook><sheetDataSet><sheetData><row><cell r='A1'><v>kea</v></cell><cell r='A2'><v>7</v></cell></row></sheetData></sheetDataSet><sheetNames><sheetName val='moa'/></sheetNames></externalBook></externalLink>")
                           '("xl/pivotCache/pivotCacheDefinition1.xml" . "<pivotCacheDefinition><cacheFields><cacheField><sharedItems><s v='kea'/></sharedItems></cacheField></cacheFields></pivotCacheDefinition>")
                           '("xl/tables/table1.xml" . "<table displayName='Kea'/>"))))))

(define-test (foreign-words workbooks-list-the-strings-no-cell-uses)
  ;; what a cell held may be left among the shared strings: told, and once, but for what another cell shows
  (flet ((note (&key (sheet "<c t='s'><v>1</v></c>") (strings '("kea" "moa" "kea" "" "weka" "moa" "* [[forged][x]]")))
           (xlsx-test-note
            "<sheets><sheet name='A' sheetId='1' ns5:id='rId1'/></sheets>"
            (cons "xl/_rels/workbook.xml.rels"
                  (format nil "<Relationships ~a>~:{<Relationship Id='rId~a' Type='~a/~a' Target='~a'/>~}</Relationships>"
                          *ooxml-test-relations*
                          (loop for (id type target) in '((1 "worksheet" "worksheets/sheet1.xml")
                                                          (2 "sharedStrings" "sharedStrings.xml"))
                                collect (list id *ooxml-test-types* type target))))
            (cons "xl/worksheets/sheet1.xml" (format nil "<worksheet><sheetData><row>~a</row></sheetData></worksheet>" sheet))
            (cons "xl/sharedStrings.xml" (format nil "<sst>~{<si><t>~a</t></si>~}</sst>" strings)))))
    (let ((note (note)))
      (note-holds note "- Strings no cell uses :: 3 (listed at the end)" (format nil "- kea~%- weka~%"))
      (is = 1 (cl-ppcre:count-matches "(?m)^- kea$" note))
      (is = 1 (cl-ppcre:count-matches "forged" note))
      (is equal '() (marks-made note '()) "~a" note)
      (false (search "not whole" note)))
    ;; a cell no reader takes uses none, one in no row or in another element; of two at one place both are shown
    (dolist (sheet '("<x><c t='s'><v>0</v></c></x>" "</row><c t='s'><v>0</v></c><row>"))
      (note-holds (note :sheet sheet) (format nil "- kea~%- moa~%")))
    (let ((note (note :sheet "<c r='A1' t='s'><v>0</v></c><c r='A1' t='s'><v>4</v></c>")))
      (note-holds note "kea / weka")
      (false (search "- weka" note)))
    ;; every string used, cells past the limit among them
    (let ((all (format nil "~{<c t='s'><v>~d</v></c>~}" '(0 1 4 6))))
      (false (search "no cell uses" (note :sheet all)))
      (let ((tuatara.defaults::*sheet-most-cells* 1)) (false (search "no cell uses" (note :sheet all)))))
    (note-holds (note :sheet "<c t='s'><v>1</v></row>") "A sheet of it is not whole, and may use them.")
    (let ((tuatara.defaults::*office-most-listed* 2))
      (note-holds (note) "- And 1 more (*office-most-listed*)"))))

(define-test (foreign-words parts-read-for-something-else-hide-no-text)
  ;; a part the reader takes names or looks from alone, or not at all, is named when it holds text
  (flet ((line (type name xml)
           (or (not-shown-line
                (xlsx-test-note
                 "<sheets><sheet name='A' sheetId='1' ns5:id='rId1'/></sheets>"
                 (cons "xl/_rels/workbook.xml.rels"
                       (format nil "<Relationships ~a>~:{<Relationship Id='rId~a' Type='~a/~a' Target='~a'/>~}</Relationships>"
                               *ooxml-test-relations*
                               (loop for (id type target) in `((1 "worksheet" "worksheets/sheet1.xml") (2 ,type ,name))
                                     collect (list id *ooxml-test-types* type target))))
                 (cons "xl/worksheets/sheet1.xml" "<worksheet><sheetData><row><c><v>1</v></c></row></sheetData></worksheet>")
                 (cons (format nil "xl/~a" name) xml)))
               "")))
    (loop for (type name xml told) in '(("connections" "connections.xml" "<a><t>KEA</t></a>" "xl/connections.xml")
                                        ("connections" "connections.xml" "<connections><t>KEA</t></connections>" "xl/connections.xml (1 other piece of text)")
                                        ("connections" "connections.xml" "<worksheet><sheetData><row><c><v>KEA</v></c></row></sheetData></worksheet>" "xl/connections.xml")
                                        ("connections" "connections.xml" "<connections><connection name='c'/></connections>" "")
                                        ("styles" "styles.xml" "<styleSheet><fonts>KEA</fonts></styleSheet>" "xl/styles.xml (1 other piece of text)")
                                        ("theme" "theme/theme1.xml" "<a:theme name='Office'><a:x>KEA</a:x></a:theme>" "xl/theme/theme1.xml")
                                        ("theme" "theme/theme1.xml" "<!-- c --><a:theme name='Office'><![CDATA[KEA]]></a:theme>" "xl/theme/theme1.xml")
                                        ("theme" "theme/theme1.xml" "<?xml version='1.0'?><!-- c --><a:theme name='Office'> </a:theme>" "")
                                        ("chartStyle" "charts/style1.xml" "<cs:chartStyle id='1'><cs:lineWidthScale>3</cs:lineWidthScale></cs:chartStyle>" "")
                                        ("x" "drawings/a.xml" "<xml><x:Anchor>1, 2</x:Anchor><x:Locked>True</x:Locked></xml>" "")
                                        ("x" "drawings/a.xml" "<xml><v:textbox>KEA</v:textbox></xml>" "xl/drawings/a.xml")
                                        ("chartsheet" "chartsheets/sheet1.xml" "<chartsheet><t>KEA</t></chartsheet>" "xl/chartsheets/sheet1.xml"))
          do (is string= told (line type name xml) "~a" xml))))

(define-test (foreign-words presentations-name-the-parts-not-shown)
  (let ((slides '("<p:sp><p:nvSpPr><p:cNvPr id='1' name='n'><a:hlinkClick tooltip='kea'/></p:cNvPr></p:nvSpPr></p:sp><mc:AlternateContent><mc:Choice><p:sp><p:txBody><a:p><a:r><a:t>kea one</a:t></a:r></a:p></p:txBody></p:sp></mc:Choice><mc:Fallback><p:sp><p:txBody><a:p><a:r><a:t>kea two</a:t></a:r></a:p></p:txBody></p:sp></mc:Fallback></mc:AlternateContent>"
                  "<mc:AlternateContent><mc:Choice><p:sp><p:txBody><a:p><a:r><a:t>kea one</a:t></a:r></a:p></p:txBody></p:sp></mc:Choice><mc:Fallback><p:sp><p:txBody><a:p><a:r><a:t>kea </a:t></a:r><a:r><a:t>one</a:t></a:r></a:p></p:txBody></p:sp></mc:Fallback></mc:AlternateContent>"))
        (layout "<p:sldLayout><p:cSld><a:t>Click to edit</a:t></p:cSld></p:sldLayout>"))
    (is eq nil (not-shown-line (pptx-words-note (rest slides))))
    (is string= "ppt/slideLayouts/ (4 parts), ppt/slideMasters/slideMaster1.xml, ppt/slides/slide1.xml (1 link tip, 1 drawing with other words for older programs)"
        (not-shown-line (pptx-words-note slides
                                         (append (loop for n from 1 to 4
                                                       collect (cons (format nil "ppt/slideLayouts/slideLayout~d.xml" n) layout))
                                                 (list (cons "ppt/slideMasters/slideMaster1.xml" layout)
                                                       (cons "ppt/presProps.xml" "<p:presentationPr><p:showPr useTimings='1'/></p:presentationPr>"))))))))

(define-test (foreign-words opendocument-files-name-the-parts-not-shown)
  (is string= "content.xml (2 form controls, 1 choice of a form, 1 field of its own, 2 index marks, 1 link's title or name)"
      (not-shown-line
       (odf-test-note "text" "<office:forms><form:form form:name='f'><form:button form:label='kea'/><form:text form:name='t' form:current-value='kea'/><form:listbox><form:option form:label='kea'/></form:listbox></form:form></office:forms><text:user-field-decls><text:user-field-decl text:name='u' office:value-type='string' office:string-value='kea'/></text:user-field-decls><text:p>a<text:alphabetical-index-mark text:string-value='kea'/><text:toc-mark text:string-value='kea'/><text:a xlink:href='#b' office:title='kea'>b</text:a></text:p>")))
  (is eq nil (not-shown-line (odf-test-note "text" "<text:p>a<text:bookmark text:name='b'/></text:p>")))
  (is string= "content.xml (1 validation list, 1 validation prompt, 1 cell whose value is not what it shows)"
      (not-shown-line
       (odf-test-note "spreadsheet" "<table:content-validations><table:content-validation table:name='v' table:condition='of:cell-content-is-in-list(&quot;kea&quot;)'><table:help-message table:title='kea'><text:p>moa</text:p></table:help-message></table:content-validation></table:content-validations><table:table table:name='A'><table:table-row><table:table-cell office:value-type='string' office:string-value='moa'><text:p>kea</text:p></table:table-cell></table:table-row></table:table>")))
  (true (search "styles.xml (1 master with words)"
                (odf-test-note "presentation" "<draw:page draw:name='page1'/>"
                               :styles "<office:master-styles><style:master-page style:name='Standard'><draw:frame><draw:text-box><text:p>kea</text:p></draw:text-box></draw:frame></style:master-page></office:master-styles>"))))

(define-test (foreign-words a-cell-that-shows-its-value-otherwise-is-no-other-value)
  ;; how a number is written makes no difference; another number, or words in its place, does
  (loop for (type value shown another-p) in '(("float" "1234.5" "1 234,50" nil) ("float" "1234.5" "1235" nil) ("float" "999.6" "1000" nil)
                                              ("percentage" "0.255" "25.5 %" nil) ("currency" "-12" "(12.00 kr)" nil)
                                              ("float" "0.001" "0.00" nil) ("float" "0" "-" nil) ("float" "1.5" "1 1/2" nil)
                                              ("float" "123456" "1.23E+05" nil) ("float" "12" "12 m2" nil) ("float" "1200" "1.2" nil)
                                              ("float" "1234.5" "1 334,50" t) ("float" "7" "0" t) ("float" "7" "kea" t)
                                              ;; a / or a : excuses only a fraction or a time of the same value
                                              ("float" "123456" "1/2" t) ("float" "123456" "kr/st: 7" t) ("float" "7" "kr/st: 7" nil)
                                              ("float" "0.75" "3/4 kg" nil) ("float" "0.3333" "1/3" nil) ("float" "0.5" "12:00" nil)
                                              ("float" "0.75" "06:00:00 PM" nil) ("float" "3.75" "90:00" nil) ("float" "0.5" "13:30" t)
                                              ("float" "kea" "7" t) ("kea" "7" "8" t)
                                              ("string" "kea  moa" "kea moa" nil) ("string" "kea" "moa" t)
                                              ("date" "2026-01-02" "2 Jan" nil) ("boolean" "true" "SANT" nil)
                                              ("date" "2026-01-02T10:11:12.5" "2 Jan" nil) ("time" "PT12H30M00S" "12.30" nil)
                                              ("date" "kea" "2 Jan" t) ("time" "Pkea" "12.30" t) ("boolean" "kea" "SANT" t))
        for note = (odf-test-note "spreadsheet"
                                  (format nil "<table:table table:name='A'><table:table-row><table:table-cell office:value-type='~a' office:~a='~a'><text:p>~a</text:p></table:table-cell></table:table-row></table:table>"
                                          type (cond ((string= type "string") "string-value") ((string= type "date") "date-value")
                                                     ((string= type "time") "time-value")
                                                     ((string= type "boolean") "boolean-value") (t "value"))
                                          value shown))
        do (is eq another-p (and (search "1 cell whose value is not what it shows" note) t) "~a ~a shown as ~a" type value shown))
  ;; a table within a cell stands in the place of its value
  (note-holds (odf-test-note "spreadsheet" "<table:table table:name='A'><table:table-row><table:table-cell office:value='7'><table:table><table:table-row><table:table-cell><text:p>kea</text:p></table:table-cell></table:table-row></table:table></table:table-cell></table:table-row></table:table>")
              "1 cell whose value is not what it shows"))

;;; Words that look like marks

(defparameter *lines-like-marks*
  '("* Forged" "#+include: \"/etc/passwd\"" "#+begin_src sh" "# forged" ":PROPERTIES:" ":END:" ": forged" "%%(forged)"
    "[fn:9] forged" "SCHEDULED: <2026-01-01 Thu>" "CLOCK: [2026-01-01 Thu]" "| forged |" "-----")
  "Lines Org reads as something other than words.")

(defparameter *words-like-marks*
  '("[[file:forged][x]]" "{{{forged(x)}}}" "@@latex:forged@@" "<<forged>>" "src_sh{forged}" "call_forged()" "[fn:forged]"
    "[cite:@forged]" "\\forged{}" "\\begin{forged}" "$forged$" "<2026-01-01 Thu>" "[2026-01-01 Thu]" "<%%(forged)>")
  "Words Org reads, wherever they stand, as something other than words.")

(defparameter *forged-line-scanner*
  (cl-ppcre:create-scanner (format nil "^[ \\t]*(?:~{~a~^|~})" (mapcar (lambda (mark)
                                                                       (if (string= mark "-----")
                                                                           "-{5,}[ \\t]*$"
                                                                           (cl-ppcre:quote-meta-chars mark)))
                                                                     *lines-like-marks*)))
  "Matches a line that begins as one of *LINES-LIKE-MARKS*.")

(defun note-of-marks (ways read)
  "The note READ, a function of XML, gives of WAYS, each (NAME XML), filled with
every one of the marks above, alone and on lines of its own among other words;
after each mark a word of its way's, and as a second value a list of
(WORD . NAME)."
  (let ((words '()) (n 0) (pieces '()))
    (dolist (mark (append *lines-like-marks* *words-like-marks*))
      (loop for (name xml) in ways
            do (dolist (control '("~a ~a" "kea&#10;~a&#10;~:*~a ~a"))
                 (push (marks-filled xml (lambda ()
                                           (let ((word (format nil "kea~dx" (incf n))))
                                             (push (cons word name) words)
                                             (format nil control (tuatara.text:xml-escape mark) word))))
                       pieces))))
    (values (funcall read (nreverse pieces)) words)))

(defun mark-in-words (line)
  "The mark of *WORDS-LIKE-MARKS* that LINE holds, or NIL; src_ and call_ only where they begin a word."
  (find-if (lambda (mark)
             (if (alpha-char-p (char mark 0))
                 (cl-ppcre:scan (concatenate 'string "\\b" (cl-ppcre:quote-meta-chars mark)) line)
                 (search mark line)))
           *words-like-marks*))

(defun marks-made (note words)
  "The marks in NOTE that the words of a file made, each with the way of WORDS
\(NOTE-OF-MARKS) that made it. The address of a link is no place for a mark: Org
reads none there."
  (let ((names (make-hash-table :test 'equal)) (made '()))
    (loop for (word . name) in words do (setf (gethash word names) name))
    (dolist (line (uiop:split-string note :separator '(#\Newline)))
      (let ((plain (cl-ppcre:regex-replace-all "\\[\\[https?:[^\\]]*\\]\\[?" line "")))
        (when (or (cl-ppcre:scan *forged-line-scanner* line)
                  (mark-in-words plain))
          (let ((word (cl-ppcre:scan-to-strings "kea\\d+x" line)))
            (pushnew (list (gethash word names)
                           (or (mark-in-words plain)
                               (subseq line 0 (min 60 (length line)))))
                     made
                     :test #'equal :key #'first)))))
    made))

(defun forged-kinds (note)
  "The kinds of element in NOTE, parsed as Org, that no reader of a file made elsewhere writes."
  (let ((kinds '()))
    (tuatara.defaults::org-find-in-tree
     (tuatara.defaults::org-parse note)
     (lambda (node) (pushnew (symbol-name (tuatara.defaults::org-node-type node)) kinds :test #'string=) nil))
    (intersection kinds '("EXPORT-SNIPPET" "LATEX-FRAGMENT" "LATEX-ENVIRONMENT" "MACRO" "INLINE-SRC-BLOCK"
                          "INLINE-BABEL-CALL" "BABEL-CALL" "CITATION" "TARGET" "RADIO-TARGET" "DRAWER" "PROPERTY-DRAWER"
                          "SRC-BLOCK" "TIMESTAMP" "COMMENT" "FIXED-WIDTH" "DIARY-SEXP" "CLOCK" "PLANNING" "HORIZONTAL-RULE")
                  :test #'string=)))

(defun check-no-mark (what ways read)
  "Check that WAYS, filled with marks, make none in the note READ gives of them, WHAT saying where they stand."
  (multiple-value-bind (note words) (note-of-marks ways read)
    (is equal '() (marks-made note words) "~a" what)
    (is equal '() (forged-kinds note) "~a" what)))

(define-test (foreign-words word-documents-forge-no-mark)
  (dolist (place *docx-word-places*)
    (check-no-mark (first place) *docx-word-ways* (lambda (xml) (docx-words-note place (format nil "~{~a~}" xml)))))
  ;; a chart's and a diagram's words, and where a piece of another document is
  (dolist (mark (append *lines-like-marks* *words-like-marks*))
    (let* ((words (tuatara.text:xml-escape (format nil "kea~%~a~%~:*~a" mark)))
           (note (docx-words-note (first *docx-word-places*)
                                  (format nil "~{~a~}<w:altChunk r:id='rIdMark'/>"
                                          (loop for name in '("a chart's words" "a diagram's words")
                                                collect (second (assoc name *docx-word-ways* :test #'string=))))
                                  :extra words
                                  :relations (format nil "<Relationship Id='rIdMark' Type='~a/aFChunk' Target='~a'/>"
                                                     *ooxml-test-types* (cl-ppcre:regex-replace-all "\\n" words "&#10;")))))
      (is equal '() (marks-made note '()) "~a" mark)
      (is equal '() (forged-kinds note) "~a" mark)
      (is = 3 (count-line-matches "(?=\\[(?:chart|diagram|a chunk).*kea)" note) "~a" note))))

(define-test (foreign-words marks-cut-in-two-by-runs-stay-words)
  ;; a program writes a paragraph in runs cut anywhere: the end of one and the beginning of the next make no mark
  (dolist (mark (append *words-like-marks* '("[[[file:forged][x]]" "{{{{forged(x)}}}}")))
    (loop for at from 1 below (length mark)
          for pieces = (mapcar #'tuatara.text:xml-escape (list (subseq mark 0 at) (subseq mark at)))
          do (loop for (what docx odt) in '(("next to each other" "~a" "~a")
                                            ("in another look" "<w:rPr><w:b/></w:rPr>~a" "<text:span>~a</text:span>")
                                            ("after a bookmark" "~a" "<text:bookmark text:name='b'/>~a"))
                   for word = (format nil "<w:r><w:t>~a</w:t></w:r>~a<w:r>~a</w:r>" (first pieces)
                                      (if (search "bookmark" what) "<w:bookmarkStart w:id='1' w:name='b'/>" "")
                                      (format nil docx (format nil "<w:t>~a</w:t>" (second pieces))))
                   do (loop for (kind note)
                              in (list (list "Word" (docx-words-note (first *docx-word-places*)
                                                                     (format nil "<w:p>~a</w:p>" word)))
                                       (list "Word, a link's words"
                                             (docx-words-note (first *docx-word-places*)
                                                              (format nil "<w:p><w:hyperlink w:anchor='b'>~a</w:hyperlink></w:p>"
                                                                      word)))
                                       (list "OpenDocument"
                                             (odf-test-note "text" (format nil "<text:p>~a~?</text:p>" (first pieces)
                                                                           odt (rest pieces)))))
                            do (is equal '() (marks-made note '()) "~a ~a, ~s" kind what pieces)
                               (is equal '() (forged-kinds note) "~a ~a, ~s" kind what pieces)))))
  ;; the words of a link lose their brackets, and what stood around one makes no mark
  (dolist (words '("{[{[{forged}}}" "<[<forged>>" "@[@latex:forged@@" "src[_sh{forged}" "call]_forged()"))
    (is equal '() (marks-made (tuatara.defaults::org-safe-link "https://example.org" words) '()) "~a" words)))

(define-test (foreign-words opendocument-texts-forge-no-mark)
  (dolist (place *odt-word-places*)
    (check-no-mark (first place) *odt-word-ways* (lambda (xml) (apply #'odt-words-note place xml)))))

(define-test (foreign-words sheets-and-slides-forge-no-mark)
  (check-no-mark "OpenDocument cells" *ods-word-ways*
                 (lambda (xml)
                   (odf-test-note "spreadsheet"
                                  (format nil "<table:table table:name='A'>~{<table:table-row>~a</table:table-row>~}</table:table>" xml))))
  (check-no-mark "OpenDocument slides" *odp-word-ways*
                 (lambda (xml) (odf-test-note "presentation" (format nil "~{<draw:page>~a</draw:page>~}" xml))))
  (check-no-mark "Excel cells" *xlsx-word-ways*
                 (lambda (xml) (xlsx-words-note (format nil "~{<row>~a</row>~}" xml))))
  (check-no-mark "PowerPoint slides" *slide-word-ways* #'pptx-words-note))

(define-test (foreign-words notes-pages-of-slides-lose-no-word)
  ;; a notes page's own shapes too, not only the text of its notes
  (let* ((p "xmlns:p='http://schemas.openxmlformats.org/presentationml/2006/main' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main'")
         (note (tuatara.defaults::pptx-read-note
                "test.pptx"
                :octets (ooxml-test-octets
                         "ppt/presentation.xml"
                         (cons "ppt/presentation.xml" (format nil "<p:presentation ~a/>" p))
                         (cons "ppt/slides/slide1.xml" (format nil "<p:sld ~a/>" p))
                         (cons "ppt/slides/_rels/slide1.xml.rels"
                               (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/notesSlide' Target='../notesSlides/notesSlide1.xml'/></Relationships>"
                                       *ooxml-test-relations* *ooxml-test-types*))
                         (cons "ppt/notesSlides/notesSlide1.xml"
                               (format nil "<p:notes ~a><p:cSld><p:spTree>~{<p:sp><p:nvSpPr><p:nvPr>~a</p:nvPr></p:nvSpPr><p:txBody><a:p><a:r><a:t>~a</a:t></a:r></a:p></p:txBody></p:sp>~}</p:spTree></p:cSld></p:notes>"
                                       p '("<p:ph type='body'/>" "kea1x" "" "kea2x" "<p:ph type='ftr'/>" "kea3x"
                                           "<p:ph type='sldNum'/>" "kea4x")))))))
    (note-holds note "- kea1x" "- kea2x" "- kea3x")
    (false (search "kea4x" note))))

;;; Files whose parts are not whole

(define-test (foreign-words parts-not-whole-are-said)
  ;; what follows a tag cut short, a stray end or a quote never closed may be lost: the note says so
  (loop for (what broken) in '(("cut in a tag" "<w:p><w:r><w:t>one</w:t></w:r></w:p><w:p")
                               ("cut in the text" "<w:p><w:r><w:t>one")
                               ("a quote never closed" "<w:p><w:r><w:t>one</w:t></w:r></w:p><w:p w:x=\"><w:r><w:t>two</w:t></w:r></w:p>")
                               ("another end" "<w:p><w:r><w:t>one</w:r></w:t></w:p><w:p><w:r><w:t>two</w:t></w:r></w:p>")
                               ("a comment with no end" "<w:p><w:r><w:t>one</w:t></w:r></w:p><!-- <w:p><w:r><w:t>two</w:t></w:r></w:p>"))
        do (let ((note (docx-test-note (cons "word/document.xml"
                                             (format nil "<w:document ~a><w:body>~a" *docx-words-namespaces* broken)))))
             (note-holds note "* Damaged" "- word/document.xml :: " "one")
             (true (search "* Damaged" note) "~a" what)))
  (false (search "* Damaged" (docx-words-note (first *docx-word-places*) "<w:p/>")))
  ;; of every kind of file, and of a part beside the main one
  (note-holds (xlsx-words-note "<row><c><v>1</v></c>") "- xl/worksheets/sheet1.xml :: ")
  (note-holds (odf-test-note "text" "<text:p>one</text:p><text:p>two") "- content.xml :: ")
  (note-holds (pptx-words-note '("<p:sp>")) "- ppt/slides/slide1.xml :: ")
  (note-holds (docx-words-note '("a header" "word/header1.xml" "~a") "<w:p>") "- word/header1.xml :: "))

;;; LaTeX documents

(defparameter *latex-word-ways*
  '(("text and comments" "MARK % left out~MARK~~MARK")
    ("headings" "\\section{MARK}~\\subsection*{MARK}~\\paragraph[short]{MARK} MARK")
    ("looks" "\\textbf{MARK} \\emph{MARK} \\textit{MARK \\texttt{MARK}} {\\bfseries MARK} \\underline{MARK} \\sout{MARK}")
    ("a command not known" "\\keacommand{MARK} \\keacommand[a]{MARK} \\keacommand MARK")
    ("lists" "\\begin{itemize}~\\item MARK~\\item[MARK] MARK~\\begin{enumerate}\\item MARK\\end{enumerate}~\\end{itemize}~\\begin{description}\\item[MARK] MARK\\end{description}")
    ("a table" "\\begin{tabular}{ll}~MARK & MARK \\\\ \\hline~\\multicolumn{2}{l}{MARK} \\\\~MARK & \\textbf{MARK}~\\end{tabular}")
    ("a figure" "\\begin{figure}[h]~\\centering~\\caption{MARK}~MARK~\\end{figure}")
    ("quotes and an abstract" "\\begin{quote}~MARK~\\end{quote}~\\begin{abstract}~MARK~\\end{abstract}")
    ("words as they are" "\\begin{verbatim}~MARK~\\end{verbatim}~\\verb|MARK| \\begin{lstlisting}[language=C]~MARK~\\end{lstlisting}")
    ("formulas" "$MARK$ \\(MARK\\) \\[MARK\\] \\begin{equation}MARK\\end{equation} $$MARK$$")
    ("formulas that are none to Org" "a $ MARK $ b $MARK$c \\( MARK \\) $$ MARK $$ \\[ MARK \\]")
    ("links and notes" "\\href{https://example.org/MARK}{MARK} \\url{https://example.org/MARK} a\\footnote{MARK \\emph{MARK}}")
    ("an environment not known" "\\begin{keabox}~MARK~\\end{keabox}")
    ("an environment never ended" "\\begin{center} MARK")
    ("a list of a command's own items" "\\begin{itemize}\\keaitem{MARK}\\end{itemize}~\\begin{enumerate} MARK \\item MARK\\end{enumerate}")
    ("words above, below and quoted" "a\\textsuperscript{MARK} a\\textsubscript{MARK} \\enquote{MARK \\enquote{MARK}}")
    ("words beside marked ones" "\\textbf{MARK }MARK \\'{\\emph{MARK}} \\~{}MARK \\^{}MARK \\verb|MARK")
    ("coloured words" "\\textcolor{red}{MARK} \\colorbox{red}{MARK}")
    ("a group never closed" "\\textbf{MARK MARK"))
  "The ways a LaTeX document can hold words, each (NAME LATEX), ~ a line's end.")

(defun latex-ways (ways)
  "WAYS, each (NAME LATEX), their ~ a line's end each."
  (loop for (name latex) in ways collect (list name (substitute #\Newline #\~ latex))))

(define-test (foreign-words latex-documents-lose-no-word)
  (multiple-value-bind (latex words) (ways-filled (latex-ways *latex-word-ways*))
    (loop for (name) in *latex-word-ways*
          for one in latex
          do (is equal '() (ways-not-told (remove name words :key #'cdr :test-not #'equal) (latex-note-of one)) "~a" name))))

(defun latex-import-says (body)
  "What an import says of a LaTeX document whose text is BODY, a list of sentences, and its note, as two values."
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "a.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\section{Kea}~%~a~%\\end{document}~%" body) source)
      (multiple-value-bind (note says)
          (tuatara.defaults::latex-import source "a" :tex (namestring (merge-pathnames "t/a.tex" dir)))
        (values says (namestring note))))))

(define-test (foreign-words latex-words-left-out-are-said)
  ;; what the note has not is named and counted: comments, commands with their words, what stands in brackets
  (flet ((says (body) (remove "left out of the note" (latex-import-says body)
                              :test-not (lambda (words said) (search words said)))))
    (is equal '("commands left out of the note with their words: keapair (2), setlength (1)"
                "1 command of looks and places left out of the note")
        (says "\\keapair{one}{two} \\keapair{three}{four} \\setlength{\\parindent}{0pt} \\noindent moa"))
    (is equal '("2 comments left out of the note")
        (says (format nil "kea % one~%\\begin{verbatim}~%a % shown~%\\end{verbatim}~%100\\% of it %%%~%weka% two~%")))
    (is equal '("what stands in square brackets after these left out of the note: keacommand (1), section (1)")
        (says "\\section[Short]{Long} \\keacommand[moa]{kea} \\keacommand[2]{kea}"))
    (is equal '() (says "\\textbf{kea} moa"))))

(define-test (foreign-words latex-words-between-columns-are-said)
  ;; what a table sets between its columns is counted when it shows something, looks alone are not
  (flet ((says (columns) (rest (latex-import-says (format nil "\\begin{tabular}{~a}a & b\\end{tabular}" columns)))))
    (dolist (columns '("l@{ : }r" "l@{.}r" ">{No.~}lr" "l<{ kr}r" "l!{\\textbf{kea}}r" "l@{\\,\\%}r" "l@{\\textendash}r"
                       "*{2}{l@{ kea}}" "l@{\\hspace{1cm}kea}r" "l @ {kea}r" "lD{.}{kea}{2}" "D {.} {,} {2}l"))
      (is equal '("what these set between the columns left out of the note: tabular (1)") (says columns) "~a" columns))
    (is equal '("what these set between the columns left out of the note: tabular (2)") (says "@{a}l@{b}r@{}"))
    (dolist (columns '("@{}lr@{}" "l@{\\hspace{1cm}}r" ">{\\raggedright\\arraybackslash}p{3cm}r" "l@{\\extracolsep{\\fill}}r"
                       ">{\\hsize=.5\\hsize}lr" "l!{\\vrule width 1pt}r" ">{\\columncolor{red}}lr" "l@{\\hskip 1em}r"
                       ">{\\centering\\let\\newline\\\\\\arraybackslash\\hspace{0pt}}lr" "l@" "l@{ ~ }r"
                       "lD{.}{}{2}" "lDr" "lD{.}"))
      (is equal '() (says columns) "~a" columns)))
  (is equal '("what these set between the columns left out of the note: multicolumn (1), tabularx (1)")
      (rest (latex-import-says "\\begin{tabularx}{9cm}{l@{ kea }r}a & \\multicolumn{1}{l@{ moa}}{b}\\end{tabularx}"))))

(define-test (foreign-words latex-gaps-keep-words-apart)
  ;; a command of space parts the words it stands between, one of no width or less does not
  (loop for (latex note) in '(("Kea\\hfill{}Moa" "Kea Moa") ("Kea\\hfill Moa" "Kea Moa") ("Kea \\hfill{} Moa" "Kea  Moa")
                              ("Kea\\hspace{1cm}Moa" "Kea Moa") ("Kea\\hspace*{.5em}Moa" "Kea Moa")
                              ("Kea\\hspace{0pt}Moa" "KeaMoa") ("Kea\\hspace{-1em}Moa" "KeaMoa")
                              ("Kea\\hspace{0.5em}Moa" "Kea Moa") ("Kea\\hspace{1cm}" "Kea")
                              ("Kea\\hskip1em{}Moa" "Kea Moa") ("Kea\\dotfill{}5" "Kea 5") ("Kea\\hrulefill{}Moa" "Kea Moa"))
        do (is string= note (latex-note-of latex) "~a" latex)))

(define-test (foreign-words latex-tab-stops-are-no-accents)
  ;; in a tabbing environment \\= and its like go to a tab stop, and an accent is written \\a=
  (flet ((note (inside) (cl-ppcre:regex-replace-all "\\s+" (latex-note-of (format nil "\\begin{tabbing}~a\\end{tabbing}" inside)) " ")))
    (loop for (latex note) in '(("Kea\\=one\\=two" "Kea one two") ("Kea\\>one" "Kea one") ("Kea\\'one\\`end" "Kea one end")
                                ("\\+Kea\\<\\-one" "Keaone") ("K\\a'ea \\a={o}\\a`{\\i}" "Kéa ōì"))
          do (is string= note (string-trim " " (note latex)) "~a" latex))
    (is equal '() (rest (latex-import-says "\\begin{tabbing}Kea\\=one\\end{tabbing}"))))
  (is string= "ōne" (latex-note-of "\\=one")))

(define-test (foreign-words latex-characters-come-out-of-their-commands)
  ;; each command that writes a letter, ended by a blank, by an empty group and by a line's end
  (loop for (name . letter) in tuatara.defaults::*latex-letter-commands*
        do (dolist (ending '(" " "{}" "{} " "~"))
             (is string= (format nil "Ma~a~:[~; ~]nn" letter (string= ending "{} "))
                 (latex-note-of (substitute #\Newline #\~ (format nil "Ma\\~a~ann" name ending)))
                 "\\~a~a" name ending)))
  (loop for (latex note) in '(("Gro\\ss{}mann, Stra\\ss e" "Großmann, Straße") ("S\\o ren \\AE rial" "Søren Ærial")
                              ("a \\textbackslash{} b \\textbackslash" "a \\​ b \\​")
                              ("a \\textendash{} b\\textemdash c" "a – b—c") ("a\\textbar{}\\textless{}\\textgreater" "a|<>")
                              ("\\EUR{5} \\euro 5 \\texteuro{}5" "€5 €5 €5") ("\\S 4 \\P{} 5 \\S*" "§4 ¶ 5 §*")
                              ("a\\textasciitilde{}b \\~{}c \\^{}d" "a~b ~c ^d") ("\\textquotesingle\\textquotesingle" "''")
                              ("a\\quad b\\qquad{}c" "a b c") ("shelf\\/ful, NASA\\@. x\\!y" "shelfful, NASA. xy")
                              ("-\\/- a\\ b" "-- a b") ("one\\ldots{} two\\dots" "one… two…")
                              ("\\dag \\ddag{} \\copyright 2026 10\\textdegree C" "†‡ ©2026 10°C")
                              ("\\rightarrow{} \\alpha" "→ α") ("a\\ss

b" "aß

b"))
        do (is string= note (latex-note-of latex) "~a" latex))
  ;; one that is not known is told in both forms
  (dolist (form '("\\keaname{}" "\\keaname " "\\keaname{ }" "\\keaname\\ "))
    (is equal '("commands left out of the note with their words: keaname (1)")
        (rest (latex-import-says (format nil "We at ~a agree." form))) "~a" form))
  (is equal '() (rest (latex-import-says "Gro\\ss{}mann \\ss \\S{} \\textbackslash{} \\mbox{} \\~{}"))))

(define-test (foreign-words latex-accents)
  (loop for (latex note) in '(("\\k{a}\\k e \\d{u} \\b{o} \\t{oo} \\h{a}" "ąę ụ o̱ o͡o ả")
                              ("\\'{\\i} \\'\\i \\\"{\\i} \\v{\\j} \\u\\i" "í íï ǰ ĭ") ("\\'{\\ae} \\'{\\^e} \\'{\\^{e}}" "ǽ ế ế")
                              ("\\'{ab} \\H{o}s \\.I \\r a" "áb ős İ å") ("\\c{c}\\c c\\v{s}" "ççš")
                              ("\\'{\\emph{ab}}" "/ab/"))
        do (is string= note (latex-note-of latex) "~a" latex))
  (is equal '("commands left out of the note with their words: ' (1)") (rest (latex-import-says "\\'{\\emph{ab}}")))
  ;; accents over accents without end, and groups never closed, are read to their end
  (dolist (piece '("\\'" "\\'{" "\\c " "\\'{\\"))
    (true (stringp (latex-note-of (apply #'concatenate 'string (make-list 3000 :initial-element piece)))))))

(define-test (foreign-words latex-long-lines-and-options-take-time-in-step)
  ;; a line of many \verb, and the options of a list as long as the file, are read in time that grows with their length,
  ;; not with its square, and a stop of the job is looked for meanwhile
  (flet ((many (text n) (with-output-to-string (out) (loop repeat n do (write-string text out))))
         (in-step (what work size)
           (multiple-value-bind (in-step-p seconds) (time-in-step-p work size) (true in-step-p "~a: ~a" what seconds))))
    (dolist (piece '("\\verb|a| " "\\verb"))
      (in-step piece
               (lambda (n) (let ((text (many piece n))) (lambda () (tuatara.defaults::latex-document-end text 0))))
               20000))
    (dolist (option (list "a" "1" " " "a " "nosep "))
      (in-step (format nil "[~a...,b=]" option)
               (lambda (n)
                 (let ((option (format nil "~a,b=" (many option n))))
                   (lambda () (cl-ppcre:scan tuatara.defaults::*latex-list-label* option))))
               4000)))
  (let ((text (format nil "~{~a~}" (make-list 100 :initial-element "\\verb|a| "))))
    (true (<= 100 (nth-value 1 (counting-calls (tuatara.runtime:job-check-stop)
                                 (tuatara.defaults::latex-document-end text 0))))))
  (is equal '(nil t t t nil nil nil t t)
      (mapcar (lambda (option) (and (cl-ppcre:scan tuatara.defaults::*latex-list-label* option) t))
              '("nosep" "Step 1:" "label=(a)" "(a)" "leftmargin=2cm" " resume " "1." "a,b" "nosep, before=Kea")))
  (is equal '(t t t t nil nil nil)
      (mapcar (lambda (option) (and (cl-ppcre:scan tuatara.defaults::*latex-list-label* option) t))
              '("Step, start=2" "(a), nosep" "leftmargin=2cm, first=Kea" "ref=Kea" "1., leftmargin=2cm"
                "nosep, left=0pt" "=, a")))
  (is equal '(6 nil 22 15)
      (mapcar (lambda (text) (tuatara.defaults::latex-document-end (substitute #\Newline #\~ text) 0))
              '("Kea ~~\\end{document}" "Kea" "\\verb|\\end{document}| \\end{document}" "\\verb|a~\\verb*~\\end{document}"))))

(define-test (foreign-words latex-words-in-a-later-group)
  ;; commands whose words stand after a place, a width, a language or colours, and words above the line at a line's start
  (loop for (latex note) in '(("\\hyperlink{sec}{Kea \\emph{moa}}" "Kea /moa/") ("\\parbox[t]{3cm}{Kea}" "Kea")
                              ("\\raisebox{1ex}[0pt][0pt]{Kea}" "Kea") ("\\foreignlanguage{french}{Kea}" "Kea")
                              ("\\fcolorbox{red}{white}{Kea}" "Kea")
                              ("\\textsuperscript{1}Kea" "1Kea") ("a, \\textsuperscript{1}Kea" "a, 1Kea")
                              ("Kea\\textsuperscript{1}" "Kea^{1}") ("(\\textsuperscript{1})" "(^{1})")
                              ("\\noindent\\textsuperscript{1}Kea" "1Kea") ("\\hspace{1cm}\\textsuperscript{1}Kea" "1Kea")
                              ("\\emph{Kea}\\textsubscript{1}" "/Kea/​_{1}"))
        do (is string= note (latex-note-of latex) "~a" latex))
  (is equal (format nil "a\\\\~%2Kea") (latex-note-of "a\\\\[1ex]\\textsuperscript{2}Kea")))

(define-test (foreign-words latex-words-of-commands-are-said)
  ;; what a command or an environment writes itself is not in the note, though the words given to it are
  (flet ((says (body) (rest (latex-import-says body))))
    (is equal '("commands and environments the note has only the words given to: ref (2), theorem (1)")
        (says "\\ref{a} \\ref{b} \\begin{theorem}Kea\\end{theorem} \\begin{center}\\textrm{moa}\\end{center}"))
    (is equal '("what stands in square brackets after these left out of the note: enumerate (1), includegraphics (1)")
        (says "\\begin{enumerate}[Step 1]\\item a\\end{enumerate}\\begin{itemize}[nosep]\\item b\\end{itemize}\\includegraphics[alt=Kea]{x}"))
    (is equal '("what stands in square brackets after these left out of the note: \\\\ (1)")
        (mapcar (lambda (said) (remove (char tuatara.defaults::*org-zero-width-space* 0) said)) (says "a \\\\[2pt] b \\\\[Kea] c")))
    (is equal '("commands left out of the note with their words: verb (1)") (says "\\verb|kea"))
    (is equal '("1 command of looks and places left out of the note") (says "\\parskip 3pt plus 1pt kea"))
    (is equal '("commands left out of the note with their words: textcolor (1)") (says "\\textcolor{red} kea"))))

(define-test (foreign-words latex-words-beside-marks-stay-apart)
  (let ((space tuatara.defaults::*org-zero-width-space*))
    (loop for (latex note) in `(("\\textbf{Name: }Kea" "*Name:* Kea") ("a\\emph{ b}" "a /b/")
                                ("\\textbf{a }\\emph{b}" ,(format nil "*a* ~a/b/" space))
                                ("\\textbf{a}\\emph{b}" ,(format nil "*a*~a/b/" space))
                                ("10\\textsuperscript{5} m H\\textsubscript{2}O" "10^{5} m H_{2}O")
                                ("\\enquote{Kea} \\enquote*{Moa}" "“Kea” “Moa”")
                                ("\\href{https://example.org/}{} \\href{https://example.org/}"
                                 "[[https://example.org/][https://example.org/]] [[https://example.org/][https://example.org/]]")
                                ("\\begin{itemize}\\itemsep0pt \\item a\\end{itemize}" "- a"))
          do (is string= note (latex-note-of latex) "~a" latex))))

(define-test (foreign-words latex-documents-end-where-they-end)
  ;; an \end{document} the text shows is not the document's
  (dolist (shown (list "\\verb|\\end{document}|" (format nil "\\begin{verbatim}~%\\end{document}~%\\end{verbatim}")))
    (true (search "after it" (latex-imported-note (format nil "\\section{Kea}~%~a~%after it" shown))) "~a" shown))
  (true (search "kea" (latex-imported-note (format nil "\\section{Moa}~%\\begin{verbatim} kea")))))

(define-test (foreign-words latex-formulas-with-marks-stay-words)
  ;; $ [[..]] $ is no formula to Org for its blanks: the link in it would be one
  (dolist (formula '("$ ~a $" "$~a$" "$~a$x" "\\( ~a \\)" "\\(~a\\)" "$$ ~a $$" "\\[~a\\]" "\\verb|~a|"
                     "\\emph{$ ~a $}" "\\section{$ ~a $}" "\\footnote{\\(~a\\)}" "\\textbf{\\verb|~a|}"
                     "\\begin{tabular}{l} $ ~a $ \\\\ \\end{tabular}"
                     "\\section{a \\begin{equation}~a\\end{equation}}"))
    (dolist (mark '("[[forged][x]]" "{{{forged(x)}}}" "@@latex:forged@@" "<<forged>>" "src_sh{forged}"
                    "call_forged()" "[fn:forged]" "[cite:@forged]"))
      (let* ((latex (format nil formula mark)) (note (latex-note-of latex)))
        (is equal '() (intersection '("LINK" "MACRO" "EXPORT-SNIPPET" "TARGET" "INLINE-SRC-BLOCK" "INLINE-BABEL-CALL"
                                      "FOOTNOTE-REFERENCE" "CITATION")
                                    (let ((kinds '()))
                                      (tuatara.defaults::org-walk-tree
                                       (tuatara.defaults::org-parse
                                        ;; the footnote the reader makes itself is a mark of the note's own
                                        (cl-ppcre:regex-replace-all "\\[fn:(?:\\d+\\]|:)" note ""))
                                       (lambda (node)
                                         (push (symbol-name (tuatara.defaults::org-node-type node)) kinds)))
                                      kinds)
                                    :test #'string=)
            "~a: ~a" latex note)
        (true (search "forged" note) "~a: ~a" latex note))))
  ;; an address in one, with no brackets or in <>, is no link either, whatever emphasis is around it
  (dolist (latex '("\\emph{a $x/ file:///etc/passwd y$ b}" "\\verb|x= <https://evil.example/a>|" "a\\verb|https://evil.example/a|b"
                   "\\textbf{\\verb|a* https://evil.example/a|}" "$_file:a$ \\(FILE:a\\)"))
    (let ((note (latex-note-of latex)))
      ;; whether there is one, as a tree is too deep to be printed
      (false (and (tuatara.defaults::org-find-in-tree
                   (tuatara.defaults::org-parse note)
                   (lambda (node) (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::link)))
                  t)
             "~a: ~a" latex note)))
  (true (search "$x^2$" (latex-note-of "so $x^2$, and")))
  (true (find "1 formula kept as words: each holds what Org reads as a link or a mark of its own"
              (latex-import-says "a $ [[file:x][y]] $ and $x$") :test #'string=)))

(defparameter *latex-formula-forms*
  '("\\begin{equation}MARK\\end{equation}" "\\begin{align*}MARK \\\\ MARK\\end{align*}" "\\begin{equation}~MARK~\\end{equation}"
    "\\begin{gather} MARK~MARK\\end{gather} b" "\\begin{tikzpicture}[scale=2]MARK\\end{tikzpicture}"
    "\\begin{tikzpicture}[MARK] MARK~\\end{tikzpicture}" "\\begin{equation}%c~MARK\\end{equation}"
    "\\begin{equation} % MARK~MARK % \\end{equation}~MARK\\end{equation}" "\\begin{align}a~~MARK~~~MARK\\end{align}"
    "\\begin{align}a~* MARK~#+end_quote~#+begin_src sh~MARK~- MARK~1. MARK\\end{align}"
    "\\begin{align}a~\\end{gather}~MARK~\\end{align}" "\\begin{align}\\begin{align}MARK\\end{align}MARK\\end{align}"
    "\\begin{align}~\\begin{align}~a~\\end{align}~MARK~\\end{align}" "\\begin{equation}\\begin{gather}MARK\\end{gather}\\end{equation}"
    "\\begin{verbatim}~\\end{equation}~\\end{verbatim}\\begin{equation}MARK\\end{equation}" "\\begin{equation}MARK"
    "\\begin{verbatim}~MARK~\\end{verbatim}" "\\begin{verbatim}MARK\\end{verbatim}" "\\begin{lstlisting}~MARK~~- MARK~\\end{lstlisting}"
    "\\begin{lstlisting}[language=C]~MARK~#+end_src~MARK~\\end{lstlisting}" "\\begin{minted}{sh}~* MARK~\\end{minted}"
    "\\begin{verbatim}~  #+end_example~MARK~\\end{verbatim} b" "\\verb|MARK|"
    "\\[~MARK~\\]" "\\[ a~~MARK~\\]" "\\[~- MARK~* MARK~\\]" "$$~MARK~$$" "$$ a~~MARK~- MARK $$" "\\(a~MARK\\)" "$a~MARK$")
  "The forms of a formula and of a listing, ~ a line's end.")

(defparameter *latex-formula-places*
  '("FORM" "a FORM b" "\\begin{itemize}~\\item FORM~\\item a FORM b~\\end{itemize}"
    "\\begin{enumerate}\\item a~\\begin{itemize}\\item FORM\\end{itemize} FORM\\end{enumerate}"
    "\\begin{description}\\item[{FORM}] FORM\\end{description}" "\\begin{tabular}{ll}~a & FORM \\\\~\\end{tabular}"
    "\\begin{figure}~\\caption{FORM}~\\end{figure}" "a\\footnote{FORM}" "\\section{FORM}" "\\textbf{FORM}" "{FORM}"
    "\\begin{quote}FORM\\end{quote}" "\\begin{itemize}\\item \\begin{quote}FORM\\end{quote}\\end{itemize}"
    "\\begin{center}FORM\\end{center}" "\\keacommand{FORM}")
  "The places of a LaTeX document a formula stands in, ~ a line's end.")

(define-test (foreign-words latex-formulas-forge-no-mark-in-any-form)
  ;; what Org itself reads in the note is looked at, not how the note is written
  (loop for form in *latex-formula-forms*
        do (loop for place in *latex-formula-places*
                 do (loop for mark in '("[[forged][x]]" "[[file:forged][x]]" "{{{forged(x)}}}" "@@html:forged@@" "<<forged>>" "src_sh{forged}"
                                        "call_forged()" "[fn:forged]" "[cite:@forged]" "https://forged.example/" "<file:forged>"
                                        "<2026-01-01 Thu>" "[2026-01-01 Thu]" "<\\%\\%(forged)>")
                          for latex = (reduce (lambda (text pair)
                                                (cl-ppcre:regex-replace-all (car pair) text (list (cdr pair))))
                                              (list (cons "FORM" form) (cons "MARK" mark))
                                              :initial-value place)
                          for note = (latex-note-of (substitute #\Newline #\~ latex))
                          for kinds = '()
                          ;; an address in the document's ordinary words is a link: there where the formula is never
                          ;; ended, or cut in two by the end of a table's row
                          for ordinary-p = (or (not (cl-ppcre:scan "\\\\end|\\\\\\]|\\\\\\)|\\$" form))
                                               (and (search "tabular" place) (search "\\\\" form)))
                          do (tuatara.defaults::org-walk-tree
                              (tuatara.defaults::org-parse (cl-ppcre:regex-replace-all "\\[fn:(?:\\d+\\]|:)" note ""))
                              (lambda (node) (push (symbol-name (tuatara.defaults::org-node-type node)) kinds)))
                             (when (and ordinary-p (cl-ppcre:scan "file:|https:" mark))
                               (setf kinds (remove "LINK" kinds :test #'string=)))
                             (is equal '()
                                 (intersection '("LINK" "MACRO" "EXPORT-SNIPPET" "TARGET" "RADIO-TARGET" "INLINE-SRC-BLOCK"
                                                 "INLINE-BABEL-CALL" "BABEL-CALL" "FOOTNOTE-REFERENCE" "FOOTNOTE-DEFINITION"
                                                 "CITATION" "TIMESTAMP" "KEYWORD")
                                               (if (search "caption" place) (remove "KEYWORD" kinds :test #'string=) kinds)
                                               :test #'string=)
                                 "~a: ~a" latex note)
                             ;; nor does an agenda find a date
                             (when (search "2026" mark)
                               (is = 0 (let ((dates 0))
                                         (tuatara.defaults::map-org-dates
                                          (lambda (s e) (declare (ignore s e)) (incf dates))
                                          tuatara.defaults::*org-active-timestamp-scanner* note 0 (length note))
                                         dates)
                                   "~a: ~a" latex note))
                             (true (cl-ppcre:scan "forged|2026-01-01" note) "~a: ~a" latex note)))))

(define-test (foreign-words latex-formulas-of-lines-stay-formulas)
  (flet ((formulas (latex)
           (let ((found '()))
             (tuatara.defaults::org-walk-tree
              (tuatara.defaults::org-parse (latex-note-of (substitute #\Newline #\~ latex)))
              (lambda (node) (when (member (tuatara.defaults::org-node-type node)
                                           '(tuatara.defaults::latex-environment tuatara.defaults::latex-fragment))
                               (push (tuatara.defaults::org-node-type node) found))))
             (length found))))
    (dolist (latex '("\\begin{equation}x\\end{equation}" "\\begin{align}~a &= b~ - c \\\\~~+ d~\\end{align}"
                     "\\begin{equation} % one~x\\end{equation}" "\\begin{tikzpicture}[scale=2]\\draw (0,0);\\end{tikzpicture}"
                     "\\begin{equation}\\begin{split}a\\end{split}\\end{equation}"
                     "\\begin{align}a [[b]] {{{c}}}\\end{align}"
                     "\\begin{itemize}~\\item \\begin{equation}x\\end{equation}~\\end{itemize}"
                     "\\begin{itemize}~\\item a~\\[~x~\\]~\\end{itemize}" "$$~x~$$"))
      (is = 1 (formulas latex) "~a: ~a" latex (latex-note-of (substitute #\Newline #\~ latex))))))

(define-test (foreign-words latex-documents-forge-no-mark)
  ;; formulas and what LaTeX sets as written are the document's; everything else Org reads as a mark stays words
  (let ((marks (remove "| forged |" (append *lines-like-marks*
                                            (remove-if (lambda (mark) (find (char mark 0) "\\$")) *words-like-marks*))
                       :test #'string=)))
    (loop for (name latex) in (latex-ways *latex-word-ways*)
          unless (member name '("words as they are" "formulas" "formulas that are none to Org") :test #'string=)
            ;; LaTeX takes [..] after a row's end as the space there
            do (dolist (mark (if (string= name "a table") (remove #\[ marks :key (lambda (m) (char m 0))) marks))
                 (dolist (words (list mark (format nil "kea~%~a~%~:*~a" mark)))
                   ;; an Org heading says in a drawer that it has no number
                   (is equal '()
                       (remove-if (lambda (made) (member (second made) '(":PROPERTIES:" ":END:") :test #'string=))
                                  (marks-made (latex-note-of (marks-filled latex (lambda () words))) '()))
                       "~a: ~a" name words))))
    ;; one cut in two by a group or a command that writes nothing
    (dolist (mark (append marks '("[cite/t:@forged]")))
      (loop for at from 1 below (length mark)
            do (dolist (between '("{}" "\\relax{}" "\\-" "\\/"))
                 (let ((latex (format nil "~a~a~a" (subseq mark 0 at) between (subseq mark at))))
                   (is equal '() (marks-made (latex-note-of latex) '()) "~a" latex)))))))

;;; Fonts, places in a sheet, and characters that hide

(defun xlsx-sheet-note (cells &optional (after ""))
  "The note of an Excel workbook of one sheet of CELLS, rows as XML, with AFTER them."
  (xlsx-words-note (format nil "~a</sheetData>~a<sheetData>" cells after)))

(define-test (foreign-words covered-cells-are-said-to-be-hidden)
  ;; a cell another is joined over does not show its words, in whatever kind of file
  (note-holds (odf-test-note "spreadsheet" "<table:table table:name='A'><table:table-row><table:table-cell table:number-columns-spanned='2'><text:p>kea</text:p></table:table-cell><table:covered-table-cell><text:p>moa</text:p></table:covered-table-cell><table:covered-table-cell/></table:table-row></table:table>")
              "| kea | [hidden: moa] |")
  (note-holds (docx-test-note (docx-test-body "<w:tbl><w:tr><w:tc><w:tcPr><w:vMerge w:val=\"restart\"/></w:tcPr><w:p><w:r><w:t>kea</w:t></w:r></w:p></w:tc></w:tr><w:tr><w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p><w:r><w:t>moa</w:t></w:r></w:p></w:tc></w:tr></w:tbl>"))
              "| kea |" "| [hidden: moa] |")
  ;; in Word, only under a cell of a merge: one that goes on with none above it covers nothing
  (flet ((note (&rest rows)
           (docx-test-note
            (docx-test-body
             (format nil "<w:tbl>~{<w:tr>~{<w:tc><w:tcPr>~a</w:tcPr><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:tc>~}</w:tr>~}</w:tbl>" rows)))))
    (let ((goes-on "<w:vMerge/>") (begins "<w:vMerge w:val='restart'/>") (wide "<w:gridSpan w:val='2'/>"))
      (note-holds (note (list goes-on "kea" "" "moa")) "| kea | moa |")
      (note-holds (note (list "" "kea" begins "moa") (list goes-on "weka" goes-on "tui")) "| weka | [hidden: tui] |")
      (note-holds (note (list wide "kea" begins "moa") (list "" "weka" "" "kiwi" goes-on "tui")) "| weka | kiwi | [hidden: tui] |")
      (note-holds (note (list goes-on "kea") (list goes-on "moa") (list "" "tui")) "| kea |" "| [hidden: moa] |" "| tui |")
      ;; and in a table within a cell
      (flet ((cell (merge words) (format nil "<w:tc><w:tcPr>~a</w:tcPr>~a</w:tc>" merge words))
             (words (text) (format nil "<w:p><w:r><w:t>~a</w:t></w:r></w:p>" text)))
        (note-holds (docx-test-note
                     (docx-test-body
                      (format nil "<w:tbl><w:tr>~a</w:tr></w:tbl>"
                              (cell "" (format nil "~a<w:tbl><w:tr>~a~a</w:tr><w:tr>~a~a</w:tr></w:tbl>~a" (words "one")
                                               (cell begins (words "kea")) (cell "" (words "moa"))
                                               (cell goes-on (words "tui")) (cell "" (words "weka")) (words "two"))))))
                    "kea moa [hidden: tui] weka two"))))
  (note-holds (pptx-words-note '("<p:graphicFrame><a:graphic><a:graphicData><a:tbl><a:tr><a:tc gridSpan='2'><a:txBody><a:p><a:r><a:t>kea</a:t></a:r></a:p></a:txBody></a:tc><a:tc hMerge='1'><a:txBody><a:p><a:r><a:t>moa</a:t></a:r></a:p></a:txBody></a:tc></a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>"))
              "| kea | [hidden: moa] |")
  ;; a workbook's merged cells come after its cells, in any order, one over another, some of them none
  (let ((cells "<row r='2'><c r='B2'><v>3</v></c><c r='A2'><v>2</v></c><c r='C2'><v>4</v></c></row><row r='1'><c r='A1'><v>1</v></c><c r='B1'><f>1+1</f></c></row>"))
    (flet ((note (&rest ranges) (xlsx-sheet-note cells (format nil "<mergeCells>~{<mergeCell ref='~a'/>~}</mergeCells>" ranges))))
      (note-holds (note "A1:B2" "A1:B2" "kea" "" "C2" "ZZZZ1:A1" "B2:A1")
                  "| 2 | [hidden: 2] | [hidden: 3] | 4 |" "| 1 | 1 |  |")
      (note-holds (note "A1:XFD1048576") "| 2 | [hidden: 2] | [hidden: 3] | [hidden: 4] |")
      (note-holds (note "B2:C2") "| 2 | 2 | 3 | [hidden: 4] |")
      (false (search "| [hidden: " (note "D4:E9" "A1:A1")))
      ;; more than there is time for are told of
      (let ((tuatara.defaults::*sheet-cover-work* 3))
        (note-holds (note "A1:C2" "A1:C2" "A1:C2") "2 more merged cells not looked at"))))
  (true (< (nth-value 1 (measuring (xlsx-sheet-note
                                    (format nil "~{<row r='~d'><c><v>1</v></c><c><v>2</v></c></row>~}" (loop for n from 1 to 2000 collect n))
                                    (format nil "<mergeCells>~{<mergeCell ref='~a'/>~}</mergeCells>"
                                            (make-list 20000 :initial-element "A1:B2000")))))
           20)))

(define-test (foreign-words words-parted-by-a-placed-tab-stay-apart)
  (let ((body "<w:p><w:r><w:t>kea</w:t><w:ptab w:relativeTo=\"margin\" w:alignment=\"right\"/><w:t>moa</w:t></w:r><w:ins w:author=\"a\"><w:r><w:t>one</w:t><w:ptab/><w:t>two</w:t></w:r></w:ins></w:p>"))
    (note-holds (docx-test-note (docx-test-body body)) (format nil "kea~cmoa" #\Tab) "one[tab]two")))

(define-test (foreign-words described-by-very-many-words-is-read)
  ;; on a thread with a stack of the usual size: a word for each argument of a call would not fit there
  (flet ((note (body)
           (sb-thread:join-thread
            (sb-thread:make-thread (lambda () (docx-test-note (docx-test-body (format nil "<w:p><w:r><w:t>kea</w:t>~a</w:r></w:p>" body))))))))
    (let ((names (with-output-to-string (s) (dotimes (i 300000) (format s "<w:name w:val=\"n~d\"/>" i))))
          (links (with-output-to-string (s) (dotimes (i 300000) (format s "<a:hlinkClick tooltip=\"t~d\"/>" i)))))
      (note-holds (note (format nil "<w:fldChar w:fldCharType=\"begin\"><w:ffData>~a</w:ffData></w:fldChar>" names))
                  "kea" "[form field: n0; n1;")
      (note-holds (note (format nil "<w:drawing><wp:inline><wp:docPr id=\"1\" name=\"x\" descr=\"moa\">~a</wp:docPr></wp:inline></w:drawing>" links))
                  "kea" "moa; t0; t1"))))

(define-test (foreign-words word-documents-with-a-table-of-fonts-open)
  ;; every document Word writes has one: a font missing here is shown with the one it says stands in for it
  (let ((note (docx-words-note (first *docx-word-places*)
                               "<w:p><w:r><w:rPr><w:rFonts w:ascii='Kea Sans' w:hAnsi='Kea Sans'/></w:rPr><w:t>kea</w:t></w:r></w:p>"
                               :parts (list (cons "word/fontTable.xml"
                                                  (format nil "<w:fonts ~a><w:font w:name='Kea Sans'><w:altName w:val='Weka Sans'/></w:font><w:font w:name='Kaka'/><w:font/></w:fonts>"
                                                          *docx-words-namespaces*))))))
    (true (search "kea" note))
    (true (cl-ppcre:scan "(?m)^.*Kea Sans.*Weka Sans" note) "~a" note)))

(define-test (foreign-words sheet-changes-of-the-first-row-and-column-placed)
  (let ((note (odf-test-note "spreadsheet"
                             (format nil "<table:tracked-changes>~:{<table:~a table:type='~a' table:position='~a' table:count='~a' table:table='0'/>~}</table:tracked-changes><table:table table:name='Prices'/>"
                                     '(("insertion" "column" 0 1) ("deletion" "column" 0 3) ("insertion" "row" 0 1)
                                       ("deletion" "column" 26 1) ("insertion" "table" 0 1))))))
    (note-holds note "1 column from A of Prices" "3 columns from A of Prices" "1 row from 1 of Prices"
                "1 column from AA of Prices" "1 table from 1")))

(define-test (foreign-words characters-that-hide-shown-in-what-a-file-says-of-itself)
  ;; a mark that turns text round or draws nothing: a code where the note speaks of the file, itself in its text
  (let* ((marks (list #x202E #x200B #x2066 #x2028))
         (reference (format nil "kea~{&#~d;~}moa" marks))
         (codes (format nil "kea~{<~4,'0X>~}moa" marks)))
    (flet ((shown (what note)
             (true (search codes note) "~a: ~a" what note)
             (true (find (code-char #x202E) (subseq note (or (search "weka" note) 0))) "~a, its text: ~a" what note)))
      (shown "Word" (docx-words-note (first *docx-word-places*)
                                     (format nil "<w:p><w:r><w:t>weka ~a</w:t></w:r></w:p>" reference)
                                     :parts (office-facts-parts (format nil "<dc:title>~a</dc:title>" reference) "")))
      (let ((parts (odf-test-parts "text" (format nil "<text:p>weka ~a</text:p>" reference))))
        (shown "OpenDocument"
               (tuatara.defaults::odf-read-note
                "a.odt" :octets (tuatara.io:zip-octets
                                 (loop for (name . text) in parts
                                       collect (cons name (cl-ppcre:regex-replace "<dc:title>[^<]*" text
                                                                                  (format nil "<dc:title>~a" reference)))))))))))

;;; Files made to keep a reader busy

(define-test (foreign-words files-made-to-stall-are-read-in-good-time)
  ;; each takes a small part of a second, and went on for many when a pattern or a loop went over its text again and again
  (flet ((many (count text) (with-output-to-string (s) (loop repeat count do (write-string text s))))
         (part (xml) (xlsx-test-note "" (cons "xl/other.xml" xml)))
         (body (xml) (docx-words-note (first *docx-word-places*) xml))
         (cell (value shown)
           (odf-test-note "spreadsheet"
                          (format nil "<table:table table:name='A'><table:table-row><table:table-cell office:value-type='float' office:value='~a'><text:p>~a</text:p></table:table-cell></table:table-row></table:table>"
                                  value shown))))
    (loop for (what . read)
            in (list (cons "comments before a part's text" (lambda () (part (format nil "~a<b>kea</b>" (many 5000 "<!--a-->")))))
                     (cons "comments never ended" (lambda () (part (format nil "<b>~a" (many 20000 "<!--")))))
                     (cons "blanks in a part" (lambda () (part (format nil "<b>~a</b>" (many 100000 " ")))))
                     (cons "digits in an old drawing" (lambda () (part (format nil "<x:a>~a</x:a>" (many 100000 "7 ")))))
                     (cons "blanks in a tag" (lambda () (part (format nil "<b name~a/>" (many 100000 " ")))))
                     (cons "tags never ended" (lambda () (part (format nil "<b>kea~a" (many 20000 "<drawing ")))))
                     (cons "quotation marks in a tag" (lambda () (part (format nil "<b ~a></b>" (many 50000 "name=\"-\" ")))))
                     (cons "a drawing shown two ways"
                           (lambda ()
                             (body (format nil "<w:p><mc:AlternateContent><mc:Choice Requires='wps'><w:r><w:t>~a</w:t></w:r></mc:Choice><mc:Fallback>~a</mc:Fallback></mc:AlternateContent></w:p>"
                                           (many 20000 "a")
                                           (with-output-to-string (s)
                                             (loop for i from 1 to 400
                                                   do (format s "<w:p><w:r><w:t>~ab~d</w:t></w:r></w:p>" (many 10000 "a") i)))))))
                     (cons "drawings one in another"
                           (lambda ()
                             (body (format nil "<w:p>~a<w:r><w:t>~a</w:t></w:r>~a</w:p>"
                                           (many 200 "<mc:AlternateContent><mc:Fallback><w:r><w:t>b</w:t></w:r></mc:Fallback><mc:Choice Requires='wps'>") (many 200000 "a ")
                                           (many 200 "</mc:Choice></mc:AlternateContent>")))))
                     (cons "comments of one id"
                           (lambda () (docx-words-note '("a comment" "word/comments.xml" "~a")
                                                       (many 5000 "<w:comment w:id='1'><w:p/></w:comment>"))))
                     (cons "data of fields never ended"
                           (lambda () (docx-words-note (first *docx-word-places*) "<w:p/>"
                                                       :parts (list (cons "word/o.xml" (format nil "<b>~a" (many 20000 "<w:fldData ")))))))
                     (cons "letters in a cell" (lambda () (cell "7" (many 100000 "a"))))
                     (cons "digits in a cell" (lambda () (cell "7" (many 100000 "7"))))
                     (cons "colons in a cell" (lambda () (cell "7" (many 50000 "7:7/"))))
                     (cons "blanks in a number" (lambda () (cell (format nil "~ax" (many 100000 " ")) "7")))
                     (cons "zeros in a number" (lambda () (cell (format nil "~ax" (many 100000 "0")) "0")))
                     (cons "calls in a formula" (lambda () (latex-note-of (format nil "$~a$" (many 20000 "call_-")))))
                     (cons "environments" (lambda () (latex-note-of (many 10000 "\\begin{equation}x\\end{equation} "))))
                     (cons "an environment of many lines"
                           (lambda () (latex-note-of (format nil "\\begin{align}~a\\end{align}" (many 20000 (format nil "- [[a~%"))))))
                     (cons "formulas of two lines" (lambda () (latex-note-of (many 10000 (format nil "$a~%b$ ")))))
                     (cons "blanks in a value"
                           (lambda () (other-text-in-sheet (many 200 (format nil "<sqref>~a</sqref><id>~:*~a</id><cfRule><formula>a~:*~ab</formula></cfRule>"
                                                                             (many 8000 " "))))))
                     (cons "quotes in a value"
                           (lambda () (other-text-in-sheet (many 200 (format nil "<cfRule><formula>~a</formula></cfRule><sqref>~a</sqref>"
                                                                             (many 8000 "'") (many 4000 "A1:"))))))
                     (cons "brackets in a formula" (lambda () (latex-note-of (format nil "$~a$" (many 20000 "<<a{{{a[[")))))
                     (cons "addresses in a formula" (lambda () (latex-note-of (format nil "$~a$" (many 20000 "file:"))))))
          for began = (get-internal-real-time)
          for trouble = (reading-trouble read)
          for seconds = (/ (- (get-internal-real-time) began) internal-time-units-per-second)
          do (false trouble "~a: ~a" what trouble)
             (true (< seconds 4) "~a took ~,1f s" what seconds))))

(defparameter *hostile-pieces*
  '(;; the signs a formula's and a listing's marks are looked for with
    (:formula "$" "$" "[[" "[fn:" "[cite" "{{{a" "<<a" "@@a" "call_a" "src_" "file:" "<2026-01-0" "<%%" "[2026-" " " "~" "- a~")
    (:environment "\\begin{align}" "\\end{align}" "[[" "<<a" "~" "- a~" "%" "\\end{" "\\begin{align}" "#+end_src~" ": ~" "* ~")
    (:document "" " " "\\end{itemize}" "\\begin{itemize}" "\\begin{a" "\\begin{" "\\begin {b}" "\\item" "\\verb|" "\\verb" "$" "$$" "\\(" "\\["
     "\\cmidrule(" "\\a[" "\\a{" "{" "[" "~~" "\\begin{verbatim}" "\\begin{lstlisting}[" "\\textbf{" "\\footnote{" "<<" "<2026-01-01 "
     "-----" "* " ":a" "call" "%a~")
    ;; what a part not read is looked through for
    (:part "<b>" "</b>" "&lt;" "<!--" "<![CDATA[" "<?" "<b " "<b a=" "<b a='" "a" " " "<x:a>1" "</" "<drawing " "<w:drawing a")
    ;; a Word document's fields and words
    (:field "" " \\* MERGEFORMAT" "&quot;" "_Ref1" "&quot;_Ref" "TC " "\\" " " "1")
    (:options ",]~a~\\end{lstlisting}" " " "language=" "language=[" "language= " "a" "[" "{")
    (:rows " & a" " " "[" "\\\\" "\\\\ " "\\\\[" "a " "&" "& ")
    (:front "\\" " " "a " "a: " "Name: a~" "[a" "\\textbf{a" "\\begin{tabular}{ll}a: & " "[a b]" "\\input" "\\input[a]" "\\input[" "\\input{" "\\input 1 " "/")
    (:style "" "P1" "_1" "1" "Table1.A" "a" "aB")
    (:words "" "]]" "[[" "{{{" "<2026-01-01" "call" "src_" "$" "\\" "@@" "&#8203;" " " "|" "#" ":a" "-")
    ;; the values of a sheet, its formulas and its cells
    (:cells "" "A1" "A1 " "A1:B2 " "$" "A" "1" ":" " " "A:")
    (:condition "" "\"a\"" "\"a" "\"" "'" "'a" "''" "a " " " "!" "'a'!")
    (:sparkline "" "a[" "a[a" "a[a]" "a[[a]" "\"" "\"a" "\"" "'" "'a" "\"1" "a " " " "'a'!")
    (:value "" "}" "{" "1" "1," "1." "-" "e1" " " "#A" "true" ".a" "style." "ppt_")
    (:anchor "" "E5" "1" "1," "1.E" "-" " " "#A" "/" "true")
    (:shown "" "1/2" "a" "1" "1 " "a1" "e1" "/" ":" "1:" "1/" "." "0" " " "-")
    (:number "" "E5" "1" "0" "." "e" "-" " " "1E")
    (:format "" "\"a\"" "\"" "\"a" "\"." "[" "\\" "_" "*")
    (:name "" "1" "a" "_" "1" "a1" " " "a_"))
  "Of each place a file has text that a pattern or a loop of a reader goes through,
what may close it, or the empty string, and the pieces it is made of, ~ a line's end.
:FORMULA and :ENVIRONMENT have first what opens them.")

(defun repeated-text (count text)
  "TEXT COUNT times, one after another."
  (with-output-to-string (s) (loop repeat count do (write-string text s))))

(defun sheet-format-of (code)
  "A function that reads a workbook with a number shown by CODE, XML."
  (lambda ()
    (xlsx-test-note "" (cons "xl/styles.xml"
                             (format nil "<styleSheet><numFmts><numFmt numFmtId='170' formatCode='~a'/></numFmts><cellXfs><xf numFmtId='170'/></cellXfs></styleSheet>" code)))))

(defun latex-template-of (front)
  "A function that makes a note template of a LaTeX document whose page begins with FRONT."
  (lambda ()
    (with-test-directory (dir)
      (let ((source (format nil "~adoc.tex" dir)))
        (alexandria:write-string-into-file (format nil "\\documentclass{article}~%\\begin{document}~%~a~%\\section{A}~%b~%\\end{document}~%" front) source)
        (tuatara.defaults::latex-import source "f" :tex (format nil "~af.tex" dir) :note (format nil "~af.org" dir))
        nil))))

(defun hostile-reading (place text)
  "A function that reads a file with TEXT in PLACE (*HOSTILE-PIECES*)."
  (let ((xml (if (eq place :part) text (cl-ppcre:regex-replace-all "&amp;(#?\\w+;)" (tuatara.text:xml-escape text) "&\\1"))))
    (flet ((slide (format) (lambda () (pptx-words-note (list (format nil format xml)))))
           (sheet (format) (lambda () (other-text-in-sheet (format nil format xml))))
           (cell (value shown)
             (lambda ()
               (odf-test-note "spreadsheet"
                              (format nil "<table:table table:name='A'><table:table-row><table:table-cell office:value-type='float' office:value='~a'><text:p>~a</text:p></table:table-cell></table:table-row></table:table>"
                                      value shown)))))
      (ecase place
        ((:formula :environment :document) (lambda () (latex-note-of (substitute #\Newline #\~ text))))
        (:part (lambda () (xlsx-test-note "" (cons "xl/other.xml" (format nil "<a>~a" xml)))))
        (:field (lambda () (docx-words-note (first *docx-word-places*)
                                            (format nil "<w:p><w:fldSimple w:instr='TC ~a'/></w:p>" xml))))
        (:words (lambda () (docx-words-note (first *docx-word-places*) (format nil "<w:p><w:r><w:t>~a</w:t></w:r></w:p>" xml))))
        (:cells (sheet "<x><sqref>~a</sqref></x>"))
        (:condition (sheet "<cfRule><formula>~a</formula></cfRule>"))
        (:sparkline (sheet "<sparkline><xm:f>~a</xm:f></sparkline>"))
        (:value (slide "<p:x><p:attrName>~a</p:attrName><a:tableStyleId>~:*~a</a:tableStyleId></p:x>"))
        (:anchor (sheet "<anchor><from><col>~a</col></from></anchor><row><c t='b'><v>~:*~a</v></c></row>"))
        (:shown (cell "7" xml))
        (:number (cell xml "7"))
        (:format (sheet-format-of xml))
        (:options (lambda () (latex-note-of (substitute #\Newline #\~ (format nil "\\begin{lstlisting}[language=~a" text)))))
        (:rows (lambda () (latex-note-of (substitute #\Newline #\~ (format nil "\\begin{tabular}{ll}a\\\\~a\\end{tabular}" text)))))
        (:front (latex-template-of (substitute #\Newline #\~ text)))
        (:style (lambda () (tuatara.defaults::office-own-style-p text) nil))
        (:name (lambda () (odf-test-note "presentation" (format nil "<draw:page draw:name='~a'/>" xml))))))))

(defun check-good-time (what read)
  "Check that READ, a function that reads a file, WHAT in words, ends well and within
four seconds of processor time (THREAD-CPU-TIME), with no more memory made than
some 15 kB for each of 100,000 pieces. A reading over the time is made again, twice
at most, and the least counts: a processor shared with other work takes up to twice
the time for the same reading, and only one that is slow every time fails."
  (let ((trouble nil) (seconds nil))
    (loop repeat 3
          do (let ((began (thread-cpu-time)))
               (setf trouble (reading-trouble read :most-made 1500))
               (let ((taken (/ (- (thread-cpu-time) began) internal-time-units-per-second)))
                 (setf seconds (if seconds (min seconds taken) taken))))
          until (or trouble (< seconds 4)))
    (false trouble "~a: ~a" what trouble)
    (true (< seconds 4) "~a took ~,1f s of processor time" what seconds)))

(define-test (foreign-words pieces-of-every-pattern-repeated-are-read-in-good-time)
  ;; a hundred thousand of each, never closed and closed: no pattern goes over a text again and again, or calls itself for each
  (loop for (place . rest) in *hostile-pieces*
        for open = (if (member place '(:formula :environment)) (pop rest) "")
        for (close . pieces) = rest
        do (loop for piece in pieces
                 for many = (repeated-text 100000 piece)
                 do (check-good-time (format nil "~(~a~) of ~s never closed" place piece)
                                     (hostile-reading place (concatenate 'string open many)))
                    (check-good-time (format nil "~(~a~) of ~s closed" place piece)
                                     (hostile-reading place (concatenate 'string open many close))))))

(define-test (foreign-words elements-within-each-other-are-read-in-good-time)
  ;; what is asked of an element is not asked again of all in it for each around it
  (flet ((nested (before after inside) (format nil "~a~a~a" (repeated-text 400 before) inside (repeated-text 400 after))))
    (loop for (what . read)
            in (list (cons "readings of a cell's words"
                           (lambda () (other-text-in-sheet (nested "<rPh>" "</rPh>" (repeated-text 1000000 ".")))))
                     (cons "drawings with no word"
                           (lambda () (pptx-words-note
                                       (list (nested "<mc:AlternateContent><mc:Fallback/><mc:Choice/><mc:Fallback>" "</mc:Fallback></mc:AlternateContent>"
                                                     (repeated-text 100000 "<a:t>.</a:t>"))))))
                     (cons "form controls"
                           (lambda () (odf-test-note "text" (nested "<form:button>" "</form:button>" (repeated-text 1000000 ".")))))
                     (cons "cells in cells"
                           (lambda ()
                             (odf-test-note "spreadsheet"
                                            (format nil "<table:table>~a</table:table>"
                                                    (nested "<table:table-row><table:table-cell office:value='7'><table:table>"
                                                            "</table:table></table:table-cell></table:table-row>"
                                                            (repeated-text 20000 "<table:table-row><table:table-cell><text:p>kea</text:p></table:table-cell></table:table-row>"))))))
                     (cons "titles" (lambda () (pptx-words-note (list (nested "<p:sp><p:nvSpPr><p:nvPr><p:ph type='title'/></p:nvPr></p:nvSpPr>" "</p:sp>" (repeated-text 20000 "<a:p><a:r><a:t>.</a:t></a:r></a:p>"))))))
                     (cons "paragraphs of a slide" (lambda () (pptx-words-note (list (format nil "<p:sp>~a</p:sp>" (nested "<a:p>" "</a:p>" (repeated-text 100000 "<a:r><a:t>.</a:t></a:r>")))))))
                     (cons "comments of a sheet"
                           (lambda () (xlsx-test-note "" (cons "xl/comments1.xml" (format nil "<comments><commentList>~a</commentList></comments>"
                                                                                         (nested "<comment ref='A1'><text>" "</text></comment>" (repeated-text 1000000 ".")))))))
                     (cons "groups of a drawing" (lambda () (odf-test-note "text" (format nil "<text:p>~a</text:p>" (nested "<draw:g>" "</draw:g>" (repeated-text 20000 "<draw:frame><draw:text-box><text:p>.</text:p></draw:text-box></draw:frame>"))))))
                     (cons "boxes of a text" (lambda () (odf-test-note "text" (nested "<text:p><draw:frame><draw:text-box>" "</draw:text-box></draw:frame></text:p>" (repeated-text 20000 "<text:p>.</text:p>")))))
                     (cons "lists" (lambda () (odf-test-note "text" (nested "<text:list><text:list-item>" "</text:list-item></text:list>" (repeated-text 20000 "<text:p>.</text:p>")))))
                     (cons "notes of a Word document" (lambda () (docx-words-note (first *docx-word-places*) (nested "<w:p><w:r><w:pict><v:shape><v:textbox><w:txbxContent>" "</w:txbxContent></v:textbox></v:shape></w:pict></w:r></w:p>" (repeated-text 20000 "<w:p><w:r><w:t>.</w:t></w:r></w:p>")))))
                     (cons "drawings of a Word document" (lambda () (docx-words-note (first *docx-word-places*) (format nil "<w:p><w:r>~a</w:r></w:p>" (nested "<w:drawing>" "</w:drawing>" (repeated-text 50000 "<wp:docPr/>"))))))
                     (cons "choices" (lambda () (docx-words-note (first *docx-word-places*)
                                                                 (format nil "<w:sdt><w:sdtPr><w:dropDownList>~{<w:listItem w:value='kea~d'/>~}</w:dropDownList></w:sdtPr><w:sdtContent><w:p/></w:sdtContent></w:sdt>" (loop for n below 50000 collect n)))))
                     (cons "frames" (lambda () (pptx-words-note (list (nested "<p:graphicFrame>" "</p:graphicFrame>" (repeated-text 100000 "<a:t/>"))))))
                     (cons "shapes in shapes" (lambda () (pptx-words-note (list (nested "<p:grpSp>" "</p:grpSp>" (repeated-text 20000 "<p:sp><p:txBody><a:p><a:r><a:t>kea</a:t></a:r></a:p></p:txBody></p:sp>"))))))
                     (cons "controls"
                           (lambda () (docx-words-note (first *docx-word-places*)
                                                       (nested "<w:sdt><w:sdtPr/><w:sdtContent>" "</w:sdtContent></w:sdt>" (repeated-text 20000 "<w:p><w:r><w:t>kea</w:t></w:r></w:p>"))))))
          do (check-good-time what read))))

(define-test (foreign-words long-values-are-taken-for-what-they-are)
  ;; an honest list of cells of any length needs no telling, nor does a formula of many quotes
  (is string= "" (other-text-in-sheet (format nil "<x><sqref>~a</sqref></x>" (repeated-text 100000 "$A1 "))))
  (is string= "" (other-text-in-sheet "<sparkline><xm:f>\"-\"&amp;'My ''old'' sheet'!A1&amp;\"\"</xm:f></sparkline>"))
  (dolist (columns '("Table1[[#This Row],[a b]]" "Table1[a b]" "SUM(Kea[[a b]:[c '[d]])"))
    (is string= "" (other-text-in-sheet (format nil "<sparkline><xm:f>~a</xm:f></sparkline>" columns)) "~a" columns))
  (dolist (words '("<sparkline><xm:f>Table1[a b</xm:f></sparkline>" "<sparkline><xm:f>[a b]</xm:f></sparkline>"
                   "<x><sqref>A1 KEA B2</sqref></x>" "<sparkline><xm:f>A1&amp;\"kea</xm:f></sparkline>"
                   "<cfRule><formula>'we met kea'</formula></cfRule>" "<sparkline><xm:f>\"-\"&amp;\"kea\"</xm:f></sparkline>"))
    (is string= "xl/worksheets/sheet1.xml (1 other piece of text)" (other-text-in-sheet words) "~a" words)))

(define-test (foreign-words descriptions-of-groups-are-told-once)
  (flet ((times (note) (loop for word in '("kea" "moa" "weka" "tui") collect (cl-ppcre:count-matches word note))))
    (let ((groups "<draw:g><svg:title>kea</svg:title><svg:desc>moa</svg:desc><draw:g><svg:desc>weka</svg:desc><draw:rect><svg:title>tui</svg:title></draw:rect></draw:g></draw:g>"))
      (loop for (kind format) in '(("text" "<text:p>~a</text:p>") ("presentation" "<draw:page>~a</draw:page>")
                                   ("spreadsheet" "<table:table table:name='A'><table:shapes>~a</table:shapes></table:table>"))
            for note = (odf-test-note kind (format nil format groups))
            do (is equal '(1 1 1 1) (times note) "~a: ~a" kind note)
               (note-holds note "[a drawing: kea; moa]")))
    (flet ((named (words) (format nil "<p:nvSpPr><p:cNvPr id='1' name='n' descr='~a'/></p:nvSpPr>" words)))
      (let ((note (pptx-words-note
                   (list (format nil "<p:grpSp><mc:AlternateContent><mc:Choice><p:nvGrpSpPr><p:cNvPr id='1' name='n' descr='kea'/></p:nvGrpSpPr></mc:Choice></mc:AlternateContent><p:sp>~a<p:sp>~a</p:sp></p:sp></p:grpSp><p:cxnSp><p:sp>~a</p:sp></p:cxnSp>"
                                 (named "moa") (named "weka") (named "tui"))))))
        (is equal '(1 1 1 1) (times note) "~a" note)))))

(define-test (foreign-words slides-show-one-of-two-forms-and-tell-of-the-other)
  (let ((two "<mc:AlternateContent><mc:Choice>~a</mc:Choice><mc:Fallback>~a</mc:Fallback></mc:AlternateContent>")
        (run "<a:r><a:t>~a</a:t></a:r>") (shape "<p:sp>~a<p:txBody>~a</p:txBody></p:sp>") (title "<p:nvSpPr><p:nvPr><p:ph type='title'/></p:nvPr></p:nvSpPr>"))
    (flet ((note (around inside)
             (pptx-words-note (list (format nil around (format nil two (format nil inside "kea") (format nil inside "moa")))))))
      (loop for (around inside) in `((,(format nil shape "" "<a:p>~a</a:p>") ,run) (,(format nil shape "" "~a") ,(format nil "<a:p>~a</a:p>" run))
                                     (,(format nil shape title "<a:p>~a</a:p>") ,run)
                                     ("~a" ,(format nil shape title (format nil "<a:p>~a</a:p>" run)))
                                     (,(format nil "<p:graphicFrame><a:tbl><a:tr><a:tc>~a</a:tc></a:tr></a:tbl></p:graphicFrame>" "<a:p>~a</a:p>") ,run))
            for note = (note around inside)
            do (true (search "kea" note) "~a" note)
               (false (search "moa" note) "~a" note)
               (is string= "ppt/slides/slide1.xml (1 drawing with other words for older programs)" (not-shown-line note) "~a" note)))))

(define-test (foreign-words drawings-not-compared-are-said)
  (let ((xml "<w:p><mc:AlternateContent><mc:Choice Requires='wps'><w:r><w:t>kea</w:t></w:r></mc:Choice><mc:Fallback><w:p><w:r><w:t>moa</w:t></w:r></w:p><w:p><w:r><w:t>weka</w:t></w:r></w:p></mc:Fallback></mc:AlternateContent></w:p>"))
    (note-holds (docx-words-note (first *docx-word-places*) xml) "[for other programs: moa; weka]")
    (let ((tuatara.defaults::*office-alternate-work* 10))
      (note-holds (docx-words-note (first *docx-word-places*) xml)
                  "[for other programs, 1 paragraph not compared with what is shown: moa]")
      ;; words longer than a value is shown do not cut it away
      (let ((tuatara.defaults::*office-alternate-work* 3057))
        (note-holds (docx-words-note (first *docx-word-places*)
                                     (cl-ppcre:regex-replace "moa" xml (make-string 3000 :initial-element #\m)))
                    "[for other programs, 1 paragraph not compared with what is shown: mmm"))
      (flet ((line (compared)
               (let ((tuatara.defaults::*office-alternate-work* compared))
                 (not-shown-line
                  (pptx-words-note
                   '("<mc:AlternateContent><mc:Choice><p:sp><p:txBody><a:p><a:r><a:t>kea</a:t></a:r></a:p></p:txBody></p:sp></mc:Choice><mc:Fallback><p:sp><p:txBody><a:p><a:r><a:t>moa</a:t></a:r></a:p><a:p><a:r><a:t>weka</a:t></a:r></a:p></p:txBody></p:sp></mc:Fallback></mc:AlternateContent>"))))))
        (is string= "ppt/slides/slide1.xml (1 drawing with other words for older programs)" (line 100))
        (is string= "ppt/slides/slide1.xml (1 drawing not compared)" (line 5))
        (is string= "ppt/slides/slide1.xml (1 drawing not compared)" (line 0))
        (is string= "ppt/slides/slide1.xml (1 drawing with other words for older programs, 1 drawing not compared)"
            (line 12))))))

(define-test (foreign-words counts-stand-before-what-may-be-cut)
  ;; a chart's words left out, and that a name is hidden, are said however long the words are
  (let ((tuatara.defaults::*office-most-listed* 1))
    (note-holds (docx-words-note (first *docx-word-places*) (second (assoc "a chart's words" *docx-word-ways* :test #'string=))
                                 :extra (format nil "~a</a:t></a:r></a:p><a:p><a:r><a:t>moa" (make-string 3000 :initial-element #\m)))
                "[chart, 1 more left out: mmm"))
  (let ((note (xlsx-test-note (format nil "<definedNames><definedName name='a' hidden='1'>~a</definedName></definedNames>"
                                      (make-string 3000 :initial-element #\m)))))
    (true (cl-ppcre:scan "a = m+[^m]* \\(hidden\\)" note) "~a" note)))

(defun other-text-in-sheet (xml &rest parts)
  "What the note of a workbook with the worksheet XML, and PARTS beside it, says of the parts not shown."
  (or (not-shown-line
       (apply #'xlsx-test-note
              "<sheets><sheet name='A' sheetId='1' ns5:id='rId1'/></sheets>"
              (cons "xl/_rels/workbook.xml.rels"
                    (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/></Relationships>"
                            *ooxml-test-relations* *ooxml-test-types*))
              (cons "xl/worksheets/sheet1.xml"
                    (format nil "<worksheet xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main' xmlns:mc='http://schemas.openxmlformats.org/markup-compatibility/2006' xmlns:xm='http://schemas.microsoft.com/office/excel/2006/main'><sheetData><row><c><v>1</v></c></row></sheetData>~a</worksheet>"
                            xml))
              parts))
      ""))

(define-test (foreign-words text-where-the-reader-takes-none-is-told)
  ;; a name the reader knows is taken only in its own place; everything else is counted
  (dolist (xml '("<extLst><x><p><t>KEA</t></p></x></extLst>" "<extLst><x><is><t>KEA</t></is></x></extLst>"
                 "<extLst><x>KEA</x></extLst>" "<extLst><c t='str'><v>KEA</v></c></extLst>" "<x><si><t>KEA</t></si></x>"
                 "<x><text>KEA</text></x>" "KEA" "<x><![CDATA[KEA]]></x>" "<oddHeader>KEA</oddHeader>"
                 "<row><c><v>1</v><v>KEA</v></c></row>" "<row><c><is><t>KEA</t></is><v>1</v></c></row>"
                 "<row><c t='inlineStr'><is><t>a</t></is><v>KEA</v></c></row>" "<row><c t='b'><v>KEA</v></c></row>"
                 "<row><c><x><v>KEA</v></x></c></row>" "<row><v>KEA</v></row>" "<row>KEA</row>"
                 "<row><c t='inlineStr'><is><x><t>KEA</t></x></is></c></row>"
                 "<customSheetViews><customSheetView><headerFooter><oddHeader>KEA</oddHeader></headerFooter></customSheetView></customSheetViews>"
                 "<x><id>KEA</id></x>" "<x><sqref>KEA</sqref></x>" "<x><f>KEA</f></x>"
                 "<sparkline><xm:f>\"KEA\"</xm:f></sparkline>" "<cfRule><formula>we met kea</formula></cfRule>"
                 "<cfRule>KEA</cfRule>" "<anchor><from><col>KEA</col></from></anchor>"))
    (is string= "xl/worksheets/sheet1.xml (1 other piece of text)" (other-text-in-sheet xml) "~a" xml))
  ;; what programs write there for themselves is quiet, and what the note has or counts otherwise
  (dolist (xml '("<x><id>{01234567-89AB-CDEF-0123-456789ABCDEF}</id></x>" "<x><xm:sqref>A1:B2 $C$3 D:D 4:5</xm:sqref></x>"
                 "<cfRule><formula>AND(A1&gt;3,'My sheet'!B2=Kea)</formula></cfRule>"
                 "<dataValidation><formula1><xm:f>'My ''old'' sheet'!$A$1:$A$3</xm:f></formula1></dataValidation>"
                 "<sparkline><xm:f>Sheet1!A1:B2</xm:f><xm:sqref>C1</xm:sqref></sparkline>"
                 "<anchor><from><col>1</col><colOff>0</colOff><row>2</row><rowOff>15</rowOff></from></anchor>"
                 "<row><c t='b'><v>1</v></c><c t='inlineStr'><is><r><t>kea</t></r></is></c><c t='str'><f>A1&amp;\"kea\"</f><v>kea</v></c><c t='e'><v>#N/A</v></c></row>"
                 "<headerFooter><oddHeader>&amp;Lkea</oddHeader></headerFooter>"))
    (is string= "" (other-text-in-sheet xml) "~a" xml)))

(define-test (foreign-words parts-given-as-another-kind-are-named)
  (loop for (kind xml) in '(("connections" "<sst><si><t>KEA</t></si></sst>")
                            ("connections" "<comments><commentList><comment><text><t>KEA</t></text></comment></commentList></comments>")
                            ("connections" "<connections>KEA</connections>")
                            ("sharedStrings" "<comments><commentList><comment><text><t>KEA</t></text></comment></commentList></comments>")
                            ("sharedStrings" "<sst><x><t>KEA</t></x></sst>") ("styles" "<sst><si><t>KEA</t></si></sst>")
                            ("person" "<worksheet><sheetData><row><c><v>KEA</v></c></row></sheetData></worksheet>"))
        for line = (not-shown-line
                    (xlsx-test-note
                     "" (cons "xl/_rels/workbook.xml.rels"
                              (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/~a' Target='a.xml'/></Relationships>"
                                      *ooxml-test-relations* *ooxml-test-types* kind))
                     (cons "xl/a.xml" xml)))
        do (true (uiop:string-prefix-p "xl/a.xml" (or line "")) "~a ~a: ~a" kind xml line)))

(define-test (foreign-words text-on-slides-where-the-reader-takes-none-is-told)
  (flet ((line (shapes) (or (not-shown-line (pptx-words-note (list shapes))) "")))
    (dolist (xml '("<a:p><a:r><a:t>KEA</a:t></a:r></a:p>" "<p:extLst><a:p><a:r><a:t>KEA</a:t></a:r></a:p></p:extLst>"
                   "<p:extLst>KEA</p:extLst>" "<p:sp><p:txBody><a:t>KEA</a:t></p:txBody></p:sp>" "<p:sp><p:txBody><a:p>KEA</a:p></p:txBody></p:sp>"
                   "<p:pic><p:txBody><a:p><a:r><a:t>KEA</a:t></a:r></a:p></p:txBody></p:pic>"
                   "<a:tbl><a:tr><a:p><a:r><a:t>KEA</a:t></a:r></a:p></a:tr></a:tbl>" "<a:tableStyleId>KEA</a:tableStyleId>"
                   "<p:attrName>KEA</p:attrName>" "<mc:AlternateContent><mc:Choice/><mc:Fallback>KEA</mc:Fallback></mc:AlternateContent>"))
      (is string= "ppt/slides/slide1.xml (1 other piece of text)" (line xml) "~a" xml))
    (dolist (xml '("<p:sp><p:txBody><a:p><a:fld><a:t>kea</a:t></a:fld></a:p></p:txBody></p:sp>"
                   "<p:graphicFrame><a:graphic><a:graphicData><a:tbl><a:tblPr><a:tableStyleId>{01234567-89AB-CDEF-0123-456789ABCDEF}</a:tableStyleId></a:tblPr><a:tr><a:tc><a:txBody><a:p><a:r><a:t>kea</a:t></a:r></a:p></a:txBody></a:tc></a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>"
                   "<p:grpSp><p:sp><p:txBody><a:p><a:r><a:t>kea</a:t></a:r></a:p></p:txBody></p:sp></p:grpSp>"
                   "<p:timing><p:attrName>style.visibility</p:attrName><p:attrName>ppt_x</p:attrName></p:timing>"))
      (is string= "" (line xml) "~a" xml))))

(define-test (foreign-words threaded-comments-and-the-pages-own-header-are-read)
  (let ((note (xlsx-test-note
               "<sheets><sheet name='A' sheetId='1' ns5:id='rId1'/></sheets>"
               (cons "xl/_rels/workbook.xml.rels"
                     (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/></Relationships>"
                             *ooxml-test-relations* *ooxml-test-types*))
               (cons "xl/worksheets/_rels/sheet1.xml.rels"
                     (format nil "<Relationships ~a><Relationship Id='rId1' Type='http://schemas.microsoft.com/office/2017/10/relationships/threadedComment' Target='../a.xml'/></Relationships>"
                             *ooxml-test-relations*))
               (cons "xl/a.xml" "<ThreadedComments><threadedComment ref='B7'><text>kea threaded</text></threadedComment></ThreadedComments>")
               (cons "xl/worksheets/sheet1.xml"
                     "<worksheet><sheetData><row><c t='b'><v>true</v></c></row></sheetData><customSheetViews><customSheetView><headerFooter><oddHeader>&amp;Lweka</oddHeader></headerFooter></customSheetView></customSheetViews><headerFooter><oddHeader>&amp;Lmoa</oddHeader></headerFooter></worksheet>"))))
    (note-holds note "kea threaded" "- Header :: left: moa" "| 1 | TRUE |")))
