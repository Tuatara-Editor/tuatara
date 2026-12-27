;;;; lisp/org/office-words.lisp --- The words the formats of office documents have for their values.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; From the schemas of the two standards, ISO/IEC 29500 for Word documents and
;;;; OpenDocument 1.3, and from what Word and LibreOffice write beside them:
;;;; every value that is one of a fixed few. A template made from a document
;;;; keeps a value that is one of these (docx-known.lisp, odt-known.lisp), as it
;;;; can be the name of nobody.

(in-package #:tuatara.defaults)

(defparameter *docx-format-words*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (word (cl-ppcre:all-matches-as-strings "\\S+" "
1024x768 1152x882 1152x900 1280x1024 1600x1200 1800x1440 1920x1200 3ddkshadow 3dlight 544x376 640x480 720x512
800x600 above absolute accent1 accent2 accent3 accent4 accent5 accent6 accentbordercallout1
accentbordercallout2 accentbordercallout3 accentcallout1 accentcallout2 accentcallout3
actionbuttonbackprevious actionbuttonbeginning actionbuttonblank actionbuttondocument actionbuttonend
actionbuttonforwardnext actionbuttonhelp actionbuttonhome actionbuttoninformation actionbuttonmovie
actionbuttonreturn actionbuttonsound activeborder activecaption addressbook administrators after aiueo
aiueofullwidth aliceblue align all allatonce alllines allpages allpts alphalcparenboth alphalcparenr
alphalcperiod alphaucparenboth alphaucparenr alphaucperiod always angle antiquewhite antsblack antsred any
apples appworkspace aqua aquamarine arabic1minus arabic2minus arabicabjad arabicalpha arabicdbperiod
arabicdbplain arabicparenboth arabicparenr arabicperiod arabicplain arc archedscallops around arrow artdeco
atleast atmost auto autoexp autofit autotext autotxt avlst azure b babypacifier babyrattle back background
background1 background2 backwardcompatible bahttext balanced balloons3colors balloonshotair band1horz
band1vert band2horz band2vert bar base basedon baseline basicblackdashes basicblackdots basicblacksquares
basicthinlines basicwhitedashes basicwhitedots basicwhitesquares basicwideinline basicwidemidline
basicwideoutline bats bbplchdr before begin beige below beneathtext bentarrow bentconnector2 bentconnector3
bentconnector4 bentconnector5 bentuparrow bestfit bevel bg bg1 bg2 bi bib birds birdsflight bisque bl black
blackgray blacktextandlines blackwhite blanchedalmond blinkbackground block blockarc blue blueviolet bold
bolder bool bordercallout1 bordercallout2 bordercallout3 bot both bothsides bottom bottom-baseline
bottom-center bottom-center-baseline bottom-margin-area bottom-to-top bottommargin boundingbox boundingcube br
bracepair bracketpair brightroom brown bstr bt-lr btlr btnface btnhighlight btnshadow btntext bullet bullseye
burlywood buttonface cabins cadetblue cakeslice calculated callout callout1 callout2 callout3 can candycorn
canvas captiontext cardinaltext catalog category categoryel celticknotwork center centered centergroup
certificatebanner chainlink champagnebottle char character chartplus chartreuse chartstar chartx
checkedbarblack checkedbarcolor checkered chevron chicago chilly chinesecounting chinesecountingthousand
chineselegalsimplified chocolate chord chosung christmastree circle circlenumdbplain circlenumwdblackplain
circlenumwdwhiteplain circleslines circlesrectangles circulararrow classic classicalwave clean clear clip
clocks cloud cloudcallout clr clsid colon color cols column comma comments compass compresspunctuation
compresspunctuationandjapanesekana confetti confettigrays confettioutline confettistreamers confettiwhite
connector cont content contentlocked context contextual contextualdiscretional contextualhistorical
contextualhistoricaldiscretional continuationnotice continuationseparator continue continuous contrasting
contributors convex coolslant coral corner cornertabs cornertriangles cornflowerblue cornsilk
couponcutoutdashes couponcutoutdots coverpg crazymaze creaturesbutterfly creaturesfish creaturesinsects
creaturesladybug crimson cross crossstitch ctr cube cup curly current currentdate currenttime curved
curvedconnector2 curvedconnector3 curvedconnector4 curvedconnector5 curveddownarrow curvedleftarrow
curvedrightarrow curveduparrow custautotxt custbib custcoverpg custeq custftrs custhdrs custom custom1 custom2
custom3 custom4 custom5 custpgnum custpgnumb custpgnummargins custpgnumt custquickparts custtblofcontents
custtbls custtxtbox custwatermarks cy cyan cycle dark1 dark2 darkblue darkcyan darken darkenless darkgoldenrod
darkgray darkgreen darkgrey darkkhaki darkmagenta darkolivegreen darkorange darkorchid darkred darksalmon
darkseagreen darkslateblue darkslategray darkslategrey darkturquoise darkviolet darkyellow dash dashdndiag
dashdot dashdotdot dashdotdotheavy dashdotheavy dashdotstroked dashed dashedheavy dashedsmall dashheavy
dashhorz dashlong dashlongheavy dashsmallgap dashupdiag dashvert database date datetime dbcolumn dbl dblstrike
dec decagon decimal decimalenclosedcircle decimalenclosedcirclechinese decimalenclosedfullstop
decimalenclosedparen decimalfullwidth decimalfullwidth2 decimalhalfwidth decimalzero decoarch decoarchcolor
decoblocks decorative deeppink deepskyblue def default diagbrick diagcross diagstripe diamond diamondsgray
dimgray dimgrey dirty discretional dist distribute distributeletter distributespace divot dk1 dk2 dkblue
dkcyan dkdndiag dkedge dkgoldenrod dkgray dkgreen dkgrey dkhorz dkkhaki dkmagenta dkolivegreen dkorange
dkorchid dkred dksalmon dkseagreen dkslateblue dkslategray dkslategrey dkturquoise dkupdiag dkvert dkviolet
dndiag docend docparts document1 document2 dodecagon dodgerblue dollartext donotcompress donut dot dotdash
dotdashheavy dotdmnd dotdotdash dotdotdashheavy dotgrid dotted dottedheavy double double-struck doubled
doublediamonds doublewave downarrow downarrowcallout drop dxa ea1chsperiod ea1chsplain ea1chtperiod
ea1chtplain ea1jpnchsdbperiod ea1jpnkorperiod ea1jpnkorplain eachpage eachsect earth1 earth2 earth3 eastasia
eavert eclipsingsquares1 eclipsingsquares2 edit editors eggsblack elbow ellipse ellipseribbon ellipseribbon2
ellipsis email embed emboss emdash end endash envelopes eq error even evenpage everyone exact f false fans fax
filetime film firebrick firecrackers first firstandlastline firstcol firstlineonly firstpage firstrow fixed
flat flood floralwhite flowchartalternateprocess flowchartcollate flowchartconnector flowchartdecision
flowchartdelay flowchartdisplay flowchartdocument flowchartextract flowchartinputoutput
flowchartinternalstorage flowchartmagneticdisk flowchartmagneticdrum flowchartmagnetictape
flowchartmanualinput flowchartmanualoperation flowchartmerge flowchartmultidocument flowchartofflinestorage
flowchartoffpageconnector flowchartonlinestorage flowchartor flowchartpredefinedprocess flowchartpreparation
flowchartprocess flowchartpunchedcard flowchartpunchedtape flowchartsort flowchartsummingjunction
flowchartterminator flowersblockprint flowersdaisies flowersmodern1 flowersmodern2 flowerspansy flowersredrose
flowersroses flowersteacup flowerstiny foldedcorner folhlink followedhyperlink font forestgreen formfld
formletters forms fraktur frame freezing front ftrs fuchsia fullpage funnel gainsboro ganada ge gear6 gear9
gems ghostwhite gingerbreadman glow gold goldenrod gradient gradientactivecaption gradientcenter
gradientinactivecaption gradientradial gradientunscaled gramend gramstart gray grayoutline grayscale graytext
graywhite green greenyellow gregorian gregorianarabic gregorianmefrench gregorianus gregorianxlitenglish
gregorianxlitfrench grey gridlegend gt hairline halfframe handmade1 handmade2 hardedge harsh hash hdrs heart
heartballoon heartgray hearts heavy hebrew hebrew1 hebrew2 hebrew2minus heebiejeebies heptagon hex hexagon
hidden hide highcontrast highkashida highlight highlighttext hijri hindialpha1period hindialphaperiod
hindiconsonants hindicounting hindinumbers hindinumparenr hindinumperiod hindivowels historical
historicaldiscretional hlink holly homeplate honeydew horizontal horizontal-ideographic horizontalscroll horz
horzbrick horzcross horzstripe hotlight hotpink housefunky hqprint htmlinset htmloutset hybridmultilevel
hyperlink hyphen hypnotic i i1 i2 i4 i8 icecreamcones icon ideographdigital ideographenclosedcircle
ideographlegaltraditional ideographtraditional ideographzodiac ideographzodiactraditional ignore in
inactiveborder inactivecaption inactivecaptiontext indent indianred indigo infobk infotext inherit inline
inner-margin-area inset inside insidemargin int inversegray invgray iroha irohafullwidth irregularseal1
irregularseal2 isometricbottomdown isometricbottomup isometricleftdown isometricleftup isometricoffaxis1left
isometricoffaxis1right isometricoffaxis1top isometricoffaxis2left isometricoffaxis2right isometricoffaxis2top
isometricoffaxis3bottom isometricoffaxis3left isometricoffaxis3right isometricoffaxis4bottom
isometricoffaxis4left isometricoffaxis4right isometricrightdown isometricrightup isometrictopdown
isometrictopup italic ivory japan japanesecounting japanesedigitaltenthousand japaneselegal just justify
justlow khaki korea koreancounting koreandigital koreandigital2 koreanlegal l landscape largest lastcol
lastlineonly lastrow lavender lavenderblush lawngreen le left left-margin-area left-to-right leftarrow
leftarrowcallout leftbrace leftbracket leftcirculararrow leftmargin leftrightarrow leftrightarrowcallout
leftrightcirculararrow leftrightribbon leftrightuparrow leftuparrow legacy legacyflat1 legacyflat2 legacyflat3
legacyflat4 legacyharsh1 legacyharsh2 legacyharsh3 legacyharsh4 legacymatte legacymetal legacynormal1
legacynormal2 legacynormal3 legacynormal4 legacyobliquebottom legacyobliquebottomleft legacyobliquebottomright
legacyobliquefront legacyobliqueleft legacyobliqueright legacyobliquetop legacyobliquetopleft
legacyobliquetopright legacyperspectivebottom legacyperspectivebottomleft legacyperspectivebottomright
legacyperspectivefront legacyperspectiveleft legacyperspectiveright legacyperspectivetop
legacyperspectivetopleft legacyperspectivetopright legacyplastic legacywireframe lemonchiffon letter-justify
lg lgcheck lgconfetti lgdash lgdashdot lgdashdotdot lggrid light1 light2 lightblue lightbulb lightcoral
lightcyan lighten lightenless lighter lightgoldenrodyellow lightgray lightgrayscale lightgreen lightgrey
lightning1 lightning2 lightningbolt lightpink lights lightsalmon lightseagreen lightskyblue lightslategray
lightslategrey lightsteelblue lightyellow lime limegreen lin line linear lineinv linen lines linesandchars
lining link long longdash longdashdot longdashdotdot lowerletter lowerroman lowkashida lpstr lpwstr lr lr-tb
lrtb lrtbv lrv lt lt1 lt2 ltblue ltcoral ltcyan ltdndiag ltgoldenrodyellow ltgray ltgreen ltgrey lthorz ltpink
ltr ltsalmon ltseagreen ltskyblue ltslategray ltslategrey ltsteelblue ltupdiag ltvert ltyellow lvlatonce
lvlone magenta mailinglabels major majorascii majorbidi majoreastasia majorhansi mapleleaf maplemuffins
mappins margin maroon marquee marqueetoothed master masterpages match mathdivide mathequal mathminus
mathmultiply mathnotequal mathplus matte med medaquamarine medblue medium mediumaquamarine mediumblue
mediumkashida mediumorchid mediumpurple mediumseagreen mediumslateblue mediumspringgreen mediumturquoise
mediumvioletred medorchid medpurple medseagreen medslateblue medspringgreen medturquoise medvioletred menu
menubar menuhighlight menutext metal middle middle-center middledot midnightblue minor minorascii minorbidi
minoreastasia minorhansi mintcream mistyrose miter moccasin modern mongolianvert monospace moon moons morning
mosaic mult multilevel musicnotes name narhorz narrow narvert native navajowhite navy necell never newdocument
newpage newsection next nextcolumn nextpage nil nobar none nonisoscelestrapezoid norm normal northwest
nosmoking nostrike notbeside notchedrightarrow notfirstpage nothing null num number numberindash numbering
numtab nwcell oblique obliquebottom obliquebottomleft obliquebottomright obliqueleft obliqueright obliquetop
obliquetopleft obliquetopright octagon oddpage off oldlace oldstyle olive olivedrab on oncall one open
opendmnd orange orangered orchid ordinal ordinaltext orgchart orthographicfront outer-margin-area outline
outset outside outsidemargin oval ovals over overflow overlap owners p packages page pagebottom palegoldenrod
palegreen paleturquoise palevioletred palmsblack palmscolor papayawhip paperclips papyrus paragraph parallel
parallelogram partyfavor partyglass pattern pct pct10 pct12 pct15 pct20 pct25 pct30 pct35 pct37 pct40 pct45
pct5 pct50 pct55 pct60 pct62 pct65 pct70 pct75 pct80 pct85 pct87 pct90 pct95 peachpuff pencils pentagon people
peoplehats peoplewaving period perspective perspectiveabove perspectiveaboveleftfacing
perspectiveaboverightfacing perspectivebelow perspectivecontrastingleftfacing
perspectivecontrastingrightfacing perspectivefront perspectiveheroicextremeleftfacing
perspectiveheroicextremerightfacing perspectiveheroicleftfacing perspectiveheroicrightfacing perspectiveleft
perspectiverelaxed perspectiverelaxedmoderately perspectiveright peru pg pgnum pgnumb pgnummargins pgnumt
phclr pie piewedge pink placeholder plaid plaque plaquetabs plastic plum plus poinsettias portrait
postagestamp powder powderblue prev print printer priority proportional ptincategory ptinseries pumpkin1
purple pushpinnote1 pushpinnote2 pyramids pyramidsabove quadarrow quadarrowcallout quadrants r r4 r8 radial
readonly rect red regular relative relaxedinset repeat rest restart reversediagstripe ribbon ribbon2 riblet
right right-margin-area right-to-left rightarrow rightarrowcallout rightbrace rightbracket rightmargin
rightvertical rings rl rlv rnd roman romanlcparenboth romanlcparenr romanlcperiod romanucparenboth
romanucparenr romanucperiod rosybrown round round1rect round2diagrect round2samerect roundrect rows royalblue
rsaaes rsafull rtl rttriangle russianlower russianupper saddlebrown safari saka salmon sandybrown sans-serif
sawtooth sawtoothgray scaredcat screen script scrollbar sdtcontentlocked sdtlocked seagreen seashell seattle
secell sectend segments separate separator series seriesel shadowedsquares shape shapes1 shapes2 sharksteeth
shdw1 shdw10 shdw11 shdw12 shdw13 shdw14 shdw15 shdw16 shdw17 shdw18 shdw19 shdw2 shdw20 shdw3 shdw4 shdw5
shdw6 shdw7 shdw8 shdw9 shimmer shingle shorebirdtracks short shortdash shortdashdot shortdashdotdot shortdot
sib sienna sigma silver single singlelevel skw skyblue skyrocket slateblue slategray slategrey slope sm small
small-caps smcheck smconfetti smgrid smileyface snaptochars sng sngstrike snip1rect snip2diagrect
snip2samerect sniproundrect snow snowflakefancy snowflakes soft softedge softmetal softround solid soliddmnd
sombrero southwest sp space sparkle spellend speller spellstart sphere springgreen sq square squaretabs
stacked standard standardcontextual standardcontextualdiscretional standardcontextualhistorical
standarddiscretional standardhistorical standardhistoricaldiscretional star10 star12 star16 star24 star32
star4 star5 star6 star7 star8 stars stars3d starsblack starsshadowed starstop start static stealth steelblue
straight straightconnector1 stretch-justify strict stripedrightarrow subscript subsup sun sunrise sunset
superscript swcell swirligig swiss swoosharrow sysdash sysdashdot sysdashdotdot sysdot t tab table tabular
tags taiwan taiwanesecounting taiwanesecountingthousand taiwanesedigital tan tb tb-rl tblofcontents tblrv tbls
tbrl tbrlv tbv teal teardrop text text-wrap text1 text2 textarchdown textarchdownpour textarchup
textarchuppour textbutton textbuttonpour textcandown textcanup textcascadedown textcascadeup textchevron
textchevroninverted textcircle textcirclepour textcurvedown textcurveup textdeflate textdeflatebottom
textdeflateinflate textdeflateinflatedeflate textdeflatetop textdoublewave1 textfadedown textfadeleft
textfaderight textfadeup textfit textinflate textinflatebottom textinflatetop textnoshape textplain
textringinside textringoutside textslantdown textslantup textstop texttriangle texttriangleinverted textwave1
textwave2 textwave4 textwrapping thai thaialphaparenboth thaialphaparenr thaialphaperiod thaicounting thaidist
thaidistribute thailetters thainumbers thainumparenboth thainumparenr thainumperiod thick thickbetweenthin
thickbetweenthinlarge thickbetweenthinsmall thickthin thickthinlarge thickthinlargegap thickthinmediumgap
thickthinsmall thickthinsmallgap thindiagcross thindiagstripe thinhorzcross thinhorzstripe
thinreversediagstripe thinthick thinthicklarge thinthicklargegap thinthickmediumgap thinthicksmall
thinthicksmallgap thinthickthinlargegap thinthickthinmediumgap thinthickthinsmallgap thinthin thinvertstripe
thistle threedemboss threedengrave threept through tight tile tl tomato toolbar top top-baseline top-center
top-center-baseline top-margin-area top-to-bottom topandbottom topmargin tornpaper tornpaperblack tr
trackedchanges transitional translucentpowder trapezoid tree trees trellis tri triangle triangle1 triangle2
trianglecircle1 trianglecircle2 triangleparty triangles triple true turquoise twistedlines1 twistedlines2
twopt tx1 tx2 txtbox type typeany ui1 ui2 ui4 ui8 uint underdot underscore undovr undrawn unlocked uparrow
uparrowcallout updiag updownarrow updownarrowcallout upperletter upperroman user uturnarrow variable variant
venn vert vert270 vertical vertical-ideographic verticalscroll vertstripe vietnamesecounting view vine violet
visible warmmatte watermarks wave waveline wavy wavydbl wavydouble wavyheavy wddndiag wdupdiag weave
weavingangles weavingbraid weavingribbon weavingstrips web wedgeellipsecallout wedgerectcallout
wedgeroundrectcallout wheat white whiteflowers whitesmoke wholetable wide window windowframe windowtext
wireframe woodwork wordartvert wordartvertrtl words x xillusions xy y yellow yellowgreen yx yz zanytriangles
preserve zigzag zigzagstitch zx")
                  table)
      (setf (gethash word table) t)))
  "The words the format of Word documents has for its values, in small letters.")

(defparameter *odt-format-words*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (word (cl-ppcre:all-matches-as-strings "\\S+" "
0deg 0grad 0rad above accent accent1 accent2 accent3 accent4 accent5 accent6 all alternate always
angled-connector-line angled-line annotations arc area as-char asian auto auto-create-new-frame automatic
axial background backgroundobjects baseline below bevel biggest bitmap bold boolean border both bottom
bottom-left bottom-right bt-lr buddhist butt capitalize caption category-and-value center chapter char chart
charts circle clip cm collapse collapsing column complex condensed condition content continue continuous
controls crgb currency current curve cut dark1 dark2 dash dash-dot dash-dot-dot dashed date decorative default
direction disc distribute distribute-letter distribute-space document dot dot-dash dot-dashed dot-dot-dash
dotted double double-thin down drawing-page drawings dynamic ellipsoid embed embossed end endnote engraved
evenodd expanded extra extra-condensed extra-expanded filter fine-dashed fix fixed float followed-hyperlink
font-color footnote foreground formula formula-hidden formulas frame frame-content frame-end-margin
frame-start-margin free from-inside from-left from-top ft full gap gengou gradient graphic gregorian greyscale
grid groove hanging hanja hanja_yoil hatch headers hidden hidden-and-protected high hijri horizontal
horizontal-on-even horizontal-on-odd hsl html hyperlink icon ideograph-alpha ignore image inch index inner
inset inside inter-character italic iterative jewish justify km label-alignment label-width-and-position
landscape language latin layout left left-outside letters light1 light2 line line-height linear lines list
listtab long long-dash low lowercase lr lr-tb ltr m margins measurelines medium mi middle mirrored miter mm
modern mono name name-and-extension new newline next no-limit no-repeat no-wrap nohref non-primitive none
nonzero normal nothing number number-all-superior number-and-name number-no-superior object objectBoundingBox
objects oblique once-concurrent once-successive onLoad onRequest outer outset outside pad page page-content
page-content-bottom page-content-top page-end-margin page-start-margin palette paragraph paragraph-content
paragraph-end-margin paragraph-start-margin parallel path pc percentage plain-number plain-number-and-name
portrait position presentation preserve preset previous print-view printer protected pt quartile radial rect
rectangle rectangular reflect repeat replace rgb ridge right right-outside rl rl-tb ROC roman round row ruby
run-through scale scale-min scheme screen script scroll section segments semi-condensed semi-expanded
separating separator shape short shrink-to-fit simple single size skip-white-space slide small-caps solid
space spread square standard start straight-line stretch strict string sub super swiss system table table-cell
table-column table-row tb tb-lr tb-rl text text-box theme thick thin thumbnail time title top top-left
top-right transparent triple ttb ultra-condensed ultra-expanded unit up uppercase value value-type variable
vertical visible watermark wave word wrap x-symbol zero-values")
                  table)
      (setf (gethash word table) t)))
  "The words the format of OpenDocument texts has for its values.")

(defparameter *office-language*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\A(?:none|zxx|x-none|[a-z]{2,3}|[A-Z]{2}|"
                        "(?:[a-z]{2,3}-)?(?:Latn|Cyrl|Grek|Arab|Hebr|Hans|Hant|Jpan|Kore|Deva|Thai)(?:-[A-Z]{2})?|"
                        "[a-z]{2,3}-(?:[A-Z]{2}|\\d{3})(?:-(?:\\d{4}|valencia))?)\\z"))
  "Matches the code of a language, a country or a script, alone or together.")

(defparameter *office-style-words*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (word (cl-ppcre:all-matches-as-strings "\\S+" "
a0 a4 abstract accent acronym address addressee alphabetical anchor and annex annotation appendix area arrow
article authorities authority balloon bibliography block blue body book bottom bullet bullets caption chapter
character characters citation cite classic clause closing code colorful colourful column columns comment
complimentary cont contemporary contents continue cover covers custom dark dashed date default definition
dimension document double drawing drawings e effects elegant emphasis end ending endnote endnotes entry
envelope equation equations even fancy figure figures fill filled first followed followedhyperlink
followedhyperlinked font footer footnote footnotes form formula frame frames graphic graphics green grid
gutter hanging hashtag header heading headings horizontal html hybrid hyperlink illustration indent index
intense internet item keyboard label labels landscape large left legal light line lines link links list macro
mail main map margin marginalia margins markers medium mention message mirror mirrored multilevel next no
normal note notes number numbered numbering object objects odd of ole outline page pages paragraph part
picture placeholder plain preformatted professional quotation quotations quote red reference return revision
right rubies salutation sample schedule section sender separator shading shadow shape shapes signature simple
small smart source space spacing standard start stop strikethrough strong style subject subscript subsection
subtitle subtle superscript symbol symbols tab table teletype text textbox theme title toa toc top typewriter
unresolved user variable visited watermark watermarks web with without yellow")
                  table)
      (setf (gethash word table) t)))
  "The words the names of the styles Word and LibreOffice have themselves are
made of, in small letters.")

(defun office-made-of-p (part value)
  "True when VALUE is nothing but one match after another of PART, a regular
expression, however long it is. O(VALUE)."
  (string= "" (cl-ppcre:regex-replace-all part value "")))

(defun office-own-style-p (name)
  "True when NAME, that of a style or of a part of a document's numbering, is
made of words Word or LibreOffice name theirs by, or is one an office program
made up: Heading 1, Table Contents, P12, Table3.A1. One with a long number
\(*OFFICE-LONG-NUMBER*) and no such beginning may be a person's."
  (or (cl-ppcre:scan
       (concatenate 'string "\\A(?!.*\\d{6})(?:P|T|L|N|M?fr|M?gr|M?P|M?T|pr|ce|co|ro|ta|dp|MPL|Mpm|Mdp|Table|Tabl|Sect|"
                    "RTF_Num|WW8Num|WWNum|List|Style|Graphics)[\\d_]+(?:\\.[A-Z]{0,2}\\d*|z\\d+)?(?:P\\d+){0,20}\\z")
       name)
      (and (not (cl-ppcre:scan *office-long-number* name))
           (every (lambda (word) (gethash (string-downcase word) *office-style-words*))
                  ;; ListBullet is List Bullet
                  (cl-ppcre:all-matches-as-strings "[^\\W\\d_]+"
                                                   (cl-ppcre:regex-replace-all "(?<=[a-z])(?=[A-Z])" name " "))))))

(defparameter *office-font-looks*
  (cl-ppcre:create-scanner
   (concatenate 'string "(?i)(?<![a-z])(?:regular|normal|standard|roman|book|text|display|caption|bold|italic|oblique|"
                        "slanted|inclined|thin|hairline|(?:extra|ultra|semi|demi)?[ -]?(?:light|bold|black|condensed|"
                        "expanded)|medium|heavy|narrow|wide|expanded|mono|fett|kursiv|halbfett|w?[1-9]00)(?![a-z])|"
                        "[ -]+"))
  "Matches a word fonts have for one of their looks.")

(defun office-font-look-p (name)
  "True when NAME, what a font calls one of its looks, is made of the words fonts have for them: Bold Italic."
  (office-made-of-p *office-font-looks* (cl-ppcre:regex-replace-all "(?<=[a-z])(?=[A-Z])" name " ")))
