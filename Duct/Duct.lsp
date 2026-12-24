;;; DUCT - rectangular plan routing. All geometry in WCS XY.
;;; Drawing units are saved in an XRecord. Sizes stay in input units until geometry creation.
;;; --- Units, prompts, and user settings ---
(setq hd:units '(("MM" 1.0 4) ("Cm" 10.0 5) ("MEters" 1000.0 6)
                 ("Inches" 25.4 1) ("Feet" 304.8 2)))
(defun hd:factor (u) (cadr (assoc u hd:units)))
(defun hd:choice (msg keys def / val)
  (initget (if def 0 1) keys)
  (setq val (getkword (strcat "\n" msg (if def (strcat " <" def ">") "") ": ")))
  (if val val def))
(defun hd:number (msg def / val)
  (initget 6)
  (setq val (getreal (strcat "\n" msg " <" (rtos def 2 4) ">: ")))
  (if val val def))
;;; Style fields: ID, name, unit, decimals, ACI (0 = ByLayer), angle,
;;; labels, airflow line, text %, trim zeros, custom suffix, L/s per custom unit,
;;; fixed height in physical mm (zero keeps the width-based scale).
;;; All stored airflows remain in CFM. Volumetric conversion only.
(setq hd:rates
 (list '("CFM" 0.4719474432) '("L/s" 1.0) '("m^3/s" 1000.0)
       (list "m^3/h" (/ 1000.0 3600.0)) (list "m^3/min" (/ 1000.0 60.0))
       (list "L/min" (/ 1.0 60.0)) (list "L/h" (/ 1.0 3600.0))
       '("ft^3/s" 28.316846592) (list "ft^3/h" (/ 28.316846592 3600.0))
       '("US gal/min" 0.0630901964) (list "Imp gal/min" (/ 4.54609 60.0))
       '("mL/s" 0.001) '("Custom" 1.0)))
(setq hd:stock '((1 "Standard" "CFM" 2 8 60.0 1 1 100.0 1 "unit" 1.0 0.0)
                 (2 "Metric - L/s" "L/s" 2 8 60.0 1 1 100.0 1 "unit" 1.0 0.0)
                 (3 "Metric - m^3/s" "m^3/s" 4 8 60.0 1 1 100.0 1 "unit" 1.0 0.0)
                 (4 "Metric - m^3/h" "m^3/h" 2 8 60.0 1 1 100.0 1 "unit" 1.0 0.0)))
(defun hd:style-data (/ src data styles row)
  (setq src (dictsearch (namedobjdict) "HD_DUCT_STYLES_1")
        data (member (assoc 90 src) src))
  (if data
    (progn
      (setq hd:current (cdar data) hd:nextid (cdadr data) data (cddr data))
      (while (>= (length data) 12)
        (setq row nil)
        (repeat 12 (setq row (cons (cdar data) row) data (cdr data)))
        ;; Old records go directly to the next integer style ID.
        (if (and data (= 40 (caar data)))
          (setq row (cons (cdar data) row) data (cdr data))
          (setq row (cons 0.0 row)))
        (setq styles (cons (reverse row) styles)))))
  (if (assoc hd:current styles) (setq hd:styles (reverse styles))
    (setq hd:current 1 hd:nextid 5 hd:styles hd:stock)))
(defun hd:style-save (/ src header fields row)
  (setq src (dictsearch (namedobjdict) "HD_DUCT_STYLES_1")
        fields (list (cons 90 hd:current) (cons 90 hd:nextid)))
  (foreach row hd:styles
    (setq fields (append fields (mapcar 'cons '(90 1 1 90 90 40 90 90 40 90 1 40 40) row))))
  (if src
    (progn
      (while (and src (/= 90 (caar src))) (setq header (cons (car src) header) src (cdr src)))
      (entmod (append (reverse header) fields)))
    (dictadd (namedobjdict) "HD_DUCT_STYLES_1"
      (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1)) fields)))))
(defun hd:style-use (style)
  (setq hd:sty style hd:taper (nth 5 style) hd:labels (if (= 1 (nth 6 style)) "Yes" "No")))
(defun hd:style-tag (tag / n)
  (setq n (length tag))
  (if (and (>= n 23) (equal "DTS1" (nth (- n 3) tag))) (last tag)))
;; Keep saved keys stable. Dialogs and prompts need literal characters.
(defun hd:ui-unit (txt / pos)
  (while (setq pos (vl-string-search "^3" txt))
    (setq txt (vl-string-subst (chr 179) "^3" txt)))
  txt)
(defun hd:style-name (row) (hd:ui-unit (cadr row)))
(defun hd:raw-rate ()
  (cond ((not hd:sty) "CFM") ((= "Custom" (nth 2 hd:sty)) (nth 10 hd:sty)) (T (nth 2 hd:sty))))
(defun hd:rate-label () (hd:ui-unit (hd:raw-rate)))
(defun hd:rate-factor ()
  (cond ((not hd:sty) 1.0)
        ((= "Custom" (nth 2 hd:sty)) (/ 0.4719474432 (nth 11 hd:sty)))
        (T (/ 0.4719474432 (cadr (assoc (nth 2 hd:sty) hd:rates))))))
(defun hd:flow-string (cfm / num places txt dot)
  (setq num (* cfm (hd:rate-factor)) places (if hd:sty (nth 3 hd:sty) 6)
        txt (rtos num 2 places))
  (if (and (> num 0.0) (equal (atof txt) 0.0)) (setq txt (rtos num 2 8)))
  (setq dot (vl-string-search "." txt))
  (cond
    ((or (not hd:sty) (= 1 (nth 9 hd:sty)))
     (if dot (setq txt (vl-string-right-trim "." (vl-string-right-trim "0" txt)))))
    ((> places 0)
     (if (null dot) (setq dot (strlen txt) txt (strcat txt ".")))
     (while (< (strlen txt) (+ dot 1 places)) (setq txt (strcat txt "0")))))
  (if (= "." (substr txt 1 1)) (setq txt (strcat "0" txt)))
  (strcat txt " " (if hd:for-text (hd:raw-rate) (hd:rate-label))))
(defun hd:air (def / input)
  (initget (if def 6 7))
  (setq input (getreal (strcat "\nAirflow (" (hd:rate-label) ")"
                   (if def (strcat " <" (hd:flow-string def) ">") "") ": ")))
  (if input (/ input (hd:rate-factor)) def))

(defun hd:dialog-source () '(
"manager : dialog {"
" label = \"Duct Style Manager\";"
" : text { key=\"current\"; width=72; }"
" : row {"
" : boxed_column { label=\"Styles\"; : list_box { key=\"names\"; width=25; height=13; } }"
" : boxed_column { label = \"Preview\";"
": image { key = \"sample\"; width = 43; height = 9; color = 0; }"
": text {key=\"readout\";width=43;alignment=center;}"
": text {key=\"summary\";width=43;}"
"}"
" : column {"
" : button {label=\"Set Current\";key=\"b0\";width=18;}"
": button {label=\"New...\";key=\"b1\";width=18;}"
": button {label=\"Modify...\";key=\"b2\";width=18;}"
": button {label=\"Rename...\";key=\"b3\";width=18;}"
": button {label=\"Delete\";key=\"b4\";width=18;}"
": button {label=\"Apply to ducts...\";key=\"b5\";width=18;}"
" spacer;"
" }"
" }"
" : text {key=\"msg\";width=88;}"
" : row { spacer; : button { label=\"Save and Close\"; key=\"accept\"; is_default=true; fixed_width=true; }"
" : button { label=\"Cancel\"; key=\"cancel\"; is_cancel=true; fixed_width=true; }}"
"}"
"naming : dialog {"
" label=\"Duct Style Name\";"
" : edit_box { key=\"name\"; label=\"Name\"; edit_width=38; }"
" : text {key=\"msg\"; width=48;}"
" ok_cancel;"
"}"
"page0 : dialog {"
" label=\"Modify Duct Style\";"
" : text {key=\"stylename\";width=75;}"
" : row { : button {label=\"Airflow\";key=\"tab0\";width=17;}"
": button {label=\"Annotation\";key=\"tab1\";width=17;}"
": button {label=\"Insulation\";key=\"tab2\";width=17;}"
": button {label=\"Fittings\";key=\"tab3\";width=17;} }"
" : row {"
" : boxed_column { label=\"Airflow\"; width=42;"
" : popup_list { label = \"Airflow unit\"; key = \"unit\"; width = 36; }"
": popup_list { label = \"Decimal places\"; key = \"digits\"; }"
": toggle { label = \"Trim trailing zeros\"; key = \"trim\"; }"
": boxed_column {label = \"Custom volumetric unit\";"
": edit_box { label = \"Symbol\"; key = \"suffix\"; edit_width = 15; }"
": edit_box { label = \"L/s per unit\"; key = \"factor\"; edit_width = 15; }"
"}"
" spacer;"
" }"
" : boxed_column { label = \"Preview\";"
": image { key = \"sample\"; width = 43; height = 9; color = 0; }"
": text {key=\"readout\";width=43;alignment=center;}"
": text {key=\"summary\";width=43;}"
"}"
" }"
" : text {key=\"msg\";width=80;}"
" ok_cancel;"
"}"
"page1 : dialog {"
" label=\"Modify Duct Style\";"
" : text {key=\"stylename\";width=75;}"
" : row { : button {label=\"Airflow\";key=\"tab0\";width=17;}"
": button {label=\"Annotation\";key=\"tab1\";width=17;}"
": button {label=\"Insulation\";key=\"tab2\";width=17;}"
": button {label=\"Fittings\";key=\"tab3\";width=17;} }"
" : row {"
" : boxed_column { label=\"Annotation\"; width=42;"
" : toggle { label = \"Show duct sizes\"; key = \"labels\"; }"
": toggle { label = \"Show airflow below size\"; key = \"air\"; }"
": popup_list { label = \"Text height\"; key = \"sizing\"; width = 40; }"
": edit_box { label = \"Auto scale (%)\"; key = \"scale\"; edit_width = 12; }"
": row { : edit_box { label = \"Fixed height\"; key = \"fixedval\"; edit_width = 12; }"
": text { key = \"lengthunit\"; width = 7; fixed_width = true; } }"
": text { key = \"heightinfo\"; width = 40; }"
" spacer;"
" }"
" : boxed_column { label = \"Preview\";"
": image { key = \"sample\"; width = 43; height = 9; color = 0; }"
": text {key=\"readout\";width=43;alignment=center;}"
": text {key=\"summary\";width=43;}"
"}"
" }"
" : text {key=\"msg\";width=80;}"
" ok_cancel;"
"}"
"page2 : dialog {"
" label=\"Modify Duct Style\";"
" : text {key=\"stylename\";width=75;}"
" : row { : button {label=\"Airflow\";key=\"tab0\";width=17;}"
": button {label=\"Annotation\";key=\"tab1\";width=17;}"
": button {label=\"Insulation\";key=\"tab2\";width=17;}"
": button {label=\"Fittings\";key=\"tab3\";width=17;} }"
" : row {"
" : boxed_column { label=\"Insulation\"; width=42;"
" : row { : edit_box { label = \"Color index\"; key = \"color\"; edit_width = 7; }"
": image {key = \"chip\"; width = 6; height = 1.5; color = 8;}"
": button {key = \"pick\"; label = \"Select color...\"; } }"
": text { label = \"Use ACI 1 to 255, or 0 for ByLayer.\"; }"
": text { label = \"Default gray is 8.\"; }"
": text { label = \"Set local thickness with DTI.\"; }"
" spacer;"
" }"
" : boxed_column { label = \"Preview\";"
": image { key = \"sample\"; width = 43; height = 9; color = 0; }"
": text {key=\"readout\";width=43;alignment=center;}"
": text {key=\"summary\";width=43;}"
"}"
" }"
" : text {key=\"msg\";width=80;}"
" ok_cancel;"
"}"
"page3 : dialog {"
" label=\"Modify Duct Style\";"
" : text {key=\"stylename\";width=75;}"
" : row { : button {label=\"Airflow\";key=\"tab0\";width=17;}"
": button {label=\"Annotation\";key=\"tab1\";width=17;}"
": button {label=\"Insulation\";key=\"tab2\";width=17;}"
": button {label=\"Fittings\";key=\"tab3\";width=17;} }"
" : row {"
" : boxed_column { label=\"Fittings\"; width=42;"
" : edit_box { label = \"Reducer angle (degrees)\"; key = \"angle\"; edit_width = 9; }"
": text { label = \"Measured from the seam, 60 to below 90.\"; }"
": text { label = \"Updates reducers using the default.\"; }"
": text { label = \"Use DTA to edit an existing reducer.\"; }"
" spacer;"
" }"
" : boxed_column { label = \"Preview\";"
": image { key = \"sample\"; width = 43; height = 9; color = 0; }"
": text {key=\"readout\";width=43;alignment=center;}"
": text {key=\"summary\";width=43;}"
"}"
" }"
" : text {key=\"msg\";width=80;}"
" ok_cancel;"
"}"
))
(defun hd:chg (n value rows)
  (if (= n 0) (cons value (cdr rows)) (cons (car rows) (hd:chg (1- n) value (cdr rows)))))
(defun hd:list-fill (key names selected / item)
  (start_list key)
  (foreach item names (add_list item))
  (end_list)
  (set_tile key (itoa selected)))
(defun hd:preview (hd:sty / w h col shift s p q x y z txt rad)
  (setq w (dimx_tile "sample") h (dimy_tile "sample")
        col (nth 4 hd:sty) shift (fix (* w 0.42)))
  (if (= 0 col) (setq col 8))
  (setq x (fix (* h 0.25)) y (fix (* h 0.36)) rad (* pi (/ (nth 5 hd:sty) 180.0))
        z (min (- w 25) (+ shift (fix (* (- y x) (/ (sin rad) (cos rad)))))))
  (start_image "sample")
  (fill_image 0 0 w h 0)
  (foreach s '(0 1)
    (setq p (if (= s 0) x (- h x)) q (if (= s 0) y (- h y)))
    (vector_image 9 p shift p 4)
    (vector_image shift p z q 2)
    (vector_image z q (- w 9) q 4)
    (setq p (+ p (if (= s 0) -7 7)) q (+ q (if (= s 0) -7 7)))
    (vector_image 9 p shift p col)
    (vector_image shift p z q col)
    (vector_image z q (- w 9) q col))
  (vector_image shift x shift (- h x) 2)
  (vector_image z y z (- h y) 2)
  (end_image)
  (setq txt (if (= (nth 6 hd:sty) 0) "Labels off"
              (strcat "600x300" (if (= 1 (nth 7 hd:sty)) (strcat "    " (hd:flow-string 1000.0)) ""))))
  (set_tile "readout" txt)
  (set_tile "summary" (strcat "Insulation " (if (= (nth 4 hd:sty) 0) "ByLayer" (strcat "ACI " (itoa col)))
                       "    Reducer " (rtos (nth 5 hd:sty) 2 2) " deg"))
  (if (equal hd:page 2)
    (progn (start_image "chip") (fill_image 0 0 (dimx_tile "chip") (dimy_tile "chip") col) (end_image))))
(defun hd:warn (msg) (set_tile "msg" msg) nil)
(defun hd:valid-name (/ name other row)
  (setq name (vl-string-trim " " (get_tile "name")))
  (foreach row hd:styles
    (if (and (= (strcase (hd:ui-unit name)) (strcase (hd:style-name row))) (/= hd:nameid (car row))) (setq other T)))
  (cond ((or (= name "") (> (strlen name) 40)) (hd:warn "Use 1 to 40 characters."))
        (other (hd:warn "This style name already exists."))
        (T (setq hd:newname name) (done_dialog 1))))
(defun hd:name-dialog (hd:nameid initial / hd:newname)
  (if (new_dialog "naming" hd:dlg)
    (progn
      (set_tile "name" initial) (mode_tile "name" 2) (mode_tile "name" 3)
      (action_tile "accept" "(hd:valid-name)")
      (action_tile "cancel" "(done_dialog 0)")
      (if (= 1 (start_dialog)) hd:newname))))
(defun hd:field (key n) (set_tile key (itoa (nth n hd:draft))))
(defun hd:custom-toggle (/ mode)
  (setq mode (if (= "Custom" (car (nth (atoi (get_tile "unit")) hd:rates))) 0 1))
  (mode_tile "suffix" mode) (mode_tile "factor" mode))
(defun hd:parse-num (key / v)
  (setq v (vl-string-trim " " (get_tile key)))
  (if (and (/= v "") (not (wcmatch v "*[~0-9.]*"))) (distof v 2)))
(defun hd:height-mode (/ fixed)
  (setq fixed (= "1" (get_tile "sizing")))
  (mode_tile "scale" (if fixed 1 0))
  (mode_tile "fixedval" (if fixed 0 1))
  (set_tile "heightinfo" (if fixed "Same height for every duct width." "Height follows the duct width."))
  fixed)
(defun hd:take-page (/ unit v suffix ok fixed)
  (setq ok T)
  (set_tile "msg" "")
  (cond
    ((= hd:page 0)
     (hd:custom-toggle)
     (setq unit (car (nth (atoi (get_tile "unit")) hd:rates))
           suffix (vl-string-trim " " (get_tile "suffix")) v (hd:parse-num "factor"))
     (if (and (= unit "Custom")
              (or (null v) (<= v 0.0) (= suffix "") (> (strlen suffix) 15)))
       (setq ok (hd:warn "Enter a symbol (1-15 characters) and a positive L/s factor."))
       (progn
         (setq hd:draft (hd:chg 2 unit hd:draft)
               hd:draft (hd:chg 3 (atoi (get_tile "digits")) hd:draft)
               hd:draft (hd:chg 9 (atoi (get_tile "trim")) hd:draft))
         (if (= unit "Custom")
           (setq hd:draft (hd:chg 10 (if (= suffix (hd:ui-unit (nth 10 hd:draft))) (nth 10 hd:draft) suffix) hd:draft) hd:draft (hd:chg 11 v hd:draft))))))
    ((= hd:page 1)
     (setq fixed (hd:height-mode)
           v (hd:parse-num (if fixed "fixedval" "scale")))
     (if (and v (if fixed (> v 0.0) (and (>= v 10.0) (<= v 500.0))))
       (setq hd:draft (hd:chg 6 (atoi (get_tile "labels")) hd:draft)
             hd:draft (hd:chg 7 (atoi (get_tile "air")) hd:draft)
             hd:draft (if fixed hd:draft (hd:chg 8 v hd:draft))
             hd:draft (hd:chg 12 (if fixed (* v (hd:factor hd:unit)) 0.0) hd:draft))
       (setq ok (hd:warn (if fixed "Enter a positive text height." "Text scale must be 10 to 500 percent.")))))
    ((= hd:page 2)
     (setq v (hd:parse-num "color"))
     (if (and v (= v (fix v)) (>= v 0) (<= v 255))
       (setq hd:draft (hd:chg 4 (fix v) hd:draft))
       (setq ok (hd:warn "Use a whole color index from 0 to 255."))))
    (T
     (setq v (hd:parse-num "angle"))
     (if (and v (>= v 60.0) (< v 90.0))
       (setq hd:draft (hd:chg 5 v hd:draft))
       (setq ok (hd:warn "Enter at least 60 and less than 90 degrees.")))))
  (if ok (hd:preview hd:draft))
  ok)
(defun hd:edit-dialog (hd:draft / hd:page rc i keys key clr)
  (setq hd:page 0 rc 10)
  (while (>= rc 10)
    (if (not (new_dialog (strcat "page" (itoa hd:page)) hd:dlg)) (setq rc 0)
      (progn
        (set_tile "stylename" (strcat "Style    " (hd:style-name hd:draft)))
        (setq i 0)
        (repeat 4
          (setq key (strcat "tab" (itoa i)))
          (action_tile key (strcat "(if (hd:take-page) (done_dialog " (itoa (+ i 10)) "))"))
          (if (= hd:page i) (mode_tile key 1))
          (setq i (1+ i)))
        (cond
          ((= hd:page 0)
           (hd:list-fill "unit" (mapcar 'hd:ui-unit (mapcar 'car hd:rates)) (vl-position (nth 2 hd:draft) (mapcar 'car hd:rates)))
           (hd:list-fill "digits" '("0" "1" "2" "3" "4" "5" "6") (nth 3 hd:draft))
           (hd:field "trim" 9)
           (set_tile "suffix" (hd:ui-unit (nth 10 hd:draft)))
           (set_tile "factor" (rtos (nth 11 hd:draft) 2 8))
           (hd:custom-toggle)
           (setq keys '("unit" "digits" "trim" "suffix" "factor")))
          ((= hd:page 1)
           (hd:field "labels" 6) (hd:field "air" 7)
           (set_tile "scale" (rtos (nth 8 hd:draft) 2 4))
           (hd:list-fill "sizing" '("Automatic by duct width" "Fixed for all widths") (if (> (nth 12 hd:draft) 0.0) 1 0))
           (set_tile "lengthunit" hd:unit)
           (set_tile "fixedval" (rtos (/ (if (> (nth 12 hd:draft) 0.0) (nth 12 hd:draft) 50.0) (hd:factor hd:unit)) 2 8))
           (hd:height-mode)
           (setq keys '("labels" "air" "scale" "sizing" "fixedval")))
          ((= hd:page 2)
           (hd:field "color" 4)
           (action_tile "pick" "(done_dialog 20)")
           (setq keys '("color")))
          (T (set_tile "angle" (rtos (nth 5 hd:draft) 2 6)) (setq keys '("angle"))))
        (foreach key keys (action_tile key "(hd:take-page)"))
        (hd:preview hd:draft)
        (action_tile "accept" "(if (hd:take-page) (done_dialog 1))")
        (action_tile "cancel" "(done_dialog 0)")
        (setq rc (start_dialog))
        (cond
          ((= rc 20)
           (setq clr (acad_colordlg (max 1 (nth 4 hd:draft)) nil))
           (if clr (setq hd:draft (hd:chg 4 clr hd:draft))))
          ((>= rc 10) (setq hd:page (- rc 10)))))))
  (if (= rc 1) hd:draft))

(defun hd:used-styles (/ ss i tag ids key lastkey id)
  (if (setq ss (ssget "_X" '((-3 ("HD_ROUTE2")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq tag (hd:raw (entget (ssname ss i) '("HD_ROUTE2"))) i (1+ i) key (cdar tag))
        (if (and tag (not (equal key lastkey)))
          (progn
            (setq lastkey key id (hd:style-tag (hd:unpack tag)))
            (if (and id (not (member id ids))) (setq ids (cons id ids))))))))
  ids)
(defun hd:show-style (pos)
  (setq hd:sel pos hd:item (nth pos hd:styles))
  (set_tile "current" (strcat "Current duct style    " (hd:style-name (assoc hd:current hd:styles))))
  (mode_tile "b0" (if (= hd:current (car hd:item)) 1 0))
  (mode_tile "b4" (if (or (= hd:current (car hd:item)) (= 1 (car hd:item)) (member (car hd:item) hd:usedids)) 1 0))
  (set_tile "msg" (if (= hd:current (car hd:item))
    "Modify > OK saves pending styles and updates linked ducts in this space."
    "Set Current affects new ducts. Apply to ducts prompts for networks."))
  (hd:preview hd:item))
(defun hd:manager (/ hd:sel hd:item hd:usedids hd:page rc i newname draft)
  (setq hd:sel (vl-position (assoc hd:current hd:styles) hd:styles)
        hd:usedids (hd:used-styles) rc 10)
  (while (>= rc 10)
    (if (not (new_dialog "manager" hd:dlg)) (setq rc 0)
      (progn
        (hd:list-fill "names" (mapcar 'hd:style-name hd:styles) hd:sel)
        (hd:show-style hd:sel)
        (action_tile "names" "(hd:show-style (atoi $value)) (if (= $reason 4) (done_dialog 12))")
        (setq i 0)
        (repeat 6
          (action_tile (strcat "b" (itoa i)) (strcat "(done_dialog " (itoa (if (= i 5) 2 (+ 10 i))) ")"))
          (setq i (1+ i)))
        (action_tile "accept" "(done_dialog 1)") (action_tile "cancel" "(done_dialog 0)")
        (setq rc (start_dialog))
        (cond
          ((= rc 10) (setq hd:current (car hd:item)))
          ((= rc 11)
           (if (and (setq newname (hd:name-dialog -1 ""))
                    (setq draft (hd:edit-dialog (cons hd:nextid (cons newname (cddr hd:item))))))
             (setq hd:sel (length hd:styles) hd:styles (append hd:styles (list draft)) hd:nextid (1+ hd:nextid))))
          ((= rc 12)
           (if (setq draft (hd:edit-dialog hd:item))
             (progn
               (setq hd:styles (subst draft hd:item hd:styles))
               ;; Exit through the existing Save and Close path after active-style OK.
               (if (= hd:current (car hd:item)) (setq rc 1)))))
          ((= rc 13)
           (if (setq newname (hd:name-dialog (car hd:item) (hd:style-name hd:item)))
             (setq hd:styles (subst (hd:chg 1 newname hd:item) hd:item hd:styles))))
          ((= rc 14) (setq hd:styles (vl-remove hd:item hd:styles) hd:sel 0))))))
  (if (> rc 0) (list rc (car hd:item))))
(defun hd:restyle (tag target / hd:sty hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels result)
  (if (and (hd:fetch tag) (hd:layers))
    (progn
      (hd:style-use target)
      ;; Tag 14 is the previous network default. Preserve individual DTA/grip angles.
      (setq hd:records
        (mapcar '(lambda (rec)
                   (if (equal (nth 7 rec) (nth 14 tag) 1e-8)
                     (hd:angle-rec rec hd:taper) rec))
                hd:base)
            result (vl-catch-all-apply 'hd:render nil))
      (if (or (vl-catch-all-error-p result) (not result) hd:failed)
        (progn (hd:restore) nil) T))))
;; Commands that rebuild several networks share one index. Reverse traversal
;; preserves selection order within each network. Most members are contiguous.
(defun hd:network-index (/ ss i obj raw key entry groups)
  (if (setq ss (ssget "_X" (list (cons 410 (hd:space)) '(-3 ("HD_ROUTE2")))))
    (repeat (setq i (sslength ss))
      (setq obj (ssname ss (setq i (1- i))))
      (if (setq raw (hd:raw (entget obj '("HD_ROUTE2"))))
        (progn
          (setq key (cdar raw))
          (cond
            ((equal key (caar groups))
             (setq groups (cons (cons key (cons obj (cdar groups))) (cdr groups))))
            ((setq entry (assoc key groups))
             (setq groups (subst (cons key (cons obj (cdr entry))) entry groups)))
            (T (setq groups (cons (list key obj) groups))))))))
  groups)
(defun hd:apply-styles (picked target changed / i tag selected id style ok bad entry hd:batches)
  (setq ok 0 bad 0)
  (if picked
    (progn
      (setq i 0)
      (repeat (sslength picked)
        (setq tag (hd:read (ssname picked i)) i (1+ i))
        (if tag (setq selected (cons (car tag) selected))))))
  (if (and (or selected changed) (setq hd:batches (hd:network-index)))
    (progn
      (foreach entry hd:batches
        (setq tag (hd:read (cadr entry))
              id (hd:style-tag tag)
              style (cond ((member (car entry) selected) target)
                          ((member id changed) (assoc id hd:styles))))
        (if style
          (if (hd:restyle tag style) (setq ok (1+ ok)) (setq bad (1+ bad)))))
      (prompt (strcat "\nUpdated networks: " (itoa ok) ". Skipped: " (itoa bad) ".")))))
(defun hd:close-ui ()
  (if hd:out (progn (close hd:out) (setq hd:out nil)))
  (if (and hd:dlg (> hd:dlg 0)) (progn (unload_dialog hd:dlg) (setq hd:dlg nil)))
  (if (and hd:file (findfile hd:file)) (vl-file-delete hd:file)))
(defun c:DUCTSET (/ *error* hd:file hd:out hd:dlg hd:group hd:styles hd:current hd:nextid old answer row changed picked target line)
  (defun *error* (msg)
    (hd:close-ui)
    (if hd:group (hd:end-on-cancel))
    (prompt (strcat "\nDuct styles: " msg)) (princ))
  (hd:setup)
  (setq old hd:styles hd:file (vl-filename-mktemp "DuctStyles" nil ".dcl") hd:out (open hd:file "w"))
  (foreach line (hd:dialog-source) (write-line line hd:out))
  (close hd:out) (setq hd:out nil hd:dlg (load_dialog hd:file))
  (if (> hd:dlg 0) (setq answer (hd:manager)) (prompt "\nCannot load Duct Style Manager."))
  (hd:close-ui)
  (if answer
    (progn
      (setq target (assoc (cadr answer) hd:styles))
      (if (= (car answer) 2)
        (progn
          (prompt (strcat "\nSelect ducts to apply " (hd:style-name target) " to their whole networks: "))
          (setq picked (ssget '((-3 ("HD_ROUTE2")))))))
      (foreach row old
        (if (not (equal (cddr row) (cddr (assoc (car row) hd:styles))))
          (setq changed (cons (car row) changed))))
      (if (= 1 (logand 9 (getvar "UNDOCTL")))
        (progn (command "_.UNDO" "_Begin") (setq hd:group T)))
      (if (hd:style-save)
        (progn
          (hd:apply-styles picked target changed)
          (hd:setup)
          (prompt (strcat "\nCurrent duct style: " (hd:style-name hd:sty) ". Airflow: " (hd:rate-label) ".")))
        (prompt "\nCould not save duct styles."))
      (if hd:group (progn (command "_.UNDO" "_End") (setq hd:group nil)))))
  (princ))

(defun hd:scale-size (sz ratio)
  (append (list (* (car sz) ratio) (* (cadr sz) ratio)) (cddr sz)))
(defun hd:dims (sz)
  (list (hd:number (strcat "Width (" hd:unit ")") (car sz))
        (hd:number (strcat "Height (" hd:unit ")") (cadr sz))))
(defun hd:size (sz) (append (hd:dims sz) (list (hd:air (caddr sz)))))
(vl-load-com)
(defun hd:setup (/ cfg row prev)
  (hd:style-data)
  (hd:style-use (assoc hd:current hd:styles))
  (setq cfg (dictsearch (namedobjdict) "HD_DUCT_UNITS") prev hd:unit
        hd:unit (cdr (assoc 1 cfg)) hd:dwg (cdr (assoc 2 cfg)))
  (if (not (hd:factor hd:unit)) (setq hd:unit "MM"))
  (if (not (hd:factor hd:dwg))
    (progn
      (setq hd:dwg "MM")
      (foreach row hd:units
        (if (= (getvar "INSUNITS") (caddr row)) (setq hd:dwg (car row))))))
  (setq hd:k (/ (hd:factor hd:unit) (hd:factor hd:dwg)))
  (if (or (null hd:last) (/= prev hd:unit))
    (setq hd:last (cond ((= hd:unit "Inches") '(24.0 12.0))
                        ((= hd:unit "Feet") '(2.0 1.0))
                        (T (mapcar '(lambda (x) (/ x (hd:factor hd:unit))) '(600.0 300.0)))))))
(defun hd:units-source () '(
"ductunits : dialog {"
" label = \"Duct Units\";"
" : row {"
"  : boxed_column { label = \"Duct input\";"
"   : text { label = \"Sizes and insulation\"; }"
"   : popup_list { key = \"duct\"; width = 23; }"
"   spacer;"
"  }"
"  : boxed_column { label = \"Drawing units\";"
"   : text { label = \"One drawing unit\"; }"
"   : popup_list { key = \"drawing\"; width = 23; }"
"   spacer;"
"  }"
" }"
" : boxed_column { label = \"Insertion scale\";"
"  : row {"
"   : text { key = \"detected\"; width = 31; }"
"   : button { key = \"detect\"; label = \"Use detected\"; fixed_width = true; }"
"  }"
"  : text { key = \"factor\"; width = 49; }"
" }"
" : boxed_column { label = \"Sample output\";"
"  : text { key = \"input\"; width = 49; }"
"  : text { key = \"output\"; width = 49; }"
"  : text { key = \"spacing\"; width = 49; }"
" }"
" : text { label = \"Existing geometry and CAD unit settings stay unchanged.\"; }"
" : row {"
"  : button { key = \"accept\"; label = \"OK\"; is_default = true; fixed_width = true; width = 11; }"
"  : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; fixed_width = true; width = 11; }"
"  spacer;"
"  : button { key = \"help\"; label = \"Help\"; fixed_width = true; width = 11; }"
" }"
"}"
))
(defun hd:unit-sample (/ i j ratio size suffix short)
  (setq i (atoi (get_tile "duct")) j (atoi (get_tile "drawing"))
        u (car (nth i hd:units)) d (car (nth j hd:units))
        ratio (/ (hd:factor u) (hd:factor d))
        size (nth i '((600.0 300.0) (60.0 30.0) (0.6 0.3) (24.0 12.0) (2.0 1.0)))
        short '("mm" "cm" "m" "in" "ft") suffix (nth j short))
  (set_tile "factor" (strcat "1 " (nth i short) " = " (hd:decimal ratio) " " suffix))
  (set_tile "input" (strcat "Duct size    " (hd:decimal (car size)) " x " (hd:decimal (cadr size)) " " (nth i short)))
  (set_tile "output" (strcat "Wall spacing    " (hd:decimal (* ratio (car size))) " " suffix))
  (set_tile "spacing" (strcat "100 mm fitting gap    " (hd:decimal (/ 100.0 (hd:factor d))) " " suffix)))
(defun hd:unit-help ()
  (alert (strcat "Duct input controls the values you type for width, height and insulation."
    "\n\nDrawing units should match a known length in model space. Use detected copies the drawing's INSUNITS choice."
    "\n\nFor millimetre input in a metre drawing, 600 mm gives 0.6 drawing units."
    "\n\nUse DTS for airflow units and text height. Save the DWG to keep your choices.")))
(defun hd:unit-dialog (/ names keys detected)
  (if (new_dialog "ductunits" hd:dlg)
    (progn
      (setq names '("Millimeters" "Centimeters" "Meters" "Inches" "Feet")
            keys (mapcar 'car hd:units)
            detected (vl-position (getvar "INSUNITS") (mapcar 'caddr hd:units)))
      (hd:list-fill "duct" names (vl-position hd:unit keys))
      (hd:list-fill "drawing" names (vl-position hd:dwg keys))
      (set_tile "detected" (strcat "INSUNITS    " (cond (detected (nth detected names))
                        ((= 0 (getvar "INSUNITS")) "Unitless") (T "Unsupported"))))
      (if (null detected) (mode_tile "detect" 1))
      (action_tile "duct" "(hd:unit-sample)")
      (action_tile "drawing" "(hd:unit-sample)")
      (action_tile "detect" "(set_tile \"drawing\" (itoa detected)) (hd:unit-sample)")
      (action_tile "help" "(hd:unit-help)")
      (action_tile "accept" "(hd:unit-sample) (done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (hd:unit-sample)
      (= 1 (start_dialog)))
    (progn (prompt "\nUnable to open Duct Units.") nil)))
(defun c:DUCTUNITS (/ *error* hd:file hd:dlg hd:out line accepted u d cfg fields)
  (defun *error* (msg) (hd:close-ui) (prompt (strcat "\nDuct Units: " msg)) (princ))
  (hd:setup)
  (setq hd:file (vl-filename-mktemp "DuctUnits" nil ".dcl") hd:out (open hd:file "w"))
  (foreach line (hd:units-source) (write-line line hd:out))
  (close hd:out)
  (setq hd:out nil hd:dlg (load_dialog hd:file))
  (if (> hd:dlg 0) (setq accepted (hd:unit-dialog)) (prompt "\nUnable to load Duct Units."))
  (hd:close-ui)
  (if accepted
    (progn
      (setq cfg (dictsearch (namedobjdict) "HD_DUCT_UNITS")
            fields (list (cons 1 u) (cons 2 d)))
      (if (if cfg
            (entmod (subst (car fields) (assoc 1 cfg) (subst (cadr fields) (assoc 2 cfg) cfg)))
            (dictadd (namedobjdict) "HD_DUCT_UNITS"
              (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1)) fields))))
        (progn (hd:setup) (prompt "\nDuct units updated. Save the DWG to keep them."))
        (prompt "\nCould not store drawing units."))))
  (princ))
(defun hd:mm (value) (/ value (hd:factor hd:dwg)))
(defun hd:gap () (hd:mm 100.0))
(if (null hd:auto) (setq hd:auto "None" hd:taper 60.0 hd:labels "Yes"))
(setq hd:taper 60.0)
(defun hd:degrees (rec) (if (nth 7 rec) (nth 7 rec) hd:taper))
(defun hd:ask-angle (def / val)
  (while (or (< (setq val (hd:number "Reducer angle from end seam, degrees [60 to below 90]" def)) 60.0)
             (>= val 90.0))
    (prompt "\nEnter at least 60 and less than 90 degrees."))
  val)
;;; --- Geometry helpers and dimension formatting ---
(defun hd:pt (p a d)
  (list (+ (car p) (* d (cos a))) (+ (cadr p) (* d (sin a))) (caddr p)))
(defun hd:side (p a d) (hd:pt p (+ a (/ pi 2.0)) d))
(defun hd:heading (p q) (atan (- (cadr q) (cadr p)) (- (car q) (car p))))
(defun hd:width (sz) (* hd:k (car sz)))
(defun hd:decimal (value / str)
  (setq str (rtos value 2 6))
  (if (wcmatch str "*.*,*`,*")
    (progn
      (while (= (substr str (strlen str)) "0")
        (setq str (substr str 1 (1- (strlen str)))))
      (if (member (substr str (strlen str)) '("." ","))
        (setq str (substr str 1 (1- (strlen str)))))))
  str)
(defun hd:fmt (sz / unit)
  (setq unit (cadr (assoc hd:unit '(("Inches" "in") ("Feet" "ft")))))
  (strcat (hd:decimal (car sz)) "x" (hd:decimal (cadr sz)) (if unit (strcat " " unit) "")))
;;; Centred reducer, measured from the cross seam. Height-only changes use elevation.
(defun hd:rise (old sz)
  (* 0.5 hd:k (abs (if (equal (car old) (car sz) 1e-9)
                     (- (cadr old) (cadr sz)) (- (car old) (car sz))))))
(defun hd:transition (old sz deg / rad)
  (setq rad (* pi (/ deg 180.0)))
  (* (hd:rise old sz) (/ (sin rad) (cos rad))))
;;; Newest leg first. Record: start end heading inlet outlet turn setback taper accessory spare.
(defun hd:add (legs p q initial sz acc deg / lastleg old a turn r cut len room)
  (setq lastleg (car legs) old (if legs (nth 4 lastleg) initial)
        a (hd:heading p q) turn (if legs (- a (nth 2 lastleg)) 0.0)
        turn (atan (sin turn) (cos turn))
        r (+ (hd:mm 150.0) (* 0.5 (hd:width old))) len (hd:transition old sz deg))
  (if (< (abs turn) 1e-7) (setq turn 0.0))
  (cond
    ((> (abs turn) (- pi 1e-6)) (prompt "\nCannot reverse on the same line. Pick another direction.") legs)
    (T
     (setq cut (* r (/ (sin (/ (abs turn) 2.0)) (cos (/ turn 2.0)))))
     (cons (list p q a old sz turn cut len acc 0.0) legs))))
;;; --- Entity creation (walls, fittings, elbows, reducers, labels) ---
(defun hd:emit (data)
  (if (and hd:sty (equal hd:role "INS") (> (nth 4 hd:sty) 0) (= "M-DUCT-INSULATION" (cdr (assoc 8 data))))
    (setq data (append data (list (cons 62 (nth 4 hd:sty))))))
  (if (not hd:failed)
    (if (entmake data) (progn (setq hd:made (cons (entlast) hd:made)) (hd:stamp (car hd:made)))
      (setq hd:failed T))))
(defun hd:line (p q layer)
  (if (> (distance p q) 1e-10)
    (hd:emit (list '(0 . "LINE") (cons 8 layer) (cons 10 p) (cons 11 q)))))
(defun hd:seam (p a half)
  (hd:line (hd:side p a half) (hd:side p a (- half)) (hd:ductlayer)))
(defun hd:text-height (base)
  (cond ((null hd:sty) base)
        ((> (nth 12 hd:sty) 0.0) (hd:mm (nth 12 hd:sty)))
        (T (* base 0.01 (nth 8 hd:sty)))))
(defun hd:label (p a h msg / rot)
  (setq rot (atan (sin a) (cos a)))
  (if (or (< (cos rot) -1e-8) (and (<= (abs (cos rot)) 1e-8) (< (sin rot) 0.0)))
    (setq rot (atan (sin (+ rot pi)) (cos (+ rot pi)))))
  (hd:emit (list '(0 . "TEXT") (cons 8 (hd:ductlayer)) (cons 10 p) (cons 11 p)
    (cons 40 h) (cons 1 msg) (cons 50 rot) '(72 . 1) '(73 . 2) (cons 7 (getvar "TEXTSTYLE")))))
;; CAD Unicode escapes keep the LISP ASCII and the editable TEXT label in
;; one piece. Leave the unit keys and custom style definitions unchanged.
(defun hd:unit-powers (msg / glyphs i n out c j)
  (setq glyphs '("2070" "00B9" "00B2" "00B3" "2074" "2075" "2076" "2077" "2078" "2079")
        i 1 n (strlen msg) out "")
  (while (<= i n)
    (setq c (substr msg i 1) j (1+ i))
    (if (and (= c "^") (<= j n) (wcmatch (substr msg j) "#*,+#*,-#*"))
      (progn
        (if (member (substr msg j 1) '("+" "-"))
          (setq out (strcat out (if (= (substr msg j 1) "-") "\\U+207B" "\\U+207A")) j (1+ j)))
        (while (and (<= j n) (wcmatch (substr msg j 1) "#"))
          (setq out (strcat out "\\U+" (nth (atoi (substr msg j 1)) glyphs)) j (1+ j))))
      (setq out (strcat out c)))
    (setq i j))
  out)
;;; Stack text in the readable direction, including reversed and vertical runs.
(defun hd:note (pt a h sz / rot delta hd:for-text)
  (setq hd:for-text T)
  (if hd:sty
    (progn
      (setq h (hd:text-height h))
      (if (= 0 (nth 7 hd:sty)) (setq sz (list (car sz) (cadr sz))))))
  (setq rot (atan (sin a) (cos a)))
  (if (or (< (cos rot) -1e-8) (and (equal (cos rot) 0.0 1e-8) (< (sin rot) 0)))
    (setq rot (+ rot pi)))
  (setq delta (if (caddr sz) (* 0.82 h) 0.0))
  (hd:label (hd:side pt rot delta) a h (hd:fmt sz))
  (if (caddr sz)
    (hd:label (hd:side pt rot (- delta)) a h (hd:unit-powers (hd:flow-string (caddr sz))))))
;;; Concentric tangent arcs. Width is the radial separation.
(defun hd:bend (p a turn cut half skipend / sign inner b start finish ctr ang radius)
  (setq sign (if (> turn 0.0) 1.0 -1.0) inner (hd:mm 150.0)
        b (- a turn) start (hd:pt p b (- cut)) finish (hd:pt p a cut)
        ctr (hd:side start b (* sign (+ inner half)))
        ang (hd:heading ctr (if (> sign 0) start finish)))
  (foreach radius (list inner (+ inner (* 2.0 half)))
    (hd:emit (list '(0 . "ARC") (cons 8 (hd:ductlayer)) (cons 10 ctr) (cons 40 radius)
                   (cons 50 ang) (cons 51 (+ ang (abs turn))))))
  ;; An isolated linked bend already has a cap at its inlet tangent.
  (if (not (or (hd:div-p hd:record) (and (equal (nth 4 hd:record) 0)
                (equal start (caar hd:records) 1e-8) (not hd:open))))
    (hd:seam start b half))
  (if (not skipend) (hd:seam finish a half)))
(defun hd:symbol (mid a w kind / h d left right i pt)
  (setq h (* 0.5 w) d (* 0.25 w) left (hd:pt mid a (- d)) right (hd:pt mid a d))
  (hd:seam left a h) (hd:seam right a h)
  (if (= kind "Flex")
    (progn
      (setq i 1 pt left)
      (repeat 8
        (setq pt (hd:pt left a (* i 0.0625 w)))
        (hd:line (hd:side (hd:pt pt a (* -0.0625 w)) a (if (= 1 (rem i 2)) h (- h)))
                 (hd:side pt a (if (= 1 (rem i 2)) (- h) h)) (hd:ductlayer))
        (setq i (1+ i))))
    (progn
      (hd:line (hd:side left a h) (hd:side right a (- h)) (hd:ductlayer))
      (if (= kind "Fire")
        (hd:line (hd:side left a (- h)) (hd:side right a h) (hd:ductlayer))
        (hd:line mid (hd:side mid a (* 1.4 h)) (hd:ductlayer)))))
  (hd:label (hd:side mid a (* -0.68 w)) a (hd:text-height (* 0.16 w))
    (cond ((= kind "Flex") "FC") ((= kind "Fire") "FD") (T "VCD"))))
(defun hd:terminal-p (idx / rec found)
  (foreach rec hd:records (if (equal idx (nth 4 rec)) (setq found T)))
  (not found))
;;; Native dynamic dampers. The block origin is on the first wall, and
;;; Distance1 runs along local -Y. Only unit conversion scales the body.
(setq hd:damper-types '(("VCD" "Volume Control Damper") ("FD" "Fire Damper")
  ("MD" "Motorized Damper") ("MFD" "Motorized Fire Damper") ("NRD" "Non-Return Damper")))
(defun hd:block-space (/ doc)
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (if (= 1 (getvar "CVPORT")) (vla-get-paperspace doc) (vla-get-modelspace doc)))
;;; Original DWG and partial ribbon are embedded at the end of this file.
(defun hd:unpack (path parts bytes / doc node stream result part obj)
  (setq result
    (vl-catch-all-apply
      '(lambda ()
        (setq doc (vlax-create-object "MSXML2.DOMDocument.6.0")
              node (vlax-invoke-method doc 'createElement "data")
              stream (vlax-create-object "ADODB.Stream"))
        (vlax-put-property node 'dataType "bin.base64")
        (vlax-put-property stream 'Type 1)
        (vlax-invoke-method stream 'Open)
        (foreach part parts
          (vlax-put-property node 'text part)
          (vlax-invoke-method stream 'Write (vlax-get-property node 'nodeTypedValue)))
        (if (= bytes (vlax-get-property stream 'Size))
          (progn
            (vlax-invoke-method stream 'SaveToFile path 2)
            (findfile path)))) nil))
  (if stream (vl-catch-all-apply 'vlax-invoke-method (list stream 'Close)))
  (foreach obj (list stream node doc) (if obj (vlax-release-object obj)))
  (if (vl-catch-all-error-p result)
    (progn (prompt (strcat "\nDuct resource error: " (vl-catch-all-error-message result))) nil)
    result))
(defun hd:damper-library (name / file ref)
  (if (not (tblsearch "BLOCK" name))
    (progn
      (setq file (vl-filename-mktemp "NyxoDamper" nil ".dwg"))
      (if (hd:unpack file (hd:damper-data) 126268)
        (progn
          (setq ref (vl-catch-all-apply 'vla-insertblock
            (list (hd:block-space) (vlax-3d-point '(0 0 0)) file 1.0 1.0 1.0 0.0)))
          (if (not (vl-catch-all-error-p ref)) (vla-delete ref))))
      (if (findfile file) (vl-file-delete file))))
  (if (tblsearch "BLOCK" name) T (prompt "\nEmbedded damper definition could not be imported.")))
(defun hd:load-ribbon (/ groups folder path old current)
  (setq groups (vla-get-menugroups (vlax-get-acad-object)))
  (setq old (vl-catch-all-apply 'vla-item (list groups "NYXODUCT")))
  (if (not (vl-catch-all-error-p old))
    (progn
      (setq current (vl-catch-all-apply 'vlax-get-property (list old 'MenuFileName)))
      (if (and (= (type current) 'STR) (member (strcase (vl-filename-base current)) '("NYXODUCT-01" "NYXODUCT-02" "NYXODUCT-03" "NYXODUCT-04")))
        (vlax-invoke-method old 'Unload))))
  (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-item (list groups "NYXODUCT")))
    (progn
      (setq folder (strcat (getenv "LOCALAPPDATA") "\\Duct"))
      (if (not (vl-file-directory-p folder)) (vl-mkdir folder))
      (setq path (strcat folder "\\NyxoDuct-05.cuix"))
      (if (or (findfile path) (hd:unpack path (hd:ribbon-data) 11285))
        (vlax-invoke-method groups 'Load path :vlax-false)
        (prompt "\nUse CUILOAD to load Duct.cuix.")))))
(defun c:DTRIBBON (/ result)
  (setq result (vl-catch-all-apply 'hd:load-ribbon nil))
  (if (vl-catch-all-error-p result)
    (prompt (strcat "\nDuct ribbon: " (vl-catch-all-error-message result) ". Use CUILOAD with Duct.cuix.")))
  (princ))

(defun hd:damper-put (spec mid a w / name ref prop unit placed hd:role pt)
  (setq name (cadr (assoc (car spec) hd:damper-types)) unit (hd:mm 1.0)
        hd:role "DAMPER")
  (if (< (nth 2 spec) 0) (setq a (+ a pi)))
  (setq pt (hd:side mid a (* 0.5 w)))
  (if (and name (tblsearch "BLOCK" name))
    (progn
      (setq ref (vla-insertblock (hd:block-space) (vlax-3d-point pt) name unit unit unit a)
            hd:made (cons (vlax-vla-object->ename ref) hd:made))
      (vla-put-layer ref (hd:ductlayer))
      (foreach prop (vlax-invoke ref 'getdynamicblockproperties)
        (if (= "DISTANCE1" (strcase (vla-get-propertyname prop)))
          (progn
            (vla-put-value prop (vlax-make-variant (float w) 5))
            (vla-update ref)
            (setq placed (equal w (vlax-get prop 'value) 1e-6)))))
      (if placed (hd:stamp (car hd:made)))))
  placed)
;; Every leg stores a list of (type fractional-station direction) triples.
;; Preserve earlier picks. Expand fitting exclusions by the extra 75 mm
;; so hd:slot can use 25 mm between bodies and 100 mm at fittings.
(defun hd:damper-layout (specs len idx / fixed i high pending half reach extra base leg gaps item x spec out bad mid d)
  (setq half (hd:mm 70.465) reach (+ half (hd:mm 25.0))
        extra (- (hd:gap) (hd:mm 25.0))
        leg (nth idx hd:legs) base (+ (hd:offset leg) (nth 7 leg)))
  (foreach item hd:gaps
    (if (= idx (car item))
      (setq gaps (cons (list (- (nth 2 item) base extra) (+ (- (nth 3 item) base) extra)) gaps))))
  (if (nth 8 leg)
    (setq mid (* 0.5 len) d (+ extra (* 0.25 (hd:width (nth 4 leg))))
          gaps (cons (list (- mid d) (+ mid d)) gaps)))
  (setq fixed gaps)
  (foreach spec specs
    (setq x (hd:slot (* len (cadr spec)) (+ reach extra) (- len reach extra) reach reach gaps))
    (if x
      (setq gaps (cons (list (- x half) (+ x half)) gaps)
            out (cons (list (car spec) (/ x len) (caddr spec)) out))
      (setq bad T)))
  ;; If scattered picks leave no free slot, pack from the start in
  ;; station order. The reverse pass keeps each pick as close as possible.
  (if bad
    (progn
      (setq out nil gaps fixed bad nil)
      (foreach i (vl-sort-i specs '(lambda (u v) (< (cadr u) (cadr v))))
        (setq spec (nth i specs)
              x (hd:slot 0.0 (+ reach extra) (- len reach extra) reach reach gaps))
        (if x
          (setq gaps (cons (list (- x half) (+ x half)) gaps)
                out (cons (cons x spec) out))
          (setq bad T)))
      (if (not bad)
        (progn
          (setq gaps fixed high (- len reach extra) pending out out nil)
          (foreach item pending
            (setq spec (cdr item)
                  x (hd:slot (* len (cadr spec)) (car item) high reach reach gaps)
                  high (- x half reach)
                  out (cons (list (car spec) (/ x len) (caddr spec)) out)))
          (setq out (reverse out))))))
  (if (not bad) (reverse out)))
(defun hd:damper-note (specs len / half left right widest center x)
  (setq half (hd:mm 70.465) left 0.0 widest -1.0)
  (foreach x (append (vl-sort (mapcar 'cadr specs) '<) (list (+ 1.0 (/ half len))))
    (setq right (- (* len x) half))
    (if (> (- right left) widest)
      (setq widest (- right left) center (* 0.5 (+ left right))))
    (setq left (+ right half half)))
  center)
(defun hd:damper-draw (spec start tail a w / d result)
  (setq d (* (distance start tail) (cadr spec))
        result (vl-catch-all-apply 'hd:damper-put (list spec (hd:pt start a d) a w)))
  (cond
    ((vl-catch-all-error-p result) (prompt (vl-catch-all-error-message result)) (setq hd:failed T))
    ((not result) (prompt "\nCannot set Distance1 on this damper block.") (setq hd:failed T))))
(defun hd:damper-reverse (specs)
  (mapcar '(lambda (s) (list (car s) (- 1.0 (cadr s)) (- (caddr s)))) specs))
(defun hd:damper-rec (rec specs)
  (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec) (nth 4 rec) (nth 5 rec)
        (hd:direction rec) (hd:degrees rec) (nth 8 rec) specs (nth 10 rec)))
(defun hd:damper-nearest (specs ratio / spec best)
  (foreach spec specs
    (if (or (not best) (< (abs (- (cadr spec) ratio)) (abs (- (cadr best) ratio))))
      (setq best spec)))
  best)
(defun c:DUCTDAMPER (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels pick tag idx rec leg specs spec mode low len pt ratio ok editing)
  (defun *error* (msg) (hd:cancel msg))
  (if (and (setq pick (entsel "\nSelect wall to add or damper to edit: "))
           (setq tag (hd:read (car pick))) (setq tag (hd:fetch tag)))
    (progn
      (setq hd:records hd:base idx (nth 2 tag) rec (nth idx hd:base) specs (nth 9 rec))
      (if (hd:build)
        (progn
          (setq leg (nth idx hd:legs) low (+ (hd:offset leg) (nth 7 leg))
                len (- (distance (car rec) (cadr rec)) low (hd:endcut idx))
                editing (= (hd:role-of tag) "DAMPER")
                pt (if editing (cdr (assoc 10 (entget (car pick)))) (trans (cadr pick) 1 0))
                ratio (/ (- (hd:dot (car rec) pt (nth 2 leg)) low) (max 1e-8 len)))
          (if editing
            (setq spec (hd:damper-nearest specs ratio) specs (vl-remove spec specs)
                  ratio (cadr spec)
                  mode (hd:choice "Damper [VCD/FD/MD/MFD/NRD/Next/Flip/Move/Remove]" "VCD FD MD MFD NRD Next Flip Move Remove" (car spec)))
            (setq mode (hd:choice "Damper [VCD/FD/MD/MFD/NRD]" "VCD FD MD MFD NRD" "VCD")))
          (cond
            ((= mode "Next")
             (setq specs (nth 9 rec)
                   mode (hd:choice "New damper [VCD/FD/MD/MFD/NRD]" "VCD FD MD MFD NRD" (car spec))
                   spec (list mode (+ ratio (/ (hd:mm 165.93) len)) (caddr spec))))
            ((= mode "Remove") (setq spec nil))
            ((= mode "Flip") (setq spec (list (car spec) ratio (- (caddr spec)))))
            ((= mode "Move")
             (initget 1)
             (setq pt (trans (getpoint "\nNew position along this straight: ") 1 0)
                   ratio (/ (- (hd:dot (car rec) pt (nth 2 leg)) low) (max 1e-8 len))
                   spec (list (car spec) ratio (caddr spec))))
            (T (setq spec (list mode ratio (if editing (caddr spec) 1)))))
          (if spec (setq specs (append specs (list spec))))
          (if (and specs (not (setq specs (hd:damper-layout specs len idx))))
            (prompt "\nNo space. Allow 25 mm between damper bodies and 100 mm at fittings and ends.")
            (progn
              (if (and (hd:begin) (or (not spec) (hd:damper-library (cadr (assoc (car spec) hd:damper-types)))))
                (progn
                  (hd:replace-rec idx (hd:damper-rec rec specs))
                  (setq hd:records hd:base ok (hd:render))))
              (hd:finish ok)
              (if ok (prompt (if spec "\nDamper fitted to duct width." "\nDamper removed."))))))))
    (prompt "\nSelect a DT or DTL duct."))
  (princ))
(defun c:DTD () (c:DUCTDAMPER))
;;; Exterior insulation. Field 10 = (inlet-mm (end-fraction mm) ...).
;;; Fractions refer to the straight after the inlet fitting and before the next bend.
(defun hd:ip (rec) (if (nth 10 rec) (nth 10 rec) '(0.0 (1.0 0.0))))
(defun hd:ip-set (rec v)
  (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec) (nth 4 rec) (nth 5 rec)
        (hd:direction rec) (hd:degrees rec) (nth 8 rec) (nth 9 rec)
        (if (not (equal v '(0.0 (1.0 0.0)) 1e-9)) v)))
(defun hd:ip-reverse (v / x row out)
  (if v
    (progn
      (setq x 0.0)
      (foreach row (cdr v)
        (setq out (cons (list (- 1.0 x) (cadr row)) out) x (car row)))
      (cons (car v) out))))
(defun hd:ip-push (rows x mm)
  (cond
    ((or (<= x 1e-9) (and rows (<= x (+ 1e-9 (caar rows))))) rows)
    ((and rows (equal mm (cadar rows) 1e-9)) (cons (list x mm) (cdr rows)))
    (T (cons (list x mm) rows))))
(defun hd:ip-range (v lo hi mm / row x out)
  (setq x 0.0)
  (foreach row (cdr v)
    (if (< x lo) (setq out (hd:ip-push out (min lo (car row)) (cadr row))))
    (if (and (< x hi) (> (car row) lo))
      (setq out (hd:ip-push out (min hi (car row)) mm)))
    (if (> (car row) hi) (setq out (hd:ip-push out (car row) (cadr row))))
    (setq x (car row)))
  (cons (car v) (reverse out)))
(defun hd:ip-last (rec) (cadr (last (hd:ip rec))))
(defun hd:ins-layer (/ data obj col)
  (if (not (tblsearch "LAYER" "M-DUCT-INSULATION"))
    (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
               (2 . "M-DUCT-INSULATION") (70 . 0) (62 . 8) (6 . "Continuous"))))
  ;; Upgrade the old default only. Keep custom colours and off/frozen states.
  (if (and (or (not hd:sty) (/= 0 (nth 4 hd:sty)))
           (setq obj (tblobjname "LAYER" "M-DUCT-INSULATION"))
           (setq data (entget obj)) (setq col (assoc 62 data))
           (= 3 (abs (cdr col))) (not (assoc 420 data))
           (= 0 (logand 4 (cdr (assoc 70 data)))))
    (entmod (subst (cons 62 (if (< (cdr col) 0) -8 8)) col data)))
  (if (and (setq data (tblsearch "LAYER" "M-DUCT-INSULATION"))
           (= 0 (logand 4 (cdr (assoc 70 data))))) T
    (progn (prompt "\nUnlock M-DUCT-INSULATION before editing.") nil)))
(defun hd:il (u v) (hd:line u v "M-DUCT-INSULATION"))
;; Compute both ends before drawing either straight. In local coordinates
;; the parallel jacket is y = h + rise*x/len + thickness*hypotenuse/len.
;; Intersect it with the adjacent jackets and share those exact stations.
(defun hd:ins-mitres (/ i leg rec v len rise thick projected prior pre incoming outgoing
                          lead room rows lastspan dx dy)
  (setq i 0)
  (foreach leg hd:legs
    (setq rec (nth i hd:records) len (nth 7 leg) v (hd:ip rec)
          thick (hd:mm (car v)))
    (if (and (> len 1e-9) (> thick 0.0))
      (progn
        (setq rise (* 0.5 (- (hd:width (nth 4 leg)) (hd:width (nth 3 leg))))
              projected (* thick (/ (sqrt (+ (* len len) (* rise rise))) len))
              prior (nth 4 rec) lead (- (hd:offset leg) (if (= (nth 5 leg) 0.0) 0.0 (nth 6 leg)))
              room (- (distance (car leg) (cadr leg)) (hd:offset leg) len (hd:endcut i))
              incoming thick outgoing (hd:mm (cadadr v)))
        (if (and prior (equal lead 0.0 1e-9))
          (progn
            (setq pre (nth prior hd:legs) rows (cdr (hd:ip (nth prior hd:records)))
                  lastspan (if (cdr rows) (- 1.0 (car (cadr (reverse rows)))) 1.0)
                  lead (* lastspan (- (distance (car pre) (cadr pre)) (hd:offset pre) (nth 7 pre)))
                  incoming (hd:mm (hd:ip-last (nth prior hd:records))))))
        (if (or (<= lead 1e-9) (= incoming 0.0)) (setq incoming projected))
        (if (or (<= room 1e-9) (= outgoing 0.0)) (setq outgoing projected))
        (if (equal rise 0.0 1e-9)
          (setq dx 0.0 dy 0.0 incoming thick outgoing thick)
          (setq dx (* len (/ (- incoming projected) rise))
                dy (* len (/ (- outgoing projected) rise))))
        ;; A very short straight or a large thickness change can put the
        ;; intersection beyond the next fitting. Keep the two endpoints ordered.
        (if (or (< dx (- lead)) (> dy (* room (caadr v))) (>= dx (+ len dy)))
          (setq dx 0.0 dy 0.0))
        (setq hd:mitres (cons (list i dx incoming dy outgoing) hd:mitres))
        (if (and prior (= (nth 6 leg) 0.0))
          (setq hd:tail-shifts (cons (cons prior dx) hd:tail-shifts)))))
    (setq i (1+ i))))
;; Local collar coordinates: x along host, y away from its wall.
;; The offset 45 degree tail meets the parallel branch at
;; y = reach + (sqrt(2)-1)*thickness. Do not cap it at the seam.
(defun hd:mouth-edge (gap side / host leg child rec sgn foot reach thick extra endx
                           low span x z row lastz limit at joint prev chosen)
  (setq host (car gap) leg (nth host hd:legs) child (nth 4 gap)
        rec (nth child hd:records) thick (hd:mm (car (hd:ip rec)))
        sgn (* side (hd:direction (nth host hd:records)))
        foot (if (> side 0) (nth 2 gap) (nth 3 gap))
        reach (if (> sgn 0) (hd:gap) 0.0)
        extra (if (> sgn 0) (* thick (- (sqrt 2.0) 1.0)) 0.0)
        endx (+ foot (* side (- reach thick)))
        joint (+ (hd:gap) extra)
        low (+ (hd:offset leg) (nth 7 leg))
        span (- (distance (car leg) (cadr leg)) low (hd:endcut host))
        prev low)
  ;; Find the intersection with the host outline, including a thickness step.
  (foreach row (cdr (hd:ip (nth host hd:records)))
    (setq z (hd:mm (cadr row)) limit (+ low (* span (car row)))
          x (- endx (* side (if (> sgn 0) (max 0.0 (- joint z)) 0.0))))
    (if (not chosen)
      (cond
        ((and (<= prev (+ x 1e-8)) (<= x (+ limit 1e-8))) (setq chosen (list x z)))
        ((and lastz (> sgn 0)
              (setq at (+ joint (* side (- prev endx))))
              (<= (min lastz z) at) (<= at (min joint (max lastz z))))
         (setq chosen (list prev at)))))
    (setq lastz z prev limit))
  (if (not chosen) (setq chosen (list (- endx (* side (+ reach extra))) 0.0)))
  (append chosen (list endx joint)))
(defun hd:make-mouths (/ gap out)
  (foreach gap hd:gaps
    (if (or (nth 10 (nth (car gap) hd:records)) (nth 10 (nth (nth 4 gap) hd:records)))
      (setq out (cons (list (nth 4 gap) (car gap) (cadr gap)
                             (hd:mouth-edge gap 1.0) (hd:mouth-edge gap -1.0)) out))))
  out)
;; Clip only the insulation jacket. The original duct wall stays continuous.
(defun hd:ins-wall (leg x y side w z / a p base lo hi m left right spans part next)
  (setq a (nth 2 leg) p (car leg) base (hd:side p a (* side (+ w z)))
        lo (hd:dot p x a) hi (hd:dot p y a) spans (list (list lo hi)))
  (foreach m hd:mouths
    (if (and (= hd:index (cadr m)) (= side (caddr m)))
      (progn
        (setq left (car (nth 3 m)) right (car (nth 4 m)) next nil)
        (foreach part spans
          (if (< (car part) left)
            (setq next (cons (list (car part) (min left (cadr part))) next)))
          (if (> (cadr part) right)
            (setq next (cons (list (max right (car part)) (cadr part)) next))))
        (setq spans next))))
  (foreach part spans (hd:il (hd:pt base a (car part)) (hd:pt base a (cadr part)))))
(defun hd:ins-neck (leg side run / m main a b base edge joint from to dist)
  (setq m (assoc hd:index hd:mouths) main (nth (cadr m) hd:legs)
        a (nth 2 main) b (nth 2 leg)
        base (hd:side (car main) a (* (caddr m) 0.5 (hd:width (nth 4 main))))
        edge (nth (if (= side (caddr m)) 3 4) m)
        from (hd:pt (hd:pt base a (car edge)) b (cadr edge))
        joint (nth 3 edge)
        dist (max (cadr edge) joint)
        to (hd:pt (hd:pt base a (nth 2 edge)) b dist))
  (if (> (car (hd:ip hd:record)) 0.0) (hd:il from to))
  (min (* run (caadr (hd:ip hd:record))) (- dist (hd:gap))))
;; Trim the two facing jackets to their common point at an end split.
;; A turning outlet returns an angle, a straight outlet a lead distance.
(defun hd:ins-outlet (host side / i item found)
  (setq i 0)
  (foreach item hd:records
    (if (and (equal host (nth 5 item)) (hd:div-p item)
             (= (substr (nth 3 item) 5 1) (if (> side 0) "L" "R")))
      (setq found i))
    (setq i (1+ i)))
  found)
(defun hd:ins-trim (leg other / mate r1 r2 t1 t2 big small span adj along swap row avail)
  (setq mate (nth other hd:legs) row (nth other hd:records)
        swap (= 0.0 (nth 5 leg)))
  (if swap (setq row hd:record leg mate mate (nth hd:index hd:legs)))
  (setq t1 (hd:mm (car (hd:ip (if swap (nth other hd:records) hd:record))))
        t2 (hd:mm (if (> (nth 6 mate) 0.0) (car (hd:ip row)) (cadadr (hd:ip row)))))
  (setq r1 (+ (hd:mm 150.0) (hd:width (nth 3 leg))) big (+ r1 t1))
  (if (/= 0.0 (nth 5 mate))
    (progn
      (setq r2 (+ (hd:mm 150.0) (hd:width (nth 3 mate))) small (+ r2 t2) span (+ r1 r2)
            adj (/ (+ (* span span) (* big big) (- (* small small))) (* 2.0 span))))
    (setq adj (- r1 t2)
          avail (if (> (nth 6 mate) 0.0) (nth 6 mate)
                  (* (caadr (hd:ip row)) (- (distance (car mate) (cadr mate)) (hd:endcut (if swap hd:index other)))))))
  (setq along (sqrt (max 0.0 (- (* big big) (* adj adj)))))
  (cond ((or (<= adj 0.0) (and avail (> along avail))) 0.0)
        (swap along)
        (T (atan along adj))))
(defun hd:ins-bend (p a turn cut h thick trim / sign b start ctr ang radius delta)
  (setq sign (if (> turn 0.0) 1.0 -1.0) b (- a turn)
        start (hd:pt p b (- cut)) ctr (hd:side start b (* sign (+ (hd:mm 150.0) h)))
        ang (hd:heading ctr (if (> sign 0) start (hd:pt p a cut))))
  (foreach radius (list (- (hd:mm 150.0) thick) (+ (hd:mm 150.0) (* 2.0 h) thick))
    (setq delta (if (> radius (hd:mm 150.0)) trim 0.0))
    (hd:emit (list '(0 . "ARC") (cons 8 "M-DUCT-INSULATION") (cons 10 ctr)
                   (cons 40 radius) (cons 50 (+ ang (if (> sign 0) delta 0.0)))
                   (cons 51 (- (+ ang (abs turn)) (if (< sign 0) delta 0.0)))))))
(defun hd:ins-step (p a h s one two / m station inside)
  (if (not (equal one two 1e-9))
    (progn
      (setq station (hd:dot (car hd:record) p a))
      (foreach m hd:mouths
        (if (and (= hd:index (cadr m)) (= s (caddr m)))
          (cond
            ((equal station (car (nth 3 m)) 1e-8) (setq two (cadr (nth 3 m))))
            ((equal station (car (nth 4 m)) 1e-8) (setq one (cadr (nth 4 m))))
            ((and (> station (car (nth 3 m))) (< station (car (nth 4 m)))) (setq inside T)))))
      (if (not inside)
        (hd:il (hd:side p a (* s (+ h one))) (hd:side p a (* s (+ h two))))))))
(defun hd:ins-draw (leg endcut / hd:role v thick p a turn cut h w before start finish tail
                                  len run prev old x y s row z b neck active u lastmm side mate trim shared mitre shift inletpt outletpt incoat outcoat)
  (setq hd:role "INS" v (hd:ip hd:record) thick (hd:mm (car v))
        p (car leg) a (nth 2 leg) turn (nth 5 leg) cut (nth 6 leg)
        h (* 0.5 (hd:width (nth 3 leg))) w (* 0.5 (hd:width (nth 4 leg)))
        b (- a turn) before (hd:pt p b (if (= turn 0.0) 0.0 (- cut)))
        start (hd:pt p a (hd:offset leg)) len (nth 7 leg)
        finish (hd:pt start a len) tail (hd:pt (cadr leg) a (- endcut))
        run (distance finish tail) prev (nth 4 hd:record)
        neck (and (nth 5 hd:record) (not (hd:div-p hd:record)))
        active (or (> cut 0.0) (> len 0.0) (/= turn 0.0))
        old (if prev (hd:mm (hd:ip-last (nth prev hd:records))) 0.0))
  (setq trim 0.0 mitre (assoc hd:index hd:mitres)
        shift (cdr (assoc hd:index hd:tail-shifts))
        inletpt (if mitre (hd:pt start a (nth 1 mitre)) start)
        outletpt (if mitre (hd:pt finish a (nth 3 mitre)) finish)
        incoat (if mitre (nth 2 mitre) thick)
        outcoat (if mitre (nth 4 mitre) thick))
  (if (hd:div-p hd:record)
    (setq side (if (= "L" (substr (nth 3 hd:record) 5 1)) 1.0 -1.0)
          mate (hd:ins-outlet (nth 5 hd:record) (- side))
          old (hd:mm (hd:ip-last (nth (nth 5 hd:record) hd:records)))
          trim (if mate (hd:ins-trim leg mate) 0.0)))
  (if (and (> thick 0.0) (/= turn 0.0)) (hd:ins-bend p a turn cut h thick trim))
  (foreach s '(-1.0 1.0)
    (setq shared (and mate (/= side s)))
    (if (and active (not neck))
      (progn
        (if (not shared) (hd:ins-step before b h s (if (and side (/= side s)) 0.0 old) (if (= cut 0.0) incoat thick)))
        (if (> thick 0.0)
          (progn
            (setq u (if (= turn 0.0) (hd:pt p a (if shared trim 0.0)) (hd:pt p a cut)))
            (if (or (> (hd:offset leg) cut) (and (= turn 0.0) (> cut 0.0)))
              (hd:il (hd:side u a (* s (+ h thick))) (hd:side inletpt a (* s (+ h incoat)))))
            (if mitre
              (hd:il (hd:side inletpt a (* s (+ h incoat)))
                     (hd:side outletpt a (* s (+ w outcoat)))))))))
    (setq lastmm (cond (active outcoat) (shared (hd:mm (cadadr v))) (T old))
          x (cond (neck (hd:pt finish a (hd:ins-neck leg s run)))
                  ((and shared (not active)) (hd:pt finish a trim)) (T outletpt)))
    (foreach row (cdr v)
      (setq y (if (and shift (= (car row) 1.0)) (hd:pt tail a shift)
                (hd:pt finish a (* run (car row)))) z (hd:mm (cadr row)))
      (hd:ins-step x a w s lastmm z)
      (if (> z 0.0) (hd:ins-wall leg x y s w z))
      (setq lastmm z x y))
    (if (and (hd:terminal-p hd:index) (not (hd:ins-outlet hd:index s))) (hd:ins-step tail a w s lastmm 0.0))))
;; New DT legs inherit the insulation at the connection. Existing legs,
;; including explicitly bare ones, already have the full decoded record.
(defun hd:ins-inherit (/ rows rec parent previous main leg station low len row mm)
  (foreach rec hd:records
    (setq previous (nth 4 rec) parent (if previous previous (nth 5 rec)))
    (if (and parent (< (length rec) 10) (nth 10 (setq main (nth (- (length rows) 1 parent) rows))))
      (progn
        (setq mm (hd:ip-last main))
        (if (and (not previous) (not (hd:div-p rec)))
          (progn
            (setq leg (nth parent hd:legs) low (+ (hd:offset leg) (nth 7 leg))
                  len (- (distance (car leg) (cadr leg)) low (hd:endcut parent))
                  station (- (hd:dot (car leg) (car rec) (nth 2 leg)) low))
            (foreach row (reverse (cdr (hd:ip main)))
              (if (<= station (* len (car row))) (setq mm (cadr row))))))
        (setq rec (hd:ip-set rec (list mm (list 1.0 mm))))))
    (setq rows (cons rec rows)))
  (setq hd:records (reverse rows)))
(defun hd:ins-check (/ i rec any ok)
  (hd:ins-inherit)
  (setq i 0 ok T)
  (foreach rec hd:records
    (if (nth 10 rec)
      (progn
        (setq any T)
        (if (and (/= 0.0 (nth 5 (nth i hd:legs))) (>= (car (nth 10 rec)) 150.0))
          (progn (prompt "\nElbow insulation must be thinner than its 150 mm inside radius.") (setq ok nil)))))
    (setq i (1+ i)))
  (and ok (or (not any) (hd:ins-layer))))
(defun hd:ins-portion (idx / leg low run p a x y)
  (setq leg (nth idx hd:legs) low (+ (hd:offset leg) (nth 7 leg))
        run (- (distance (car leg) (cadr leg)) low (hd:endcut idx))
        a (nth 2 leg) p (hd:pt (car leg) a low))
  (if (> run 1e-8)
    (progn
      (initget 1)
      (setq x (getpoint "\nFirst limit on this straight: "))
      (initget 1)
      (setq y (getpoint x "\nSecond limit on this straight: ")
            x (max 0.0 (min 1.0 (/ (hd:dot p (trans x 1 0) a) run)))
            y (max 0.0 (min 1.0 (/ (hd:dot p (trans y 1 0) a) run))))
      (if (not (equal x y 1e-8)) (list (min x y) (max x y))))))
(defun hd:ins-apply (idx scope limits mm / root i rec rows selected v match)
  (setq root (hd:root idx) i 0)
  (foreach rec hd:base
    (setq match
      (cond
        ((= scope "Network") T)
        ((= scope "Run") (= (hd:root i) root))
        ((= scope "Branch") (or (= i root) (member (nth 4 rec) selected) (member (nth 5 rec) selected)))
        ((= scope "Collar") (= i root))
        (T (= i idx))))
    (if match
      (progn
        (setq selected (cons i selected) v (hd:ip rec)
              v (cond ((= scope "Portion") (hd:ip-range v (car limits) (cadr limits) mm))
                      ((= scope "Collar") (cons mm (cdr v)))
                      (T (list mm (list 1.0 mm))))
              rec (hd:ip-set rec v))))
    (setq rows (cons rec rows) i (1+ i)))
  (setq hd:records (reverse rows)))
(defun c:DUCTINSULATION (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels pick tag idx scope root limits mm ok removing val)
  (defun *error* (msg) (hd:cancel msg))
  (if (and (setq pick (entsel "\nSelect a duct, fitting or insulation outline: "))
           (setq tag (hd:read (car pick))) (setq tag (hd:fetch tag)))
    (progn
      (setq idx (nth 2 tag) root (nth (hd:root idx) hd:base) hd:records hd:base
            scope (hd:choice "Insulate [Network/Run/Branch/Collar/Segment/Portion/Remove/Update]"
                             "Network Run Branch Collar Segment Portion REmove Update" "Network"))
      (if (= (strcase scope) "REMOVE")
        (setq removing T scope (hd:choice "Remove insulation [Network/Run/Branch/Collar/Segment/Portion]"
                                           "Network Run Branch Collar Segment Portion" "Network")))
      (cond
        ((and (= scope "Branch") (null (nth 5 root)))
         (prompt "\nSelect a side branch or split outlet. Use Run for the main."))
        ((and (= scope "Collar") (or (null (nth 5 root)) (hd:div-p root)))
         (prompt "\nSelect a side collar or its branch duct."))
        ((not (hd:build)) nil)
        ((and (= scope "Portion") (not (setq limits (hd:ins-portion idx))))
         (prompt "\nChoose two different limits on a nonzero straight."))
        (T
          (if (/= scope "Update")
            (progn
              (if (not removing)
                (progn
                  (initget 5 "Remove")
                  (setq val (getreal (strcat "\nInsulation thickness (" hd:unit ") or [Remove]: ")))))
              (setq mm (if (numberp val) (* (hd:factor hd:unit) val) 0.0))
              (hd:ins-apply idx scope limits mm)))
          (if (and (hd:begin) (or (not (tblsearch "LAYER" "M-DUCT-INSULATION")) (hd:ins-layer)))
            (setq ok (hd:render)))
          (hd:finish ok)
          (if ok (prompt (if (= scope "Update") "\nInsulation redrawn with existing thicknesses."
                           (strcat "\n" scope (if (= mm 0.0) " insulation removed." " insulation updated."))))))))
    (prompt "\nSelect a managed duct. Use DTL for plain linework."))
  (princ))
(defun c:DTI () (c:DUCTINSULATION))
(defun hd:draw (legs endcut / hd:role leg p a inlet outlet turn cut len acc h w start finish tail mid side spec station room)
  (foreach leg legs
    (setq p (car leg) a (nth 2 leg) inlet (nth 3 leg) outlet (nth 4 leg)
          turn (nth 5 leg) cut (nth 6 leg) len (nth 7 leg) acc (nth 8 leg)
          h (* 0.5 (hd:width inlet)) w (hd:width outlet)
          start (hd:pt p a (hd:offset leg)) finish (hd:pt start a len)
          tail (hd:pt (cadr leg) a (- endcut))
          mid (mapcar '(lambda (x y) (* 0.5 (+ x y))) finish tail))
    (if (nth 5 hd:record) (hd:neck leg))
    (if (/= turn 0.0)
      (hd:bend p a turn cut h
        (and (> endcut 0.0) (equal (+ cut endcut) (distance p (cadr leg)) 1e-8))))
    (if (> len 0.0)
      (progn
        (if (or (/= turn 0.0) (hd:div-p hd:record))
          (foreach side (list h (- h))
            (hd:line (hd:side (if (= turn 0.0) p (hd:pt p a cut)) a side) (hd:side start a side) (hd:ductlayer))))
        (setq hd:role "IN")
        (hd:seam start a h)
        (setq hd:role "OUT")
        (hd:seam finish a (* 0.5 w))
        (setq hd:role nil)
        (if (= (car inlet) (car outlet))
          (hd:line (hd:side start a h) (hd:side finish a (- h)) (hd:ductlayer)))))
    (foreach side '(-0.5 0.5)
      (if (> len 0.0)
        (progn
          (setq hd:role "SLOPE")
          (hd:line (hd:side start a (* side 2.0 h)) (hd:side finish a (* side w)) (hd:ductlayer))
          (setq hd:role nil)))
      (hd:wall p a (+ (hd:offset leg) len) (- (distance p (cadr leg)) endcut) side w))
    ;; Close free ends only. hd:open is still available for linking existing walls.
    (if (not hd:open)
      (progn
        (if (and (not (or (nth 4 hd:record) (nth 5 hd:record))) (= len 0.0))
          (progn (setq hd:role "CAP-IN") (hd:seam p a h)))
        (if (and (hd:terminal-p hd:index) (not (equal finish tail 1e-8)))
          (hd:outlet-seam (cadr leg) a (* 0.5 w)))
        (setq hd:role nil)))
    (if acc (hd:symbol mid a w acc))
    (if (nth 9 hd:record)
      (progn
        (foreach spec (nth 9 hd:record) (hd:damper-draw spec finish tail a w))
        (setq room (distance finish tail)
              mid (hd:pt finish a (hd:damper-note (nth 9 hd:record) room)))))
    (if (and (= hd:labels "Yes") (> (distance finish tail) (* 0.2 w)))
      (hd:note
        (cond
          ((not acc) mid)
          ((> (distance finish tail) (* 2.5 w))
           (hd:pt finish a (* 0.5 (- (* 0.5 (distance finish tail)) (* 0.25 w)))))
          (T (hd:side mid a (* (hd:labelside) w))))
        a (min (* 0.28 w) (max (hd:mm 50.0) (* 0.16 w))) outlet))
    (if (or (nth 10 hd:record) (and (nth 4 hd:record) (nth 10 (nth (nth 4 hd:record) hd:records))))
      (hd:ins-draw leg endcut))
    (setq endcut cut)))
;;; --- Working layer checks and temporary entity cleanup ---
(defun hd:ductlayer () (if hd:layer hd:layer (getvar "CLAYER")))
(defun hd:layers (/ layer data ok)
  (setq ok T layer (hd:ductlayer) data (tblsearch "LAYER" layer))
  (if (or (null data) (/= 0 (logand 5 (cdr (assoc 70 data)))) (< (cdr (assoc 62 data)) 0))
    (progn (prompt (strcat "\nCheck layer is on, thawed and unlocked: " layer)) (setq ok nil)))
  ok)
(defun hd:clear (/ obj)
  (foreach obj hd:made (if (entget obj) (entdel obj)))
  (setq hd:made nil))
;;; --- XData persistence, network lookup, and snap hit testing ---
;;; One record per straight, ordered parent before child.
;;; (start end size accessory previous-index host-index equipment-direction reducer-degrees). Nil marks no link.
;;; XData is typed. Never evaluate strings supplied by a drawing.
(defun hd:stamp (obj / data rec tag ds)
  (setq data (entget obj) rec hd:record)
  (if (null hd:net) (setq hd:net (cdr (assoc 5 data))))
  (setq tag (list "HD_ROUTE2" (cons 1000 hd:net) (cons 1000 (cdr (assoc 5 data)))
    (cons 1071 hd:index) (cons 1071 (length hd:records))
    (cons 1010 (car rec)) (cons 1010 (cadr rec))
    (cons 1040 (caaddr rec)) (cons 1040 (cadr (nth 2 rec)))
    (cons 1000 (if (nth 3 rec) (nth 3 rec) "-"))
    (cons 1071 (if (nth 4 rec) (nth 4 rec) -1))
    (cons 1071 (if (nth 5 rec) (nth 5 rec) -1))
    (cons 1000 hd:unit) (cons 1000 hd:dwg) (cons 1040 (float (hd:direction rec)))
    (cons 1040 hd:taper) (cons 1000 hd:labels)
    (cons 1040 (hd:degrees rec)) (cons 1000 (if hd:role hd:role "-"))))
  ;; A run beginning at a reducer has no previous leg to supply its inlet width.
  ;; Store that optional width in drawing coordinates, independent of input units.
  (if (or hd:sty (nth 10 rec) (nth 9 rec) (nth 8 rec) (caddr (nth 2 rec)))
    (setq tag (append tag (list (cons 1040 (if (nth 8 rec) (nth 8 rec) 0.0))))))
  (if (or hd:sty (caddr (nth 2 rec)) (nth 9 rec) (nth 10 rec))
    (setq tag (append tag (list (cons 1040 (if (caddr (nth 2 rec)) (float (caddr (nth 2 rec))) 0.0))))))
  (foreach ds (nth 9 rec)
    (setq tag (append tag (list (cons 1000 (car ds)) (cons 1040 (cadr ds)) (cons 1071 (caddr ds))))))
  ;; Numeric triples distinguish insulation from string-led damper records.
  (foreach ds (cdr (nth 10 rec))
    (setq tag (append tag (list (cons 1040 (car ds)) (cons 1040 (cadr ds)) (cons 1040 (car (nth 10 rec)))))))
  (if hd:sty (setq tag (append tag (list '(1000 . "DTS1") '(1040 . 0.0) (cons 1071 (car hd:sty))))))
  (if (not (entmod (append data (list (list -3 tag))))) (setq hd:failed T)))
(defun hd:raw (data / tag n)
  (setq tag (cdr (cadr (assoc -3 data))) n (length tag))
  (if (and (or (member n '(16 18 19)) (and (>= n 20) (= 0 (rem (- n 20) 3))))
           (= (cdadr tag) (cdr (assoc 5 data)))) tag))
(defun hd:unpack (tag)
  (mapcar '(lambda (pair) (if (= 1071 (car pair)) (fix (cdr pair)) (cdr pair))) tag))
(defun hd:read (obj) (hd:unpack (hd:raw (entget obj '("HD_ROUTE2")))))
(defun hd:raw-role (raw) (if (nth 17 raw) (cdr (nth 17 raw)) "-"))
(defun hd:decode (tag / triples specs ins fit)
  (setq triples (hd:drop 20 tag))
  (while (and triples (not (equal "DTS1" (car triples))))
    (if (numberp (car triples))
      (setq fit (caddr triples) ins (cons (list (car triples) (cadr triples)) ins))
      (setq specs (cons (list (car triples) (cadr triples) (caddr triples)) specs)))
    (setq triples (cdddr triples)))
  (list (nth 4 tag) (nth 5 tag) (hd:scale-size
    (append (list (nth 6 tag) (nth 7 tag)) (if (and (nth 19 tag) (> (nth 19 tag) 0.0)) (list (nth 19 tag))))
    (/ (hd:factor (nth 11 tag)) (hd:factor hd:unit)))
        (if (/= "-" (nth 8 tag)) (nth 8 tag))
        (if (>= (nth 9 tag) 0) (nth 9 tag))
        (if (>= (nth 10 tag) 0) (nth 10 tag)) (if (< (nth 13 tag) 0) -1 1)
        (if (>= (length tag) 18) (nth 16 tag) 60.0) (if (and (nth 18 tag) (> (nth 18 tag) 0.0)) (nth 18 tag))
        (reverse specs) (if ins (cons fit (reverse ins)))))
(defun hd:space () (if (= 1 (getvar "CVPORT")) (getvar "CTAB") "Model"))
;;; Return a tag with the current index. Parent links always point backwards.
(defun hd:fetch (tag) (hd:collect tag nil))
(defun hd:collect (tag cuts / ss i obj item rows n mapping rec prev host count idx necks batch data raw)
  (setq hd:net (car tag) hd:unit (cond ((cdr (assoc 1 (dictsearch (namedobjdict) "HD_DUCT_UNITS")))) (T (nth 11 tag))) hd:dwg (nth 12 tag)
        hd:k (/ (hd:factor hd:unit) (hd:factor hd:dwg))
        hd:taper (if (>= (length tag) 18) (nth 14 tag) 60.0) hd:labels (nth 15 tag)
        hd:layer nil
        batch (cdr (assoc hd:net hd:batches))
        ss (if (not batch) (ssget "_X" (list (cons 410 (hd:space)) '(-3 ("HD_ROUTE2")))))
        i 0 n (nth 3 tag))
  (hd:style-data)
  (setq hd:sty (assoc (hd:style-tag tag) hd:styles))
  (if hd:sty (hd:style-use hd:sty))
  (if (or ss batch)
    (repeat (if batch (length batch) (sslength ss))
      (if batch (setq obj (car batch) batch (cdr batch)) (setq obj (ssname ss i) i (1+ i)))
      (setq data (entget obj '("HD_ROUTE2")) raw (hd:raw data))
      (if (equal (cdar raw) hd:net)
        (progn
          (setq hd:original (cons obj hd:original) item (hd:unpack raw))
          (if (and (>= (nth 10 item) 0) (member (hd:role-of item) '("NECK" "-"))
                   (= "LINE" (cdr (assoc 0 data))))
            (setq necks (cons (nth 2 item) necks)))
          (if (and (null hd:layer)
                   (or (= "WALL" (hd:role-of item))
                       (= "M-DUCT" (cdr (assoc 8 data)))))
            (setq hd:layer (cdr (assoc 8 data))))
          (if (and (< (nth 9 item) (nth 2 item)) (< (nth 10 item) (nth 2 item))
                   (not (assoc (nth 2 item) rows)))
            (setq rows (cons (cons (nth 2 item) (hd:decode item)) rows)))))))
  (setq i 0 count 0 hd:base nil)
  (repeat n
    (setq rec (cdr (assoc i rows)))
    (if rec (setq prev (nth 4 rec) host (nth 5 rec)))
    ;; Omit cut subtrees and legs whose upstream connection has disappeared.
    (if (and rec (not (member i cuts))
             (or (null prev) (assoc prev mapping))
             (or (null host) (and (assoc host mapping) (or (hd:div-p rec) (member i necks)))))
      (setq hd:base (cons (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec)
                        (cdr (assoc prev mapping)) (cdr (assoc host mapping))
                        (nth 6 rec) (nth 7 rec) (nth 8 rec) (nth 9 rec) (nth 10 rec)) hd:base)
            mapping (cons (cons i count) mapping) count (1+ count)))
    (setq i (1+ i)))
  (setq hd:base (reverse hd:base))
  (cond
    ((not (assoc 0 mapping)) (prompt "\nMain duct missing. Undo the deletion before editing.") nil)
    ((not (setq idx (cdr (assoc (nth 2 tag) mapping))))
     (prompt "\nDisconnected leg. Select the intact main duct.") nil)
    (T
     (if (and (/= count n) (null cuts))
       (prompt "\nMissing branch links will be cleared on this edit."))
     (append (list (car tag) (cadr tag) idx count) (cddddr tag)))))
(defun hd:dot (p q a)
  (+ (* (- (car q) (car p)) (cos a)) (* (- (cadr q) (cadr p)) (sin a))))
;;; Find the nearest managed wall under the pickbox, within 5% of its width.
;; Cache stationary snap geometry only for the duration of this DT/DTB route.
;; The active network cannot be a destination; all other routes stay fixed.
(defun hd:scan-snaps (/ ss i data raw role prevs walls free tol)
  (setq ss (ssget "_X" (list '(0 . "LINE") (cons 410 (hd:space)) '(-3 ("HD_ROUTE2")))) i 0)
  (if ss
    (repeat (sslength ss)
      (setq data (entget (ssname ss i) '("HD_ROUTE2")) i (1+ i))
      (if (setq raw (hd:raw data))
        (progn
          (setq role (hd:raw-role raw))
          (if (or (= role "DIVIDER") (>= (cdr (nth 9 raw)) 0))
            (setq prevs (cons (cons (cdar raw) (cdr (nth (if (= role "DIVIDER") 2 9) raw))) prevs)))
          (cond
            ((= role "DIV-FREE")
             (setq free (cons (list raw (cdr (assoc 10 data)) (cdr (assoc 11 data))) free)))
            ((or (= role "WALL") (and (= role "-") (= "M-DUCT" (cdr (assoc 8 data)))))
             (setq tol (* 0.05 (cdr (nth 6 raw)) (/ (hd:factor (cdr (nth 11 raw))) (hd:factor (cdr (nth 12 raw)))))
                   walls (cons (list raw (cdr (assoc 10 data)) (cdr (assoc 11 data)) tol) walls))))))))
  (list (reverse walls) prevs (reverse free)))
(defun hd:snaps ()
  (cond ((eq hd:snaps-cache 'pending) (setq hd:snaps-cache (hd:scan-snaps)))
        (hd:snaps-cache)
        (T (hd:scan-snaps))))
(defun hd:near-line (point p q tol)
  (and (<= (- (min (car p) (car q)) tol) (car point) (+ (max (car p) (car q)) tol))
       (<= (- (min (cadr p) (cadr q)) tol) (cadr point) (+ (max (cadr p) (cadr q)) tol))))
(defun hd:hit (point / row raw p q a d err best tol found)
  (foreach row (car (hd:snaps))
    (setq raw (car row) p (cadr row) q (caddr row) tol (nth 3 row))
    (if (and (not (equal hd:net (cdar raw)))
             (hd:near-line point p q tol))
      (progn
        (setq a (hd:heading p q) d (hd:dot p point a)
              err (distance point (hd:pt p a d)))
        (if (and (>= d -1e-8) (<= d (+ (distance p q) 1e-8))
                 (<= err tol) (or (not best) (< err best)))
          (setq found raw best err)))))
  (if found (hd:unpack found)))
(defun hd:endhit (point / snaps row raw q a half along perp tol best found)
  (setq snaps (hd:snaps))
  (foreach row (car snaps)
    (setq raw (car row) q (cdr (nth 5 raw)) tol (nth 3 row) half (* 10.0 tol))
    (if (and (not (equal hd:net (cdar raw)))
             (<= (abs (- (car q) (car point))) (+ half tol tol))
             (<= (abs (- (cadr q) (cadr point))) (+ half tol tol)))
      (progn
        (setq a (hd:heading (cdr (nth 4 raw)) q)
              along (abs (hd:dot q point a))
              perp (abs (hd:dot q point (+ a (/ pi 2.0)))))
        (if (and (<= along tol) (<= perp (+ half tol))
                 (or (not best) (< along best))
                 (not (member (cons (cdar raw) (cdr (nth 2 raw))) (cadr snaps))))
          (setq found raw best along)))))
  (if found (hd:unpack found)))
(defun hd:project (point tag / p a)
  (setq p (nth 4 tag) a (hd:heading p (nth 5 tag)))
  (hd:pt p a (hd:dot p point a)))

;;; Recompute bend setbacks and branch openings before changing any entities.
(defun hd:reject (msg) (prompt (strcat "\n" msg)) (setq hd:invalid T))
(defun hd:offset (leg)
  (+ (nth 6 leg) (if (and (/= (nth 5 leg) 0.0) (> (nth 7 leg) 0.0)) (hd:gap) 0.0)))
(defun hd:endcut (idx / i rec cut)
  (setq i 0 cut 0.0)
  (foreach rec hd:records
    (if (equal idx (nth 4 rec)) (setq cut (nth 6 (nth i hd:legs))))
    (setq i (1+ i)))
  cut)
(defun hd:direction (rec) (if (equal -1 (nth 6 rec)) -1 1))
(defun hd:coords (rec p q) (cons p (cons q (cddr rec))))
;;; Move a run and its descendants, or extend one leg and shift its successors.
(defun hd:shift (idx delta extend / i rec changed result)
  (setq i 0)
  (foreach rec hd:records
    (cond
      ((= idx i)
       (setq rec (hd:coords rec (if extend (car rec) (mapcar '+ (car rec) delta))
                            (mapcar '+ (cadr rec) delta))))
      ((or (equal idx (nth 4 rec)) (member (nth 4 rec) changed)
           (and (not extend) (equal idx (nth 5 rec))) (member (nth 5 rec) changed))
       (setq changed (cons i changed)
             rec (hd:coords rec (mapcar '+ (car rec) delta) (mapcar '+ (cadr rec) delta)))))
    (setq result (cons rec result) i (1+ i)))
  (setq hd:records (reverse result) hd:again T))
(defun hd:extend (idx leg amount)
  (hd:shift idx (hd:pt '(0.0 0.0 0.0) (nth 2 leg) amount) T))
;;; Candidate stations are the requested location and both boundaries of each exclusion.
(defun hd:slot (want lo hi left right blocks / choices item x valid best)
  (setq choices (list want lo hi))
  (foreach item blocks
    (setq choices (cons (- (car item) right)
                        (cons (+ (cadr item) left) choices))))
  (foreach x choices
    (setq valid (and (>= x (- lo 1e-8)) (<= x (+ hi 1e-8))))
    (foreach item blocks
      (if (and (< (- x left) (- (cadr item) 1e-8))
               (> (+ x right) (+ (car item) 1e-8)))
        (setq valid nil)))
    (if (and valid (or (not best) (< (abs (- x want)) (abs (- best want)))))
      (setq best x)))
  best)
(defun hd:place (idx leg host / main a w half sign left right want low high mid d blocks gap x)
  (setq main (nth host hd:legs) a (nth 2 main) w (hd:width (nth 4 leg)) half (* 0.5 w)
        sign (if (> (sin (- (nth 2 leg) a)) 0) 1.0 -1.0)
        left half right half
        want (hd:dot (car main) (car leg) a)
        low (+ (hd:offset main) (nth 7 main))
        high (- (distance (car main) (cadr main)) (hd:endcut host)))
  ;; Equal-width branches use the same one-sided collar as reducing branches.
  (if (= 1 (hd:direction (nth host hd:records)))
      (setq left (+ left (hd:gap))) (setq right (+ right (hd:gap))))
  (if (nth 8 main)
    (progn
      (setq mid (* 0.5 (+ low high)) d (* 0.25 (hd:width (nth 4 main))))
      (setq blocks (list (list (- mid d) (+ mid d))))))
  (foreach gap hd:gaps
    (if (and (= host (car gap)) (> (* sign (cadr gap)) 0.0))
      (setq blocks (cons (list (nth 2 gap) (nth 3 gap)) blocks))))
  (setq x (hd:slot want (+ low left) (- high right)
                   left right blocks))
  (cond
    ((null x) (hd:extend host main (+ left right)))
    ((not (equal want x 1e-8))
     (hd:shift idx (hd:pt '(0.0 0.0 0.0) a (- x want)) nil))
    (T (setq hd:gaps (cons (list host sign (- x left) (+ x right) idx) hd:gaps)))))

;;; End splits. Left and right are relative to the incoming centreline.
(defun hd:div-p (rec) (member (nth 3 rec) '("DIV-LB" "DIV-RB" "DIV-LS" "DIV-RS" "DIV-LBB" "DIV-LBS" "DIV-LSB")))
(defun hd:div-at (idx rows / rec found)
  (foreach rec rows
    (if (and (equal idx (nth 5 rec)) (hd:div-p rec)) (setq found T)))
  found)
(defun hd:with-flow (rec flow / sz)
  (setq sz (nth 2 rec))
  (append (list (car rec) (cadr rec) (list (car sz) (cadr sz) flow)) (cdddr rec)))
;;; Only branch 1 sizes the split. Branch 2 uses the geometric remainder.
(defun hd:div-leg (rows host code sz deg / main inlet total flow width sign turn a p cut len other first)
  (setq main (nth host rows) inlet (nth 2 main) total (caddr inlet) flow (caddr sz)
        sign (if (= "L" (substr code 5 1)) 1.0 -1.0))
  (if (= sign 1.0)
    (setq first flow)
    (progn
      (setq first 0.0)
      (foreach other rows
        (if (and (equal host (nth 5 other)) (hd:div-p other) (= "L" (substr (nth 3 other) 5 1)))
          (setq first (caddr (nth 2 other)))))))
  (if (or (not total) (not first) (>= first total))
    (progn (hd:reject "Branch 1 airflow must be less than the main airflow.") nil)
    (progn
      (setq width (/ (* (car inlet) first) total))
      (if (= sign -1.0) (setq width (- (car inlet) width)))
      (setq
            turn (if (= "B" (substr code 6 1)) (* sign 0.5 pi) 0.0)
            a (hd:heading (car main) (cadr main))
            p (hd:side (cadr main) a (* sign 0.5 hd:k (- (car inlet) width)))
            inlet (list width (cadr inlet) flow)
            len (hd:transition inlet sz deg)
            cut (if (= turn 0.0) (if (> len 0.0) (hd:mm 300.0) 0.0)
                    (+ (hd:mm 150.0) (* 0.5 hd:k width))))
      (if (/= turn 0.0) (setq p (hd:pt p a cut)))
      (list p nil (+ a turn) inlet sz turn cut len nil 0.0))))
(defun hd:div-pass (i rec / leg p q delta)
  (if (setq leg (hd:div-leg hd:records (nth 5 rec) (nth 3 rec) (nth 2 rec) (hd:degrees rec)))
    (progn
      (setq p (car leg) q (hd:pt p (nth 2 leg) (distance (car rec) (cadr rec)))
            delta (mapcar '- q (cadr rec)))
      (if (not (equal delta '(0 0 0) 1e-7)) (hd:shift i delta T))
      (setq hd:records (subst (hd:coords rec p q) (nth i hd:records) hd:records)
            hd:legs (append hd:legs (list (hd:coords leg p q)))))))
;;; The last character of the first outlet code stores branch 2's direction.
(defun hd:reserved (idx rows / rec left right)
  (foreach rec rows
    (if (and (equal (nth 5 rec) idx) (hd:div-p rec))
      (if (= "L" (substr (nth 3 rec) 5 1)) (setq left rec) (setq right rec))))
  (if (and left (not right) (= 7 (strlen (nth 3 left))))
    (list (strcat "DIV-R" (substr (nth 3 left) 7 1))
          (- 1.0 (/ (caddr (nth 2 left)) (caddr (nth 2 (nth idx rows))))))))
(defun hd:outlet-seam (pt a half / hd:role slot low boundary)
  (cond
    ((setq slot (hd:reserved hd:index hd:records))
     (setq low (hd:side pt a (- half))
           boundary (hd:side low a (* 2.0 half (cadr slot)))
           hd:role "DIVIDER")
     (hd:line boundary (hd:side pt a half) (hd:ductlayer))
     (setq hd:role "DIV-FREE")
     (hd:line low boundary (hd:ductlayer)))
    (T (setq hd:role (if (hd:div-at hd:index hd:records) "DIVIDER" "CAP-OUT"))
       (hd:seam pt a half))))
(defun hd:free-hit (pt / row p q d tol best found)
  (setq tol (max (hd:mm 2.0) (* (getvar "PICKBOX") (/ (getvar "VIEWSIZE") (cadr (getvar "SCREENSIZE"))))))
  (foreach row (caddr (hd:snaps))
    (setq p (cadr row) q (caddr row)
          d (distance pt (hd:pt p (hd:heading p q)
                  (max 0.0 (min (distance p q) (hd:dot p pt (hd:heading p q)))))))
    (if (and (<= d tol) (or (not best) (< d best))) (setq best d found (car row))))
  (if found (hd:unpack found)))
(defun hd:route-div (idx code sz / hd:snaps-cache)
  (setq hd:snaps-cache 'pending)
  (hd:route nil sz nil nil hd:taper hd:labels
            (list idx code hd:base hd:original hd:layer hd:net)))
(defun hd:resume-div (tag sz / hd:base hd:original hd:net hd:layer hd:taper hd:labels idx slot scale)
  (setq scale hd:k)
  (if (and (= hd:dwg (nth 12 tag)) (setq tag (hd:fetch tag))
           (setq idx (nth 2 tag)) (setq slot (hd:reserved idx hd:base)))
    (progn
      (setq sz (hd:scale-size sz (/ scale hd:k)))
      (prompt (strcat "\nBranch 2 connected. Using " (hd:flow-string (caddr sz)) "."))
      (hd:route-div idx (car slot) sz))
    (prompt "\nCannot connect this split. Check the drawing units and main duct.")))
(defun c:DUCTBRANCH (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels pick tag idx main total style flow width left)
  (defun *error* (msg) (hd:cancel msg))
  (if (and (setq pick (entsel "\nSelect the final straight of the main duct: "))
           (setq tag (hd:read (car pick))) (setq tag (hd:fetch tag)))
    (progn
      (setq idx (nth 2 tag) main (nth idx hd:base) hd:records hd:base)
      (if (or (not (hd:terminal-p idx)) (hd:div-at idx hd:records))
        (prompt "\nSelect a free downstream end.")
        (progn
          (setq total (caddr (nth 2 main)))
          (if (not total)
            (progn
              (prompt "\nMain duct")
              (setq total (hd:air nil) main (hd:with-flow main total))
              (hd:replace-rec idx main)))
          (setq style (hd:choice "Looking downstream, which outlets turn? [Both/Left/Right]" "Both Left Right" "Both"))
          (while (or (not flow) (>= flow total))
            (initget 7)
            (setq flow (/ (getreal (strcat "\nBranch 1 (left) airflow (" (hd:rate-label) "), less than " (hd:flow-string total) ": ")) (hd:rate-factor))))
          (setq width (/ (* flow (car (nth 2 main))) total))
          (prompt (strcat "\nOpening widths: " (hd:decimal width) " + "
                          (hd:decimal (- (car (nth 2 main)) width)) " " hd:unit
                          "\nBranch 1 (left), size after reducer:"))
          (setq left (append (hd:dims (nth 2 main)) (list flow)))
          (hd:route-div idx (cond ((= style "Right") "DIV-LSB")
                                  ((= style "Left") "DIV-LBS") (T "DIV-LBB")) left)))))
  (princ))
(defun c:DTB () (c:DUCTBRANCH))
(defun hd:pass (/ i rec prev chain leg host main a b p q reach raw low endcut need extra)
  (setq hd:legs nil hd:gaps nil i 0)
  (foreach rec hd:records
    (if (not (or hd:invalid hd:again))
      (if (hd:div-p rec) (hd:div-pass i rec)
      (progn
        (setq prev (nth 4 rec) host (nth 5 rec) chain (if prev (list (nth prev hd:legs)))
              p (car rec) q (cadr rec))
        (if host
          (progn
            (setq main (nth host hd:legs) a (nth 2 main)
                  b (hd:dot p q (+ a (/ pi 2.0)))
                  p (hd:pt (car main) a (hd:dot (car main) p a))
                  q (hd:side p a b))
            (if (not (and (equal p (car rec) 1e-8) (equal q (cadr rec) 1e-8)))
              (progn
                (hd:shift i (mapcar '- q (cadr rec)) T)
                (setq hd:records (subst (hd:coords rec p q) (nth i hd:records) hd:records))))))
        (if (equal p q 1e-8) (hd:reject "Pick a point away from the duct axis."))
        (if (not hd:invalid)
          (progn
            (setq raw (hd:add chain p q
                        (if (nth 8 rec) (list (/ (nth 8 rec) hd:k) (cadr (nth 2 rec))) (nth 2 rec))
                        (nth 2 rec) (nth 3 rec) (hd:degrees rec)))
            (if (= (length raw) (length chain)) (setq hd:invalid T)
              (progn
                (setq leg (car raw))
                (if host
                  (progn
                    (setq reach (+ (* 0.5 (hd:width (nth 4 main))) (hd:gap)))
                    (setq leg (list p q (nth 2 leg) (nth 3 leg) (nth 4 leg) 0.0 reach 0.0 (nth 3 rec) 0.0))))
                (setq hd:legs (append hd:legs (list leg))))))))))
    (setq i (1+ i)))
  (setq i 0)
  (foreach leg hd:legs
    (if (not (or hd:invalid hd:again))
      (progn
        (setq low (+ (hd:offset leg) (nth 7 leg)) endcut (hd:endcut i)
              need (+ low endcut
                (if (nth 8 leg) (* 0.5 (hd:width (nth 4 leg))) 0.0))
              extra (- need (distance (car leg) (cadr leg))))
        (if (> extra 1e-8) (hd:extend i leg extra))
        (if (and (not hd:again) (not (hd:div-p (nth i hd:records))) (setq host (nth 5 (nth i hd:records)))) (hd:place i leg host))))
    (setq i (1+ i))))
(defun hd:build (/ hd:again count)
  (setq hd:invalid nil hd:again T count 0)
  (while (and hd:again (not hd:invalid) (< count (+ 12 (* 5 (length hd:records)))))
    (setq hd:again nil count (1+ count))
    (hd:pass))
  (if (and hd:again (not hd:invalid)) (hd:reject "Cannot resolve fitting clearance."))
  (if (and (> count 1) (not hd:invalid)) (prompt "\nAdjusted layout for perpendicular collars."))
  (not hd:invalid))

(defun hd:wall (p a low high side w / hd:role base)
  (setq hd:role "WALL" base (hd:side p a (* side w)))
  (hd:line (hd:pt base a low) (hd:pt base a high) (hd:ductlayer)))
(defun hd:labelside (/ gap value)
  (setq value 0.77)
  (foreach gap hd:gaps
    (if (and (= hd:index (car gap)) (> (cadr gap) 0)) (setq value -0.77)))
  value)
(defun hd:neck (leg / gap main sign a b base mid half hd:role)
  (setq hd:role "NECK")
  (foreach gap hd:gaps
    (if (= hd:index (nth 4 gap))
      (progn
        (setq main (nth (car gap) hd:legs) sign (cadr gap) a (nth 2 main) b (nth 2 leg)
              base (hd:side (car main) a (* sign 0.5 (hd:width (nth 4 main))))
              mid (hd:pt (car leg) b (nth 6 leg)) half (* 0.5 (hd:width (nth 4 leg))))
        (hd:line (hd:pt base a (nth 2 gap)) (hd:side mid b (* sign half)) (hd:ductlayer))
        (hd:line (hd:pt base a (nth 3 gap)) (hd:side mid b (* -1.0 sign half)) (hd:ductlayer))
        (if (= (nth 7 leg) 0.0) (hd:seam mid b half))))))
(defun hd:begin ()
  (if (= 1 (logand 9 (getvar "UNDOCTL")))
    (progn (command "_.UNDO" "_Begin") (setq hd:group T)))
  (regapp "HD_ROUTE2")
  (hd:layers))
(defun hd:restore (/ obj)
  (hd:clear)
  (foreach obj hd:hidden (if (null (entget obj)) (entdel obj)))
  (setq hd:hidden nil))
(defun hd:finish (success)
  (if (and success (not hd:failed))
    (setq hd:made nil hd:hidden nil)
    (hd:restore))
  (if hd:group (progn (command "_.UNDO" "_End") (setq hd:group nil))))
(defun hd:end-on-cancel ()
  (if (car (atoms-family 1 '("COMMAND-S")))
    (command-s "_.UNDO" "_End")
    (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))))
(defun hd:cancel (msg)
  (hd:restore)
  (if hd:group (hd:end-on-cancel))
  (prompt (strcat "\nDUCT cancelled: " msg)) (princ))
(defun hd:render (/ hd:mitres hd:tail-shifts hd:mouths hd:index hd:record obj leg room specs)
  (if (and (hd:build) (hd:ins-check))
    (progn
      (hd:clear)
      (hd:ins-mitres)
      (setq hd:index 0 hd:mouths (hd:make-mouths))
      (foreach hd:record hd:records
        (setq leg (nth hd:index hd:legs))
        (if (nth 9 hd:record)
          (progn
            (setq room (- (distance (car leg) (cadr leg)) (hd:offset leg) (nth 7 leg) (hd:endcut hd:index)))
            (if (setq specs (hd:damper-layout (nth 9 hd:record) room hd:index))
              (setq hd:record (hd:damper-rec hd:record specs))
              (progn (prompt "\nInsufficient space for dampers.") (setq hd:failed T)))))
        (if (not hd:failed) (hd:draw (list leg) (hd:endcut hd:index)))
        (setq hd:index (1+ hd:index)))
      (if (and (not hd:failed) (not hd:hidden))
        (foreach obj hd:original
          (if (entdel obj) (setq hd:hidden (cons obj hd:hidden)) (setq hd:failed T))))
      (if hd:failed (prompt "\nCannot replace entities. Check locked layers."))
      (not hd:failed))))
(defun hd:flat (pt z / v)
  (setq v (trans pt 1 0))
  (list (car v) (cadr v) z))
;;; --- Interactive routing, start/end connections, and duct commands ---
(defun hd:drop (n rows) (repeat n (setq rows (cdr rows))) rows)
(defun hd:can-extend (prev-rec p q sz acc / a0 a1 d)
  (setq a0 (hd:heading (car prev-rec) (cadr prev-rec))
        a1 (hd:heading p q)
        d (atan (sin (- a1 a0)) (cos (- a1 a0))))
  (and (not acc)
       (not (equal p q 1e-8))
       (< (abs d) 1e-6)
       (equal sz (nth 2 prev-rec) 1e-6)))
(defun hd:shift-prev (items prev-idx base-len / j item res)
  (setq j 0)
  (foreach item items
    (setq res (cons (list (car item) (cadr item) (nth 2 item) (nth 3 item)
                          (if (= j 0) prev-idx (+ base-len (1- j))) nil) res)
          j (1+ j)))
  (reverse res))
(defun hd:reverse-run (items startpt host prev-idx base-len scale / i start item sz res)
  (setq i 0)
  (foreach item items
    (setq start (if (= i 0) startpt (cadr item))
          sz (hd:scale-size (nth 2 item) scale)
          res (cons (list start (car item) sz (nth 3 item)
                          (if (= i 0) prev-idx (+ base-len (1- i)))
                          (if (= i 0) host)) res)
          i (1+ i)))
  (reverse res))
(defun hd:connect-end (items endtag ratio / saved ok rev)
  (setq saved (list hd:net hd:original hd:base hd:unit hd:dwg hd:k hd:taper hd:labels hd:layer hd:records))
  (if (not (= hd:dwg (nth 12 endtag)))
    (prompt "\nMatch the existing network drawing units.")
    (progn
      (setq hd:net nil hd:original nil hd:base nil hd:layer nil)
      (if (setq endtag (hd:fetch endtag))
        (progn
          (setq rev (hd:reverse-run items (hd:project (cadr (car items)) endtag)
                                    (nth 2 endtag) nil (length hd:base) (/ ratio hd:k))
                hd:records (append hd:base rev))
          (if (hd:layers) (setq ok (hd:render)))))))
  (if (not ok)
    (setq hd:net (nth 0 saved) hd:original (nth 1 saved) hd:base (nth 2 saved)
          hd:unit (nth 3 saved) hd:dwg (nth 4 saved) hd:k (nth 5 saved)
          hd:taper (nth 6 saved) hd:labels (nth 7 saved) hd:layer (nth 8 saved)
          hd:records (nth 9 saved)))
  ok)
(defun hd:connect-endpt (items endpt ratio / saved ok rev prev-idx prev-rec first)
  (setq saved (list hd:net hd:original hd:base hd:unit hd:dwg hd:k hd:taper hd:labels hd:layer hd:records))
  (if (not (= hd:dwg (nth 12 endpt)))
    (prompt "\nMatch the existing network drawing units.")
    (progn
      (setq hd:net nil hd:original nil hd:base nil hd:layer nil)
      (if (setq endpt (hd:fetch endpt))
        (progn
          (setq prev-idx (nth 2 endpt) prev-rec (nth prev-idx hd:base)
                rev (hd:reverse-run items (nth 5 endpt) nil prev-idx (length hd:base) (/ ratio hd:k))
                first (car rev))
          (if (hd:can-extend prev-rec (car first) (cadr first) (nth 2 first) (nth 3 first))
            (progn
              (hd:replace-rec prev-idx (hd:coords prev-rec (car prev-rec) (cadr first)))
              (setq rev (hd:shift-prev (cdr rev) prev-idx (length hd:base)))))
          (setq hd:records (append hd:base rev))
          (if (hd:layers) (setq ok (hd:render)))))))
  (if (not ok)
    (setq hd:net (nth 0 saved) hd:original (nth 1 saved) hd:base (nth 2 saved)
          hd:unit (nth 3 saved) hd:dwg (nth 4 saved) hd:k (nth 5 saved)
          hd:taper (nth 6 saved) hd:labels (nth 7 saved) hd:layer (nth 8 saved)
          hd:records (nth 9 saved)))
  ok)
(defun hd:route (origin initial tag endstart taper labels div / divleg axis dist slot *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group
                 hd:layer hd:taper hd:labels hd:open p q sz input acc done run rec host start-prev connected ratio ok endtag endpt history snap prev-idx prev-rec waiting)
  (defun *error* (msg)
    ;; Only commit a complete preview when the user cancels a prompt.
    (if (and waiting history hd:made (not hd:failed)
             (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*"))
      (progn
        (setq hd:last (if run (nth 2 (car run)) sz) hd:made nil hd:hidden nil)
        (if hd:group (hd:end-on-cancel))
        (prompt "\nDuct finished at last accepted point."))
      (hd:cancel msg))
    (princ))
  (setq hd:taper taper hd:labels labels hd:open nil
        acc nil ratio hd:k ok T)
  (cond
    (div
     (setq host (car div) connected T hd:base (nth 2 div) hd:original (nth 3 div)
           hd:layer (nth 4 div) hd:net (nth 5 div) origin (cadr (nth host hd:base))))
    (endstart
     (if (and (= hd:dwg (nth 12 endstart)) (setq endstart (hd:fetch endstart)))
       (progn
         (setq start-prev (nth 2 endstart) connected T origin (nth 5 endstart)
               initial (hd:scale-size initial (/ ratio hd:k)))
         (prompt (strcat "\nConnected to duct end. Pick next centreline point. Network units: " hd:unit)))
       (progn (if (and endstart (/= hd:dwg (nth 12 endstart))) (prompt "\nMatch the existing network drawing units."))
              (setq ok nil))))
    (tag
     (if (and (= hd:dwg (nth 12 tag)) (setq tag (hd:fetch tag)))
       (progn
         (setq host (nth 2 tag) connected T origin (hd:project origin tag)
               initial (hd:scale-size initial (/ ratio hd:k)))
         (prompt (strcat "\nConnected to straight. Pick branch direction. Network units: " hd:unit)))
       (progn (if (and tag (/= hd:dwg (nth 12 tag))) (prompt "\nMatch the existing network drawing units."))
              (setq ok nil)))))
  (setq p origin sz initial)
  (if (and ok (hd:begin))
    (while (and (not done) (not hd:failed))
      (if (and div (null run))
        (setq divleg (hd:div-leg hd:base host (cadr div) sz hd:taper)
              axis (nth 2 divleg)
              p (hd:pt (car divleg) axis (+ (hd:offset divleg) (nth 7 divleg)))))
      (setq waiting T)
      (initget 1024 "Size Undo")
      (setq input (getpoint (trans p 0 1)
        (strcat "\n" (hd:fmt sz) (if (and div (null run)) " Pick first point beyond the fitting" " Next centreline point")
                " [Size/Undo] <Enter or Esc to finish>: ")))
      (cond
        ((null input) (setq waiting nil done T))
        ((= input "Size") (setq sz (if (and div (null run)) (append (hd:dims sz) (cddr sz)) (hd:size sz))))
        ((= input "Undo")
         (setq waiting nil)
         (if history
           (progn
             (setq snap (car history) history (cdr history)
                   hd:base (nth 0 snap) run (nth 1 snap) p (nth 2 snap) sz (nth 3 snap) acc nil)
             (if history
               (progn (setq hd:records (append hd:base (reverse run))) (hd:render))
               (hd:restore)))
           (hd:restore)))
        (T
         (setq waiting nil q (hd:flat input (caddr origin))
               endpt (hd:endhit (trans input 1 0))
               endtag (if (not endpt) (hd:hit (trans input 1 0))))
         (if (and endpt hd:net (equal (car endpt) hd:net)) (setq endpt nil))
         (if (and endtag hd:net (equal (car endtag) hd:net)) (setq endtag nil))
         (cond
           ((and div (null run))
            (setq dist (hd:dot p q axis))
            (if (<= dist 1e-8)
              (prompt "\nPick farther along the outlet, past the fitting.")
              (progn
                (setq snap (list hd:base run p sz)
                      rec (list (car divleg) (hd:pt p axis dist) sz (cadr div) nil host 1 hd:taper)
                      hd:records (append hd:base (list rec)))
                (if (hd:render)
                  (setq history (cons snap history)
                        run (reverse (hd:drop (length hd:base) hd:records)) p (cadar run))))))
           ((equal p q 1e-9) (prompt "\nPick a different point."))
           ((and (or endpt endtag) connected)
            (prompt "\nAlready connected to a duct. Cannot connect both ends or two ducts; pick another point."))
           (endpt
            (setq rec (list p q sz acc (if run (1- (+ (length hd:base) (length run)))) nil))
            (if (hd:connect-endpt (cons rec run) endpt ratio)
              (progn
                (setq history (cons (list hd:base run p sz) history)
                      run (reverse (hd:drop (length hd:base) hd:records))
                      p (if run (cadar run) (cadr (nth (nth 2 endpt) hd:base)))
                      acc nil done T)
                (prompt (strcat "\nConnected end to duct. Network units: " hd:unit)))))
           (endtag
            (setq rec (list p q sz acc (if run (1- (+ (length hd:base) (length run)))) nil))
            (if (hd:connect-end (cons rec run) endtag ratio)
              (progn
                (setq history (cons (list hd:base run p sz) history)
                      run (reverse (hd:drop (length hd:base) hd:records))
                      p (cadar run) acc nil done T)
                (prompt (strcat "\nConnected end to straight. Network units: " hd:unit)))))
           ((and (null run) start-prev (hd:can-extend (nth start-prev hd:base) p q sz acc))
            (setq snap (list hd:base run p sz)
                  prev-rec (nth start-prev hd:base))
            (hd:replace-rec start-prev (hd:coords prev-rec (car prev-rec) q))
            (setq hd:records hd:base)
            (if (hd:render)
              (setq history (cons snap history) p q acc nil)
              (setq hd:base (nth 0 snap) hd:records hd:base)))
           (T
            (setq snap (list hd:base run p sz)
                  prev-idx (if run (1- (+ (length hd:base) (length run))) start-prev)
                  rec (list p q sz acc prev-idx (if (and (null run) (null start-prev)) host))
                  hd:records (append hd:base (reverse (cons rec run))))
            (if (hd:render)
              (setq history (cons snap history)
                    run (reverse (hd:drop (length hd:base) hd:records))
                    p (cadar run) acc nil))))))))
  (hd:finish history)
  (if (and history (not hd:failed))
    (progn (setq hd:last (if run (nth 2 (car run)) sz))
           (if (and div (setq slot (hd:reserved host hd:records)))
             (prompt "\nUse DT on the remaining outlet seam to draw branch 2."))
           (prompt (strcat "\nSaved " (itoa (length history)) " connected action(s)."))))
  (princ))
(defun c:DUCT (/ *error* initial origin tag endstart reserved hd:snaps-cache hd:net)
  (defun *error* (msg) (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*")) (prompt msg)) (princ))
  (hd:setup)
  (setq initial (hd:size hd:last) hd:snaps-cache 'pending)
  (initget "Free")
  (setq origin (getpoint "\nStart centreline or snap to a DUCT wall for a branch [Free]: "))
  (cond ((= origin "Free") (setq origin (getpoint "\nIndependent start point: ")))
        ((and origin (setq reserved (hd:free-hit (trans origin 1 0)))) nil)
        (origin
         (setq endstart (hd:endhit (trans origin 1 0)))
         (if (not endstart) (setq tag (hd:hit (trans origin 1 0))))))
  (cond (reserved (hd:resume-div reserved initial))
        (origin (hd:route (trans origin 1 0) initial tag endstart hd:taper hd:labels nil)))
  (princ))
;;; --- Resize and plain-line linking commands ---
(defun hd:root (idx)
  (while (nth 4 (nth idx hd:base)) (setq idx (nth 4 (nth idx hd:base))))
  idx)
(defun hd:properties-source () '(
"ductprops : dialog {"
" label = \"Duct Properties\";"
" : boxed_radio_row {"
"  label = \"Apply to\";"
"  : radio_button { key = \"segment\"; label = \"Selected segment\"; value = \"1\"; }"
"  : radio_button { key = \"run\"; label = \"Whole run\"; }"
" }"
" : boxed_column {"
"  label = \"Selected segment\";"
"  : row {"
"   : toggle { key = \"use0\"; label = \"Width\"; width = 24; fixed_width = true; }"
"   : edit_box { key = \"val0\"; edit_width = 16; }"
"   : text { key = \"unit0\"; width = 12; }"
"  }"
"  : row {"
"   : toggle { key = \"use1\"; label = \"Height\"; width = 24; fixed_width = true; }"
"   : edit_box { key = \"val1\"; edit_width = 16; }"
"   : text { key = \"unit1\"; width = 12; }"
"  }"
"  : row {"
"   : toggle { key = \"use2\"; label = \"Airflow\"; width = 24; fixed_width = true; }"
"   : edit_box { key = \"val2\"; edit_width = 16; }"
"   : text { key = \"unit2\"; width = 12; }"
"  }"
"  : row {"
"   : toggle { key = \"use3\"; label = \"Insulation thickness\"; width = 24; fixed_width = true; }"
"   : edit_box { key = \"val3\"; edit_width = 16; }"
"   : text { key = \"unit3\"; width = 12; }"
"  }"
"  : text { key = \"hint\"; width = 56; }"
" }"
" : text { label = \"Check a property to edit it. Only checked values apply.\"; }"
" : text { key = \"msg\"; width = 56; }"
" ok_cancel;"
"}"
))

;; Dialog values use the selected network's flow style and drawing's duct unit.
(defun hd:property-values (rec / sz ip mm)
  (setq sz (nth 2 rec) ip (hd:ip rec) mm (mapcar 'cadr (cdr ip)))
  (if (or (nth 4 rec) (nth 5 rec)) (setq mm (cons (car ip) mm)))
  (list (car sz) (cadr sz) (caddr sz)
        (if (equal (apply 'min mm) (apply 'max mm) 1e-8) (car mm))))
(defun hd:property-toggle (i / k key)
  (setq k (itoa i) key (strcat "val" k))
  (if (= "1" (get_tile (strcat "use" k)))
    (progn (mode_tile key 0) (mode_tile key 2) (mode_tile key 3))
    (progn (set_tile key (nth i hd:shown)) (mode_tile key 1)))
  (set_tile "msg" ""))
(defun hd:property-ok (/ i key v changes invalid)
  (setq i 0)
  (while (and (< i 4) (not invalid))
    (setq key (strcat "val" (itoa i)) v nil)
    (if (= "1" (get_tile (strcat "use" (itoa i))))
      (progn
        ;; Reusing a displayed value must not round the original.
        (setq v (if (= (get_tile key) (nth i hd:shown)) (nth i hd:values)
                  (if (setq v (hd:parse-num key)) (/ v (nth i hd:factors)))))
        (if (or (null v) (< v 0.0) (and (< i 3) (= v 0.0)))
          (progn
            (setq invalid T)
            (hd:warn (if (= i 3) "Enter a thickness of zero or more."
                       "Width, height and airflow must be positive numbers."))
            (mode_tile key 2)))))
    (setq changes (cons v changes) i (1+ i)))
  (if (not invalid)
    (progn
      (if (vl-some 'numberp changes)
        (setq hd:edits (reverse changes) scope (if (= "1" (get_tile "run")) "Run" "Segment")))
      (done_dialog 1))))
(defun hd:properties (rec / line hd:values hd:factors hd:shown i k u val txt)
  (setq hd:file (vl-filename-mktemp "DuctProperties" nil ".dcl") hd:out (open hd:file "w"))
  (foreach line (hd:properties-source) (write-line line hd:out))
  (close hd:out)
  (setq hd:out nil hd:dlg (load_dialog hd:file))
  (if (and (> hd:dlg 0) (new_dialog "ductprops" hd:dlg))
    (progn
      (setq hd:values (hd:property-values rec)
            hd:factors (list 1.0 1.0 (hd:rate-factor) (/ 1.0 (hd:factor hd:unit)))
            u (cadr (assoc hd:unit '(("MM" "mm") ("Cm" "cm") ("MEters" "m") ("Inches" "in") ("Feet" "ft"))))
            i 0)
      (foreach val hd:values
        (setq k (itoa i) txt (cond (val (hd:decimal (* val (nth i hd:factors))))
                                   ((= i 3) "Mixed") (T "Unset"))
              hd:shown (append hd:shown (list txt)))
        (set_tile (strcat "val" k) txt)
        (set_tile (strcat "unit" k) (if (= i 2) (hd:rate-label) u))
        (mode_tile (strcat "val" k) 1)
        (action_tile (strcat "use" k) (strcat "(hd:property-toggle " k ")"))
        (setq i (1+ i)))
      (set_tile "hint" (if (nth 3 hd:values) "Enter 0 to remove insulation."
                         "Mixed thicknesses. Enter one value to replace them."))
      (action_tile "accept" "(hd:property-ok)")
      (action_tile "cancel" "(done_dialog 0)")
      (start_dialog))
    (prompt "\nUnable to open Duct Properties."))
  (hd:close-ui))
(defun hd:resize (tag scope edits / idx root i rec sz air mm)
  (setq idx (nth 2 tag) root (hd:root idx) i 0 mm (nth 3 edits))
  (foreach rec hd:base
    (if (or (= i idx) (and (= scope "Run") (= root (hd:root i))))
      (progn
        (setq sz (nth 2 rec) air (cond ((caddr edits)) ((caddr sz)))
              sz (append (list (cond ((car edits)) ((car sz))) (cond ((cadr edits)) ((cadr sz))))
                         (if air (list air)))
              rec (hd:chg 2 sz rec))
        (if mm (setq rec (hd:ip-set rec (list mm (list 1.0 mm)))))))
    (setq hd:records (cons rec hd:records) i (1+ i)))
  (setq hd:records (reverse hd:records))
  (hd:render))
(defun c:DUCTRESIZE (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels
                       pick tag scope hd:edits hd:file hd:out hd:dlg success)
  (defun *error* (msg) (hd:close-ui) (hd:cancel msg))
  (if (setq pick (entsel "\nSelect a managed duct wall, size note or fitting: "))
    (cond
      ((not (setq tag (hd:read (car pick))))
       (prompt "\nUnmanaged geometry. Use DTL to link the walls and fittings first."))
      ((setq tag (hd:fetch tag))
       (hd:properties (nth (nth 2 tag) hd:base))
       (if hd:edits
         (progn
           (if (hd:begin) (setq success (hd:resize tag scope hd:edits)))
           (hd:finish success)
           (prompt (if success "\nConnected fittings updated." "\nOriginal network retained.")))))))
  (princ))

;;; DTL pieces have two mouths (pairs of corners), type, payload, sources and reversal flag.
(defun hd:average (p q) (mapcar '(lambda (x y) (* 0.5 (+ x y))) p q))
(defun hd:middle (mouth) (hd:average (car mouth) (cadr mouth)))
(defun hd:span (mouth) (distance (car mouth) (cadr mouth)))
(defun hd:mates (a b)
  (or (equal a b hd:tol) (equal a (reverse b) hd:tol)))
(defun hd:flip (part)
  (list (cadr part) (car part) (nth 2 part) (nth 3 part) (nth 4 part) (not (nth 5 part))))
(defun hd:edge (obj / d c r)
  (setq d (entget obj) c (cdr (assoc 10 d)) r (cdr (assoc 40 d)))
  (if r
    (list (hd:pt c (cdr (assoc 50 d)) r) (hd:pt c (cdr (assoc 51 d)) r) obj c r)
    (list c (cdr (assoc 11 d)) obj)))
(defun hd:pair (e f / a b p q ang w v deg ctr node)
  (setq a (list (car e) (car f)) b (list (cadr e) (cadr f))
        p (hd:middle a) q (hd:middle b) w (hd:span a) v (hd:span b))
  (if (and (> w hd:tol) (> v hd:tol) (> (distance p q) hd:tol)
           (equal (caddar e) (caddar f) hd:tol)
           (equal (caddar e) (caddr (cadr e)) hd:tol)
           (equal (caddar f) (caddr (cadr f)) hd:tol))
    (cond
      ((and (setq ctr (nth 3 e)) (equal ctr (nth 3 f) hd:tol)
            (equal (min (nth 4 e) (nth 4 f)) (hd:mm 150.0) hd:tol)
            (equal w (abs (- (nth 4 e) (nth 4 f))) hd:tol) (equal w v hd:tol)
            (> (sin (- (hd:heading ctr q) (hd:heading ctr p))) 1e-7)
            (setq node (inters p (hd:side p (hd:heading ctr p) w)
                               q (hd:side q (hd:heading ctr q) w) nil)))
       (list a b 'bend node (list (caddr e) (caddr f))))
      ((and (null (nth 3 e)) (null (nth 3 f))
            (setq ang (hd:heading p q))
            (< (abs (hd:dot (car a) (cadr a) ang)) hd:tol)
            (< (abs (hd:dot (car b) (cadr b) ang)) hd:tol)
            (> (* (hd:dot p (car a) (+ ang (/ pi 2.0)))
                  (hd:dot q (car b) (+ ang (/ pi 2.0)))) 0))
       (setq deg (* (/ 180.0 pi) (atan (distance p q) (* 0.5 (abs (- w v))))))
       (if (>= deg 59.99999)
         (list a b (if (equal w v hd:tol) 'straight 'taper) (max 60.0 deg)
               (list (caddr e) (caddr f))))))))
(defun hd:mouth (rec pt / a h)
  (setq a (hd:heading (car rec) (cadr rec))
        h (* 0.5 (if (and (nth 8 rec) (equal pt (car rec))) (nth 8 rec) (hd:width (nth 2 rec)))))
  (list (hd:side pt a h) (hd:side pt a (- h))))
;;; A selected managed component represents its complete network, branches included.
(defun hd:managed (tag / hd:sty hd:original hd:base hd:layer hd:net hd:k hd:unit hd:dwg hd:labels hd:taper i tail first lastrec loaded)
  (setq loaded (hd:fetch tag))
  (if (and loaded (= (nth 3 tag) (length hd:base)) (= hd:dwg hd:linkdwg)
           (= hd:unit hd:linkunit) (hd:layers))
    (progn
      (setq i 0 first (car hd:base))
      (repeat (length hd:base)
        (if (= 0 (hd:root i)) (setq tail i))
        (setq i (1+ i)))
      (setq lastrec (nth tail hd:base))
      (list (hd:mouth first (car first)) (hd:mouth lastrec (cadr lastrec))
            'network (list hd:base tail) hd:original))))
(defun hd:reverse-path (path / out part)
  (foreach part path (setq out (cons (hd:flip part) out))) out)
(defun hd:grow (path parts / more part mouth found)
  (setq more T)
  (while more
    (setq mouth (car (car path)) more nil found nil)
    (foreach part parts
      (if (and (not found) (not (vl-some '(lambda (obj) (member obj hd:used)) (nth 4 part))))
        (cond ((hd:mates mouth (cadr part)) (setq found part))
              ((hd:mates mouth (car part)) (setq found (hd:flip part))))))
    (if found
      (setq path (cons found path) hd:used (append (nth 4 found) hd:used) more T)))
  path)
(defun hd:trace (parts edges / seed path hd:used ok edge mouths part)
  (while (and parts (not ok))
    (setq seed (car parts) hd:used (nth 4 seed)
          path (hd:grow (list seed) hd:pool)
          path (hd:reverse-path (hd:grow (hd:reverse-path path) hd:pool))
          ok T mouths nil)
    (foreach part path (setq mouths (cons (car part) (cons (cadr part) mouths))))
    (foreach edge edges
      (if (and (not (member (caddr edge) hd:used))
               (or (nth 3 edge)
                   (not (vl-some '(lambda (m) (hd:mates m (list (car edge) (cadr edge)))) mouths))))
        (setq ok nil)))
    (foreach part hd:nets (if (not (member (car (nth 4 part)) hd:used)) (setq ok nil)))
    (setq parts (cdr parts)))
  (if ok path))
(defun hd:link-path (ss / i obj data tag edge edges items e f part parts seen ok hd:pool hd:nets hd:linkdwg hd:linkunit hd:batches)
  (setq i 0 ok T hd:linkdwg hd:dwg hd:linkunit hd:unit)
  (repeat (sslength ss)
    (setq obj (ssname ss i) i (1+ i) data (entget obj '("*")))
    (cond
      ((setq tag (hd:read obj))
       (if (and seen (not hd:batches) (not (member (car tag) seen)))
         (setq hd:batches (hd:network-index)))
       (if (not (member (car tag) seen))
         (if (setq part (hd:managed tag))
           (setq hd:nets (cons part hd:nets) seen (cons (car tag) seen)
                 hd:original (append (nth 4 part) hd:original))
           (setq ok nil))))
      ((= (cdr (assoc 0 data)) "TEXT") nil)
      ((or (assoc -3 data) (not (equal (cdr (assoc 210 data)) '(0.0 0.0 1.0) 1e-8)))
       (setq ok nil))
      (T (setq edges (cons (hd:edge obj) edges) hd:original (cons obj hd:original)))))
  (foreach obj hd:original
    (if (/= 0 (logand 5 (cdr (assoc 70 (tblsearch "LAYER" (cdr (assoc 8 (entget obj))))))))
      (setq ok nil)))
  (if ok
    (progn
      (setq items edges)
      (while items
        (setq e (car items) items (cdr items))
        (foreach f items
          (setq part (hd:pair e f))
          (if (and (not part) (not (nth 3 f)))
            (setq part (hd:pair e (list (cadr f) (car f) (caddr f)))))
          (if part (setq parts (cons part parts)))))
      ;; Fittings anchor a route. For a single closed rectangle prefer the long walls.
      (foreach part parts
        (if (or (not (eq 'straight (nth 2 part)))
                (> (distance (hd:middle (car part)) (hd:middle (cadr part))) (hd:span (car part))))
          (setq hd:pool (cons part hd:pool))
          (setq hd:pool (append hd:pool (list part)))))
      (setq hd:pool (append hd:nets hd:pool))
      (hd:trace hd:pool edges))))
(defun hd:link-add (p q size)
  (setq hd:records (append hd:records (list (list p q size nil hd:tail nil 1 (if hd:angle hd:angle hd:taper) hd:inlet)))
        hd:tail (1- (length hd:records)) hd:angle nil hd:inlet nil))
(defun hd:link-network (part start / data rows tail off i rec prev host)
  (setq data (nth 3 part) rows (car data) tail (cadr data) off (length hd:records) i 0)
  (if (nth 5 part)
    (if (and (= 1 (length rows)) (null (nth 8 (car rows))))
      (setq rec (car rows) rows (list (hd:coords rec (cadr rec) (car rec))))
      (setq hd:bad T)))
  (foreach rec rows
    (setq prev (nth 4 rec) host (nth 5 rec)
          hd:records (append hd:records
            (list (list (if (= i 0) start (car rec)) (cadr rec) (nth 2 rec) (nth 3 rec)
                        (cond (prev (+ off prev)) ((= i 0) hd:tail))
                        (if host (+ off host)) (hd:direction rec)
                        (if (and (= i 0) hd:angle) hd:angle (hd:degrees rec))
                        (if (and (= i 0) (null hd:tail)) (if hd:inlet hd:inlet (nth 8 rec))) (if (nth 5 part) (hd:damper-reverse (nth 9 rec)) (nth 9 rec))
                        (if (nth 5 part) (hd:ip-reverse (nth 10 rec)) (nth 10 rec)))))
          i (1+ i)))
  (setq hd:tail (+ off tail) hd:angle nil hd:inlet nil))
(defun hd:assemble (path height / hd:tail hd:angle hd:bad hd:inlet part kind p q size node prev start)
  (setq hd:records nil)
  (while (and path (not hd:bad))
    (setq part (car path) path (cdr path) kind (nth 2 part)
          p (hd:middle (car part)) q (hd:middle (cadr part))
          size (list (/ (hd:span (cadr part)) hd:k) height hd:linkflow))
    (if (null start) (setq start p))
    (cond
      ((eq kind 'bend)
       (setq node (nth 3 part))
       (if (or hd:angle (not (equal start p hd:tol)) (null hd:tail))
         (hd:link-add start node size)
         (progn
           (setq prev (nth hd:tail hd:records))
           (setq hd:records (subst (hd:coords prev (car prev) node) prev hd:records))))
       (setq start node))
      ((eq kind 'taper)
       (if (null hd:tail) (setq hd:inlet (hd:span (car part))))
       (if hd:angle (setq hd:bad T))
       (setq hd:angle (nth 3 part)))
      (T
       (if (eq kind 'network) (hd:link-network part start) (hd:link-add start q size))
       (setq start nil))))
  (if (and start (not hd:bad)) (hd:link-add start q size))
  (and (not hd:bad) hd:records))
;;; Remove artificial breaks between collinear straights. Re-map branch hosts too.
(defun hd:join-straights (/ rows mapping i rec prev host prior idx)
  (setq i 0)
  (foreach rec hd:records
    (setq prev (cdr (assoc (nth 4 rec) mapping)) host (cdr (assoc (nth 5 rec) mapping))
          prior (if prev (nth prev rows)))
    (if (and prior (not (nth 10 rec)) (not (nth 10 prior)) (not (nth 9 prior)) (not (nth 9 rec)) (not (nth 3 prior)) (not host)
             (equal (cadr prior) (car rec) hd:tol)
             (hd:can-extend prior (car rec) (cadr rec) (nth 2 rec) (nth 3 rec)))
      (setq rows (subst (hd:coords prior (car prior) (cadr rec)) prior rows) idx prev)
      (setq idx (length rows)
            rows (append rows (list (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec)
                         prev host (hd:direction rec) (hd:degrees rec) (nth 8 rec) (nth 9 rec) (nth 10 rec))))))
    (setq mapping (cons (cons i idx) mapping) i (1+ i)))
  (setq hd:records rows))
(defun c:DUCTLINK (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:open hd:tol ss path height success hd:linkflow)
  (defun *error* (msg) (hd:cancel msg))
  (hd:setup)
  (setq hd:tol (hd:mm 0.01))
  (prompt "\nSelect one connected run: both walls, elbow arcs, reducer sides and/or managed ducts. Enter to finish.")
  (if (setq ss (ssget '((0 . "LINE,ARC,TEXT"))))
    (cond
      ((not (setq path (hd:link-path ss)))
       (prompt "\nNo continuous run found. Select matching walls and complete fittings at one elevation."))
      (T
       (setq height (if (vl-some '(lambda (x) (not (eq (nth 2 x) 'network))) path)
                      (hd:number (strcat "Height for plain geometry in " hd:unit) (cadr hd:last))))
       (if height (setq hd:linkflow (hd:air (caddr hd:last))))
       (prompt (strcat "\nRecognized " (itoa (length path)) " connected parts."))
       (cond
         ((not (or (hd:assemble path height) (hd:assemble (hd:reverse-path path) height)))
          (prompt "\nCheck the directions of existing networks and the spacing between reducers."))
         ((and (hd:join-straights) (hd:build)
               (= "Yes" (hd:choice (strcat "Replace " (itoa (length hd:original))
                   " entities with one connected run, including selected networks [Yes/No]") "Yes No" "No")))
          (if (hd:begin) (setq success (hd:render)))
          (hd:finish success)
          (if success (prompt "\nLinked. Use DTR on any segment or fitting to edit the run.")))))))
  (princ))

;;; Native wall edits. Use one translation per shared vertex, even for crossing sets.
(defun hd:vertex (idx prev) (if prev prev (- -1 idx)))
(defun hd:delta (before after) (list (- (car after) (car before)) (- (cadr after) (cadr before)) 0.0))
(defun hd:moved (node delta)
  (if (and (not (equal delta '(0.0 0.0 0.0) 1e-8)) (not (assoc node hd:moves)))
    (setq hd:moves (cons (cons node delta) hd:moves))))
(defun hd:transform (p frame / a b)
  (if frame
    (progn
      (setq a (nth 2 frame) b (nth 3 frame))
      (hd:side (hd:pt (cadr frame) b (hd:dot (car frame) p a)) b
               (hd:dot (car frame) p (+ a (/ pi 2.0)))))
    p))
(defun hd:follow (/ i rec prev host old main p q start finish dp dq frame a b origin base)
  (setq i 0)
  (foreach rec hd:base
    (setq prev (nth 4 rec) host (nth 5 rec) p (car rec) q (cadr rec)
          dp (cdr (assoc (hd:vertex i prev) hd:moves)) dq (cdr (assoc i hd:moves)))
    (cond
      ((hd:div-p rec)
       (setq start p finish (if dq (mapcar '+ q dq) q) frame nil))
      (host
       (setq old (nth host hd:base) main (nth host hd:records)
             a (hd:heading (car old) (cadr old)) b (hd:heading (car main) (cadr main))
             frame (if (equal (cadr old) (cadr main) 1e-8)
                     (list (cadr old) (cadr main) a b)
                     (list (car old) (car main) a b))
             origin (hd:transform p frame)
             base (if dp (mapcar '+ p dp) origin)
             start (hd:pt (car main) b (hd:dot (car main) base b))
             finish (hd:side start b (hd:dot start (if dq (mapcar '+ q dq) (hd:transform q frame))
                                              (+ b (/ pi 2.0))))
             frame (list q finish a b)))
      (T
       (if (or (null prev) (/= prev (1- i))) (setq frame nil))
       (setq start (cond (prev (cadr (nth prev hd:records))) (dp (mapcar '+ p dp)) (T p))
             finish (if dq (mapcar '+ q dq) (hd:transform q frame)))))
    (setq hd:records (append hd:records (list (hd:coords rec start finish))) i (1+ i))))
;;; A single grip at a cut wall end belongs to the adjacent collar.
(defun hd:wallnode (idx pt fallback / leg a station gap side node)
  (setq node fallback leg (nth idx hd:legs) a (nth 2 leg)
        station (hd:dot (car leg) pt a) side (hd:dot (car leg) pt (+ a (/ pi 2.0))))
  (foreach gap hd:gaps
    (if (and (= idx (car gap)) (> (* side (cadr gap)) 0.0)
             (or (equal station (nth 2 gap) 1e-6) (equal station (nth 3 gap) 1e-6)))
      (setq node (hd:vertex (nth 4 gap) nil))))
  node)
(defun hd:role-of (tag) (if (>= (length tag) 18) (nth 17 tag) "-"))
(defun hd:angle-rec (rec deg)
  (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec) (nth 4 rec) (nth 5 rec)
        (hd:direction rec) deg (nth 8 rec) (nth 9 rec) (nth 10 rec)))
(defun hd:replace-rec (idx rec / i rows old)
  (setq i 0)
  (foreach old hd:base
    (setq rows (cons (if (= i idx) rec old) rows) i (1+ i)))
  (setq hd:base (reverse rows)))
;;; Each grip can move a seam, a slope endpoint and a wall together. Count the station once.
(defun hd:station (idx role delta / leg x key)
  (setq leg (nth idx hd:legs) x (hd:dot '(0 0 0) delta (nth 2 leg))
        key (if (= role "IN") (- -1 idx) idx))
  (if (and (> (abs x) 1e-8) (not (assoc key hd:shifts)))
    (setq hd:shifts (cons (cons key x) hd:shifts))))
(defun hd:apply-shifts (/ idx leg rec left right rise len deg)
  (setq idx 0)
  (foreach leg hd:legs
    (setq rec (nth idx hd:base) left (cdr (assoc (- -1 idx) hd:shifts))
          right (cdr (assoc idx hd:shifts)))
    (if (and (> (nth 7 leg) 0) (or left right))
      (progn
        (setq left (if left left 0.0) right (if right right 0.0)
              rise (hd:rise (nth 3 leg) (nth 4 leg))
              len (+ (nth 7 leg) (- right left)))
        (if (< len (* rise (sqrt 3.0)))
          (progn (setq len (* rise (sqrt 3.0)))
                 (prompt "\nMinimum reducer angle is 60 degrees.")))
        (setq deg (* (/ 180.0 pi) (atan len rise)))
        (if (and (/= left 0.0) (= (nth 5 leg) 0.0) (nth 4 rec))
          (hd:moved (nth 4 rec) (hd:pt '(0.0 0.0 0.0) (nth 2 leg) (+ (nth 7 leg) (- right len)))))
        (hd:replace-rec idx (hd:angle-rec rec deg))
        (prompt (strcat "\nReducer angle " (rtos deg 2 2) " degrees."))))
    (setq idx (1+ idx))))
;;; Snap a stretched free end to another stationary managed network.
;;; End indices are -1 for the inlet and the owning leg index for outlets.
(defun hd:dock-hit (pt far / row tag role p q a d tol err best hit wall gap score raw)
  (setq tol (hd:mm 2.0))
  (foreach row hd:targets
    (setq raw (cadr row) role (hd:raw-role raw) p (nth 2 row) q (nth 3 row))
    (if (and (member role '("WALL" "CAP-IN" "CAP-OUT"))
             (not (assoc (cdar raw) hd:editing))
             (equal (caddr p) (caddr pt) 1e-6) (= hd:dwg (cdr (nth 12 raw)))
             (or (hd:near-line pt p q tol)
                 (and (= role "WALL") (= 1 (cdr (nth 3 raw)))
                      (or (<= (distance pt (cdr (nth 4 raw))) tol)
                          (<= (distance pt (cdr (nth 5 raw))) tol)))))
      (progn
        (setq tag (hd:unpack raw) a (hd:heading p q) d (hd:dot p pt a)
              err (distance pt (hd:pt p a d)))
        ;; Older DTL straights were left uncapped. Their stored centreline
        ;; endpoints are still valid snap points, even without CAP entities.
        (if (and (= role "WALL") (= 1 (nth 3 tag)))
          (cond
            ((<= (distance pt (nth 4 tag)) tol)
             (setq hit (list tag -1 (nth 4 tag)) best 0.0))
            ((<= (distance pt (nth 5 tag)) tol)
             (setq hit (list tag (nth 2 tag) (nth 5 tag)) best 0.0))))
        (if (and (<= err tol) (>= d (- tol)) (<= d (+ (distance p q) tol)))
          (cond
            ((member role '("CAP-IN" "CAP-OUT"))
             (setq score (distance pt (hd:average p q)))
             (if (or (null best) (< score best))
               (setq hit (list tag (if (= role "CAP-IN") -1 (nth 2 tag)) (hd:average p q))
                     best score)))
            ((and (= role "WALL") (> (abs (sin (- a (hd:heading pt far)))) 0.5)
                  (> d tol) (< d (- (distance p q) tol))
                  (or (null gap) (< err gap)))
             (setq wall (list tag nil (hd:project pt tag)) gap err)))))))
  (if hit hit wall))
(defun hd:dock-index (records idx / i rec chain)
  (setq i 0)
  (foreach rec records
    (if (or (= i 0) (member (nth 4 rec) chain)) (setq chain (cons i chain)))
    (setq i (1+ i)))
  (if (= idx -1) (car chain) (member idx chain)))
;;; Reverse the through run only. Preserve the physical direction of existing
;;; collar tails and map every branch to the new index of its host.
(defun hd:backward (rows / idx old chain mapping out rec child prev host k p q angle ok)
  (setq idx (hd:dock-index rows -1) ok T)
  (while idx
    (setq chain (cons idx chain) idx (nth 4 (nth idx rows))))
  (setq chain (reverse chain))
  (foreach idx chain
    (setq rec (nth idx rows) p (cadr rec) q (car rec) prev (nth 4 rec)
          angle (if child (hd:degrees child) hd:taper))
    (if (or (nth 8 rec) (hd:div-at idx rows)) (setq ok nil))
    (if (and prev (not (equal (nth 2 rec) (nth 2 (nth prev rows)) 1e-8)))
      (progn
        (setq old (nth prev rows))
        ;; The reverse transition starts at the old outlet seam.
        (if (< (abs (sin (- (hd:heading (car old) q) (hd:heading q p)))) 1e-7)
          (setq q (hd:pt q (hd:heading q p)
                    (hd:transition (nth 2 old) (nth 2 rec) (hd:degrees rec))))
          (setq ok nil))))
    (if child (setq p (cadr (car out))))
    (if (equal p q 1e-8) (setq ok nil))
    (setq mapping (cons (cons idx (length out)) mapping)
          out (cons (list p q (nth 2 rec) (nth 3 rec) (if child (1- (length out)))
                          nil (- (hd:direction rec)) angle nil (hd:damper-reverse (nth 9 rec)) (hd:ip-reverse (nth 10 rec))) out)
          child rec))
  (setq idx 0)
  (foreach rec rows
    (if (not (member idx chain))
      (setq mapping (cons (cons idx (length out)) mapping)
            out (cons (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec)
                            (cdr (assoc (nth 4 rec) mapping)) (cdr (assoc (nth 5 rec) mapping))
                            (hd:direction rec) (hd:degrees rec) (nth 8 rec) (nth 9 rec) (nth 10 rec)) out)))
    (setq idx (1+ idx)))
  (if ok (reverse out)))
(defun hd:dock-append (parent tail child host / off i rec prev main result)
  (setq off (length parent) i 0)
  (foreach rec child
    (setq prev (nth 4 rec) main (nth 5 rec)
          result (cons (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec)
                         (if prev (+ off prev) (if (= i 0) tail))
                         (if main (+ off main) (if (= i 0) host))
                         (hd:direction rec) (hd:degrees rec)
                         (if (/= i 0) (nth 8 rec)) (nth 9 rec) (nth 10 rec)) result)
          i (1+ i)))
  (append parent (reverse result)))
;;; Attach two open ports. Prefer the existing direction, reversing one main
;;; only for inlet-to-inlet or outlet-to-outlet joins.
(defun hd:dock-pair (left li right ri / rev)
  (cond
    ((and (>= li 0) (= ri -1)) (hd:dock-append left li right nil))
    ((and (= li -1) (>= ri 0)) (hd:dock-append right ri left nil))
    ((= li -1)
     (cond ((setq rev (hd:backward left))
            (hd:dock-append rev (hd:dock-index rev -1) right nil))
           ((setq rev (hd:backward right))
            (hd:dock-append rev (hd:dock-index rev -1) left nil))))
    ((and (hd:dock-index left li) (setq rev (hd:backward left)))
     (hd:dock-append right ri rev nil))
    ((and (hd:dock-index right ri) (setq rev (hd:backward right)))
     (hd:dock-append left li rev nil))))
(defun hd:dock (idx hit / tag port pt part other source rec merged hd:tol hd:linkunit hd:linkdwg)
  (setq tag (car hit) port (cadr hit) pt (caddr hit)
        hd:linkunit hd:unit hd:linkdwg hd:dwg hd:tol (hd:mm 0.01))
  (if (setq part (hd:managed tag))
    (progn
      (setq other (car (nth 3 part)) rec (nth (max idx 0) hd:records)
            source (subst (if (= idx -1) (hd:coords rec pt (cadr rec))
                            (hd:coords rec (car rec) pt)) rec hd:records))
      (cond
        (port (setq merged (hd:dock-pair source idx other port)))
        ((= idx -1) (setq merged (hd:dock-append other nil source (nth 2 tag))))
        ((and (hd:dock-index source idx) (setq source (hd:backward source)))
         (setq merged (hd:dock-append other nil source (nth 2 tag)))))
      (if merged
        (progn
          (setq hd:original (append hd:original (nth 4 part)) hd:records merged)
          (hd:join-straights))))))
(defun hd:auto-fit (edits / move idx rec pt far hit row data tip)
  (foreach move hd:moves
    (setq idx (car move))
    (if (and (not hit) (or (= idx -1) (and (>= idx 0) (hd:terminal-p idx) (not (hd:div-at idx hd:records)))))
      (progn
        (setq rec (nth (max idx 0) hd:records) pt (if (= idx -1) (car rec) (cadr rec))
              far (if (= idx -1) (cadr rec) (car rec))
              hit (hd:dock-hit pt far))
        ;; A wall's corner grip can be snapped directly to a cap midpoint.
        (if (not hit)
          (foreach row edits
            (if (and (not hit) (= (nth 2 (cadr row)) (max 0 idx))
                     (= (hd:role-of (cadr row)) "WALL"))
              (progn
                (setq data (entget (car row)) tip (cdr (assoc (if (= idx -1) 10 11) data)))
                (if (equal (hd:delta (nth (if (= idx -1) 2 3) row) tip) (cdr move) 1e-6)
                  (setq hit (hd:dock-hit tip far)))))))
        (if hit
          (if (hd:dock idx hit)
            (prompt (if (cadr hit) "\nDuct ends joined." "\nBranch collar connected."))
            (prompt "\nCannot join these networks in this direction.")))))))
(defun hd:refit (edits)
  (if (and hd:stretch hd:moves (not hd:shifts)
           (not (and (= (length hd:moves) 2)
                     (equal (cdar hd:moves) (cdr (cadr hd:moves)) 1e-8))))
    (hd:auto-fit edits))
  (hd:render))
(defun hd:rebuild-edit (tag edits / role hd:shifts hd:moves row rec idx obj data hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels ok d1 d2 v1 v2)
  (if (and (equal tag (hd:fetch tag)) (hd:layers))
    (progn
      (setq hd:records hd:base)
      (hd:build)
      (setq hd:records nil)
      (foreach row edits
        (setq idx (nth 2 (cadr row)) rec (nth idx hd:base) data (entget (car row)))
        (setq v1 (hd:vertex idx (nth 4 rec)) v2 idx
              d1 (hd:delta (nth 2 row) (cdr (assoc 10 data)))
              d2 (hd:delta (nth 3 row) (cdr (assoc 11 data))))
        (setq role (hd:role-of (cadr row)))
        (cond
          ((member role '("CAP-IN" "CAP-OUT" "DIVIDER" "DIV-FREE"))
           (if (/= role "CAP-IN") (setq v1 v2))
           (hd:moved v1 d1)
           (hd:moved v1 d2))
          ((= role "SLOPE") (hd:station idx "IN" d1) (hd:station idx "OUT" d2))
          ((member role '("IN" "OUT"))
           (hd:station idx role d1) (hd:station idx role d2))
          (T
           (if (and (not hd:invalid) (not (equal d1 d2 1e-8)))
             (progn
               (setq v1 (hd:wallnode idx (nth 2 row) v1) v2 (hd:wallnode idx (nth 3 row) v2))
               (if (and (> (nth 7 (nth idx hd:legs)) 0.0)
                        (equal v1 (hd:vertex idx (nth 4 rec))))
                 (progn (hd:station idx "OUT" d1) (setq d1 '(0 0 0))))))
           (hd:moved v1 d1)
           (hd:moved v2 d2))))
      (if hd:shifts (hd:apply-shifts))
      (hd:follow)
      (setq ok (vl-catch-all-apply 'hd:refit (list edits)))
      (if (or (vl-catch-all-error-p ok) (not ok))
        (progn
          (hd:restore)
          (foreach row edits
            (setq data (entget (car row)))
            (entmod (nth 4 row)))
          (if (vl-catch-all-error-p ok) (prompt (vl-catch-all-error-message ok)))
          (prompt "\nCould not refit. Wall edit reverted."))
        (progn
          (if hd:grip (vl-catch-all-apply 'sssetfirst (list nil nil)))
          (prompt "\nDuct connections updated."))))))
(defun hd:snapshot (/ ss obj data tag i rows)
  (setq ss (ssget "_X" (list '(0 . "LINE") (cons 410 (hd:space))
                              '(-3 ("HD_ROUTE2")))) i 0)
  (if ss
    (repeat (sslength ss)
      (setq obj (ssname ss i) i (1+ i) data (entget obj '("HD_ROUTE2")))
      (if (and (setq tag (hd:raw data))
               (or (= "M-DUCT" (cdr (assoc 8 data)))
                   (member (hd:raw-role tag) '("WALL" "IN" "OUT" "SLOPE" "CAP-IN" "CAP-OUT" "DIVIDER" "DIV-FREE"))))
        (setq rows (cons (list obj tag (cdr (assoc 10 data)) (cdr (assoc 11 data)) data) rows)))))
  rows)
(defun hd:changes (rows / row data groups key entry group hd:editing hd:targets hd:batches)
  (foreach row rows
    (if (and (setq data (entget (car row)))
             (or (not (equal (nth 2 row) (cdr (assoc 10 data)) 1e-8))
                 (not (equal (nth 3 row) (cdr (assoc 11 data)) 1e-8))))
      (progn
        ;; Only unpack metadata for geometry that actually moved.
        (setq row (cons (car row) (cons (hd:unpack (cadr row)) (cddr row)))
              key (car (cadr row)) entry (assoc key groups))
        (if entry (setq groups (subst (cons key (cons row (cdr entry))) entry groups))
          (setq groups (cons (list key row) groups))))))
  (setq hd:editing groups hd:targets rows)
  (if (cdr groups) (setq hd:batches (hd:network-index)))
  (foreach group groups (hd:rebuild-edit (cadr (cadr group)) (cdr group))))
;;; Capture branch walls and collar lines before native ERASE removes XData.
(defun hd:erase-snapshot (/ ss i obj tag rows)
  (setq ss (ssget "_X" (list '(0 . "LINE") (cons 410 (hd:space))
                              '(-3 ("HD_ROUTE2")))) i 0)
  (if ss
    (repeat (sslength ss)
      (setq obj (ssname ss i) i (1+ i))
      (if (and (setq tag (hd:raw (entget obj '("HD_ROUTE2")))) (>= (cdr (nth 10 tag)) 0)
               (member (hd:raw-role tag) '("WALL" "NECK" "-")))
        (setq rows (cons (list obj (cdar tag) (fix (cdr (nth 2 tag)))) rows)))))
  rows)
(defun hd:prune (tag cuts / hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels result)
  (if (and (hd:collect tag cuts) (hd:layers))
    (progn
      (setq hd:records hd:base result (vl-catch-all-apply 'hd:render nil))
      (if (or (vl-catch-all-error-p result) (not result))
        (progn (hd:restore) (prompt "\nBranch cleanup failed. Undo ERASE."))))))
(defun hd:erased (rows / row tag key idx entry groups ss i obj hd:batches)
  (foreach row rows
    (if (not (entget (car row)))
      (progn
        (setq key (cadr row) idx (caddr row) entry (assoc key groups))
        (cond ((null entry) (setq groups (cons (list key idx) groups)))
              ((not (member idx (cdr entry)))
               (setq groups (subst (cons key (cons idx (cdr entry))) entry groups)))))))
  ;; Rebuild each affected network once, only if the trunk still exists.
  (if (cdr groups) (setq hd:batches (hd:network-index)))
  (if (and groups (setq ss (ssget "_X" (list '(0 . "LINE") (cons 410 (hd:space)) '(-3 ("HD_ROUTE2"))))))
    (progn
      (setq i 0)
      (while (and groups (< i (sslength ss)))
        (setq obj (ssname ss i) i (1+ i))
        (if (and (entget obj) (setq tag (hd:read obj)) (= (nth 2 tag) 0)
                 (setq entry (assoc (car tag) groups)))
          (progn (setq groups (vl-remove entry groups)) (hd:prune tag (cdr entry))))))))
(defun hd:watch (info) (wcmatch (strcase (car info)) "ERASE,MOVE,STRETCH,GRIP*"))
(defun hd:before (rx info)
  (if (and (not hd:busy) (hd:watch info) (not hd:pending)) (setq hd:pending (if (= "ERASE" (strcase (car info))) (hd:erase-snapshot) (hd:snapshot))))
  (princ))
(defun hd:after (rx info / result rows hd:grip hd:stretch)
  (if (and (not hd:busy) hd:pending (hd:watch info))
    (progn
      (setq hd:grip (wcmatch (strcase (car info)) "GRIP*")
            hd:stretch (wcmatch (strcase (car info)) "STRETCH,GRIP_STRETCH,GRIPSTRETCH,GRIP")
            hd:busy T rows hd:pending hd:pending nil
            result (vl-catch-all-apply (if (= "ERASE" (strcase (car info))) 'hd:erased 'hd:changes) (list rows)) hd:busy nil)
      (if (vl-catch-all-error-p result)
        (prompt (strcat "\nDuct update failed. Undo the edit. " (vl-catch-all-error-message result))))))
  (princ))
(defun hd:abort (rx info) (if (hd:watch info) (setq hd:pending nil)) (princ))
;;; --- Reverse collar direction, command reactor, and reducer angle command ---
(defun c:DUCTREVERSE (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels pick tag i root rec ok)
  (defun *error* (msg) (hd:cancel msg))
  (if (and (setq pick (entsel "\nSelect host run to reverse equipment direction: "))
           (setq tag (hd:read (car pick))) (setq tag (hd:fetch tag)) (hd:begin))
    (progn
      (setq i 0 root (hd:root (nth 2 tag)))
      (foreach rec hd:base
        (if (= (hd:root i) root)
          (setq rec (list (car rec) (cadr rec) (nth 2 rec) (nth 3 rec)
                          (nth 4 rec) (nth 5 rec) (- (hd:direction rec)) (hd:degrees rec) (nth 8 rec) (nth 9 rec) (nth 10 rec))))
        (setq hd:records (cons rec hd:records) i (1+ i)))
      (setq hd:records (reverse hd:records) ok (hd:render))
      (if ok (prompt "\nReversed collar direction on this run."))))
  (hd:finish ok)
  (princ))
(if (and hd:rx (vlr-added-p hd:rx)) (vlr-remove hd:rx))
(setq hd:pending nil hd:busy nil
      hd:rx (vlr-command-reactor nil '((:vlr-commandWillStart . hd:before)
        (:vlr-commandEnded . hd:after) (:vlr-commandCancelled . hd:abort)
        (:vlr-commandFailed . hd:abort))))
(defun c:DTA (/ *error* hd:made hd:hidden hd:original hd:base hd:records hd:legs hd:gaps hd:invalid hd:failed hd:net hd:group hd:layer hd:unit hd:dwg hd:k hd:taper hd:labels pick tag idx rec deg ok)
  (defun *error* (msg) (hd:cancel msg))
  (if (and (setq pick (entsel "\nSelect a reducer or its downstream straight: "))
           (setq tag (hd:read (car pick))) (setq tag (hd:fetch tag)))
    (progn
      (setq idx (nth 2 tag) rec (nth idx hd:base) hd:records hd:base)
      (if (and (hd:build) (> (nth 7 (nth idx hd:legs)) 0.0))
        (progn
          (setq deg (hd:ask-angle (hd:degrees rec)))
          (hd:replace-rec idx (hd:angle-rec rec deg))
          (setq hd:records hd:base)
          (if (hd:begin) (setq ok (hd:render))))
        (prompt "\nThis leg has no size transition."))))
  (hd:finish ok)
  (princ))
;;; Local command aliases. Existing long names remain available.
(defun c:DUCTANGLE () (c:DTA))
(defun c:DT () (c:DUCT))
(defun c:DTR () (c:DUCTRESIZE))
(defun c:DTF () (c:DUCTREVERSE))
(defun c:DTU () (c:DUCTUNITS))
(defun c:DTS () (c:DUCTSET))
(defun c:DTL () (c:DUCTLINK))
(princ "\nDuct loaded. DT to draw.")
(princ)
;;; Created by Mohd Kaif Khan (AKA Fake Nyxo)
;;; Support: fakenyxo@gmail.com

(defun hd:damper-data () '(
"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"
"wADAwADgwAAA4AAg4ABA4ABg4ACA4ACg4ADA4ADg4AAAAEAgAEBAAEBgAECAAECgAEDAAEDgAEAAIEAgIEBAIEBgIECAIECgIEDAIEDgIEAAQEAgQEBAQEBgQECAQECgQEDAQEDgQEAAYEAgYEBAYEBgYECAYECgYEDAYEDgYEAAgEAggEBAgEBggECAgECggEDAgEDggEAAoEAgoEBAoEBgoECAoECgoEDAoEDgoEAAwEAgwEBAwEBgwECAwECgwEDAwEDgwEAA4EAg4EBA4EBg4ECA4ECg4EDA4EDg4EAAAIAgAIBAAIBgAICAAICgAIDAAIDgAIAAIIAgIIBAIIBgIICAIICgIIDAIIDgIIAAQIAgQIBAQIBgQICAQICgQIDAQIDgQIAAYIAgYIBAYIBgYICAYICgYIDAYIDgYIAAgIAggIBAgIBggICAgICggIDAgIDggIAAoIAgoIBAoIBgoICAoICgoIDAoIDgoIAAwIAgwIBAwIBgwICAwICgwIDAwIDgwIAA4IAg4IBA4IBg4ICA4ICg4IDA4IDg4IAAAMAgAMBAAMBgAMCAAMCgAMDAAMDgAMAAIMAgIMBAIMBgIMCAIMCgIMDAIMDgIMAAQMAgQMBAQMBgQMCAQMCgQMDAQMDgQMAAYMAgYMBAYMBgYMCAYMCgYMDAYMDgYMAAgMAggMBAgMBggMCAgMCggMDAgMDggMAAoMAgoMBAoMBgoMCAoMCgoMDAoMDgoMAAwMAgwMBAwMBgwMCAwMCg"
"wMD/+/CgoKSAgID/AAAA/wD//wAAAP//AP8A//////9Y0jREAAAAAWJLR0QAiAUdSAAAAAlwSFlzAAAOxECCnVABYPBhVQAABr5JREFUeJztm8GaoygQx71lvvnS26/kEZLp2cDe4M3kqNc82hxbP08uhYqoBbHTukbXf2cy6aQC9bNKoNCO6I4Vre3AkjrgtqoDbqs64LaqA26rOuC2qgNuqzrgtqoDbqs64Laqr8BJ5UhSsphTc2kyHCmqH3lPVfHqeB0cL+7wUz/dR4YqjwglWhQe8IpmlVzKraJ1BR5Pt9LBFXnRqRoFJefItyv1dMdB8cr1Bet5kjq4exH//GmYLjSaCEeqZ/sNi+cxvTS+xD/mgPtDylK3cytLRsZwKo+RU0zmi5x3PCfv5ZVS9ld5JehhnSQ3cqR8PzPKcDhyr06tIngk8G6cs2d7DknDvb2/3ag+3PPBnUvCzm8onJaUXEvCQ/9UGbz3jdM9IIjcr/JGL+9zwem0vJTsVlIfXF+xsVGnZ3sOCeDO5fX2cZ0xcpePN1LepsHVNnyRk85E7vx2K8mMkbteyn9+fxHu2Z5DMnCQQ7cZI3eFAZO8RuR0Dv19njVyt4/yxl4icuX59gtGgNkid9ETwUU3TV8A7sJhBqfapXngItIKWaGMtGxaOr7MAZdVRnn938qR6/ny9DrBKXnMcaLNMXv8zSUjR+M6f4wv8dOtDOs5NjkSS0bO7eEb+p/BTW1w0bQ0iqvnM9JoAKfPuakN6jNC27PT"
"Nx141MO3GoCnbl8kyqtT/T9ovNkAoW10AktjXxtnvi7S3CN0iC+ivNdD6xhafTjGrqIT6eCqbKgCnk7Yip95jPNPH1yRj75hhG4fkLxAjQss/Un+6Wk6duAG4ecJl4ySDIfrGxOo7WBzzA/3qbsaz1WxBw7fdBI4nIp5wsaf9OD6542EXpWe1nE43DgEh75NPHD4npPywOlDwbNRQ3444y5NvHBkbCzXgtNcTFGeDprywtXuToycYK3xSnAM+qZcyl5jPriObULklGVbKy0VZA1lknLhNNeD674oE+suvWNw3DFWdXtpAAE+OREphJBCSiWVfgYpHqP71QCnjLFIlFDSfEefWQpdCWljkbXucmXxKncqsJHTTaWsMX6YltpT23II7o9oXnHI9fY190WutdZpwdowSoUtxeowa5+bsdhGD01LCcZp4+6jtDRnsTUORa59pewTeILDVYVrbXPUM8/Vn0ubAw0eBifNOaTaFsOREyYbrXEAzmbUJLi7az0NTjvT4cErBE6PJeCwPXTByClmcsa6EhpQ2p656NKS+dLSDusunEzDcBovaV8pDA7GSa5Ut4gLwUGME6W6BWVwtJRmhJAyTTMJr/SIwX0rFMHAEswzlRljPah4R0vntxaP8zGcMweE4WLamwOmwGGaZyro/V6fe8k4csmILRC5MdtLwJnowUk3hJMjd/2R4+MDMR8cvnCeCKeDBMd9MIkjbP5JXCDGU6aCvmfeSRyTdxJHNZzEweGBqTctOR8bv0Za"
"NhqmJRdyaOkfUKRMhsZrwXHMPlDPtZpS8litVc9xOgrKd+Bw43XgUqjnuEoHH4TguF6Ps6mR41KuV/I09Zye9HsfBODM8sxfrPZ7WXmboa7n9FMPzw/HG/NJaWn3JNaa56SturrawFestmxg/7BYdddsq81zLFXtHoONHl6sWjawfxw5Zz0aihzMjLWS5m4PfZQDW3uttTXmwXmOdRsoTfQ8aemwPT7n3GVYCK72UivjSUaZkaA+OFVbM6XgYaSLleAkzkQfD4fjmRlW60PxCE7XJF3NFUrLtmdomtvibr5KnFJ3fwit58AkMy40YX6QlqLu/fE2w39QiVMHD6vn4O3UbDO0KRyOnBmmJm0z2EpcMcdd6UlLW/9CnG3dnk1YWzZ4kmFwPIGuSdHu6wcjl3CTYDaJglOBMNW3kEWWpfXWnpDeAcWYgoq0MJb6H/ddK+i/AXgMTUtwViph2YKRg9pWKdntSYRHSwxjkaqAjwcUc420md+66zGBeW68J/HS9VzDJpxrTYGSZ1yKv0olbjRMy9pMuR36i1Wkbn/lYnWUkzQQOWxP4pXhmKkE+tc/vZEze/Nb2mbQq74BW2hrT46q+9eFg7+HMPdHwc0a7VPsvybeGDvmcegqT0R7Ddd/dxH5BhQyNIbO0Nvg4Zr40NL89OBO6A0POQ6HG1d+OPwbJ89U4BMK55ELh9/vkGVo0H3GCWYMSnzfQO/GS7/ii/I1TTu4veqA26oOuK3qgNuqIruHtUNFvZ3anQnScpG/"
"73sF7f2c23Vaji7d7UaRs8G9O0VwF9baTiylA26rOuC2qr3D7XrhrGRzyVqmgjLvH1NtUAAHO82MwmV13lxc3Yn2vnDer/4FrYdduh0iscAAAAAASUVORK5CYILg2pL4K8nX12KoNcBiu+/UAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABwgAYASIRlQYuKZUGrimVBS4RlQUuEZUExIk8dWSZblQABjaHEuMSp+MXA3PRf58+2ir8cAGAAAFX15QAACoCAACegDDzAUBRZKkhQQ9QGHmAyLJUkKCHsAw8wGRZKkhQQ9wGHmAqaikkKCHwAn+HjzAUBRlFEhQQ+QGHmAyMyQoIfQCQIIPMBRFG0BSFBD7AT/Dx5gKBI2jKQoIfgCQIITxY0XQ5MFgb0BP8PHmAowjVEFwA5/AIAgg8wFAUbRlIUEP8BAEEHmAoCjaMpCggAARAAg8wFFEbQFIUEAECh5gKEIpIpAEBQ8wFBEXQxF0MAMCIEEHmAoyjKboym4CARVBgAElHkZTdGU3AUCIEEHmApkjKboym4DARAgg8wFhEZRRGUUAcCIFgYBwSMpujKbgQBECBIGAAEBEZTdGU3AkCIEEHmAoIjKboym4FARFgyBUCRlN0ZTcCwYhqgSGEa"
"YGIaUCRhGjRiGigSYRocYBoFFBUZTdGU3A9xGhRhGghxGgdhGgTRGoJyGkFRURrBdDSBGqBgGgVRlGU9RlPQVHAaAAmSMp0jKdAsBAACDzAUXRtGUbRkFwIAQQeQCjhjGgwBAFBNCwFH0IR9CAZAgBBB5AKYZDQFg0BACCDyAUByGrAgSU4AghrgEElOgIQ0BXQIAQQeQCgKZjQ8BEdnIBQFZTQfcRoCYBoFEAEAIIPIBQFlNAhxGoFhGoTSGsIwcBpuaOEgcRoUaU6UcRoiYRpM0RoneU4+YRoUcRoaYRoKeU6OYRqFcRpFbGgAHtEU8AYgBqAGUAYwB0AEQAQgBYACAAQwBsAGEAcwBzAGUAcwBGUEAYwBEAGIARABpEUC0EQBDrwBuAGEAcgB5AFcAaQB0AGgTAYABpQBmAGEAdQBsAHQARNBAEMARABCAEQASUQCADRUAEkATwBOAEEAUgBZAFcARABGAEwAVABEU8AYgBqAGUAYwB0AEQAQgBYACAAQwBsAGEAcwBzAGUAcwBD0EAYwBEAGIAUAUCUFBjAGUASABvBMAgdABlAHIAQ9BAEMQCcDCAFAATABXAIEFAEgATwBMEAkABAUAUgBEU8AYgBqAGUAYwB0AEQAQgBYACAAQwBsAGEAcwBzTAUAG3MAQpBAGMARABiAEwAYQB5AG8AdQB0AEGTABBAFkATwBVAFQARFPAGIAagBlGQ/BBABCAFgAIBIHQSwAYQBzAHMTAUBzAERQUsYRABiRTxp"
"RAIMdABpAG8AbgBhAHIAeQBWbAEABENRABJAEMAVABJAE8ATgBBAFIAWQBVtAREgAhkGOZlhUEteiAGwSB0CTAHQAeRmAgpUQFcIQgBMAEUAUwBUAFlkAgldyIAVwBpAHAAZQBNkNQgfABQAHIAbwBkAHWhcAQgAEQBQWQMYwA6ACACUAPwMXwgYgB5QZgAEQBwAHAAbABpAGMAYQB0AGkAbwBuAH1BsCMAbQBwAGEAbgB5A1BKUFEF1QFRVVB5cGwAEGsALAAgAEkAbgBjAC4AfABXAEUAQgFQJAxkAGQAcgF0IHOwkAQgAHcBWAAuARx5AHQDEEkwQTCECQAiAEUSYigJwBpAHAEy0DPAHUAdABWAGEAcgBpAGEEW6wECNAAYwBEFcASQBQAEUATwBVAFQAVgBBAFIASRFAQhDkRQBTCAE2QhQio0UwFhDDhsAGUAQVTAEMAQQBMAEUARdXKJbinwBNGEVBISkAkwBUAFkZQR8SJBcrAJMAUwBEJmPTURuBmUAYQBkAGUAckxyAnQAeQBsTKkCQxNAEwBESQpAEQARQBSAFMAVABZAVAQgA+kIMZuONAGESYyURe6kRAIHsAEITQBBAFQARU/lSQBBTOQgDEUOYEtZMAdQQFYEwAUwB0AHkETlC1AELVgBJAFMAVQBBAEwRDaUOyACJg5FEKhUJEgQdJgJFYAaQBlAHcAUwB0ATOcDABlAEUQQQFoitBIMMARQBDAFQASQBPAE4AVgTAEEUAVwBTAFQEzu"
"WGEgAuUOE5heAAFEAGUAdABhAGkAbABWAGkAZQB3wGACRNBAEMAijBJQYAEVABBARPEGABWAEkARQBXAIA05BkGYYwQMAZQBsAGwREmd8TRIZQfAAQxDAEUATABMSB+c8lFqUCADwhQRFJTBBDAG8AcgB0BNweBDZzAFQEFqIGhoAzVMATwBSECiAhQBOAFQSR9QrL4CHloAYwAmHxNtAEEjmBQDbwBjACAAIAEpFUORcBEichBAECMUFwMbwBjAEIRbaNAEEElmMElqMCADSRUNkGYADUUAdgBhAGwARwByAGEAcABoAEVQQBDAEEARABfAEUAiCBUFEwAVQBBAFQBDZcATgEYFwBQiYxUAEgAgA30MYZFkCEBjArwBjAGsQOgDpAG4AZQBIpUbQGcBhAG0SmvQAVXPFCKoFQtPAEMASwBMAEkATgBFACJtG1BkAQJBAE0ARYTVIAI+DRE0gWwEUGcI8AYwBrAEwAaQBuBAbgIQByAEcCLwEgEHAAQ9InASAjwBDAEsQCcCJAE4ARRDbUgBHCPpEkAgA8kSRCbIEgEQgBsAWGUDGsARwByAIoQYChFAHgAcAByAEaQgBMBgaAawBHAFIASQBQCNAxCV2QRRcNBMBQTwBOAEUATgIAV9HBSQcwFCAGwAXJMCawBTAGNpdWVEmSJ4HiTEHApEEIATABPAEMASwBTAUHkikBMBEEAQwJB3IANBB20wQAcEBAGwAaQBnEB1WHEBuAHQATBZBxe4dSIwFAJJAEcA"
"TmBzAU4AVAAgFXEHZDBxBxBP4JAGcEF40Et44AdAqXhJuHgi8RQkQHcBOAE0AXTpIAqhB0UmSCPDeoAbAFB6BhQAGEAcgBhAGyJIFSLzH4ARJLt8YATAWHxBdxBAfwEQBNAEIvsjUAUgIAO8DicIJLh4BEYAbABpAHBk7l4BQ1CgdwkRgBMAEkAUABHAFIBsASACCSRdMFgHAUABvAFU6jI5BxO7c1AAT2zpIBYYBycUKrzoAQWABZChbi2zbmABZEhtIjghIAVNDtAlzBu5ahMiDyqAGUAiMBUmliUQ9LBpAtAE8AVgR94QBDCs5CACnRsaMAcOUgBvI8QbJrUqUCOfKmEAbSMkHCICIkWQoGwBFIATwCLcG5zhARQAEEAikRUTIgQcI1AiIANlDlUwCAcDSAG8AdABImIipAEiYTEcI3siwAERuG8BUgBPACKEKyYhMUcjwCIgBT0cVC8EDgUFIAbwB0AGEEwAAlAEEAYwTAEEkAbwBuAERbhxAUgBPAEiVRxQI5kVDEwCAiQBPAE4IAOZFUYwSgcQgETdCsAZQBwAG8AaQBuAHQAxHQ50uHgCIAQQBTBM3gYABPAEkATgBUAgFUQOJ2gjMEQOUIOafUPQoHmU5SAPwRV5mHUBEAHkASJuOLQBIqw4KDwdCEAB1AHIAZwBlAFASHcDlAHYAZQBIhAWIjUdJya0OAJfAEQAWSOdOE0j3DiwgAADUABVAFIARwBFAFAAUgBFAFYARQBOJY0dX2cDUgBTJZQ5"
"IAPNHbQyUAgEUAcAByAGUCLaOwbgQIVQiHCGc4sQBHUoVC/ZihRCNUgBIuAwJKkWBKiLAXwBEAFUAwoEARZDAFoAdwBDAGIAtGMIRQBkAGkAdABvAHIreCUIRZDAFoAdwBDAGIAoXBADEUAZABpAIuwzAxyAE8AYgCfgPAd1oAUgBYAEUAQgRAAm9B4NUARABJAFQATwBSAEMAVQBSKtEPBNB6AgAyoXHkElFCi4KgNMAGkAbgAiajJyADGfEABuAFiTIrgyB0VTABJAE4ARQBAioDIwlxBAE4AiDBEGFQAWQBF1oAYwI3Q/InAqBnAEUAbABlAG0EwAIlocUAZUAQPQBnAHIAQjmEIBBF1oASQoQiIMPAGcARQBIhU8tImSFGOUNAGcQJokwD4FFFoAQwBEAEIjNS1FJyQfeo5NACIUEQJPAEIASiAEXS2UL8gIM5kmUFAtBwaQB0AHkARBMAEwoCZ5iCRJiGQgBDQRMCwfKcQ5Ixg/BBpAG8AbgBEjXBFQiAceQBEVMAQwBBAEIgg0KpgYJLgmApAFQAWQIAMZCCEwGQhBI0cfZwBuI5AYUH08MwhGEEAinB8BEcATgCKgGFh+MeAY2IQgAh0gcSa0ESh8ETB4JyYYGXiFIpVK5CJcSiK8LipYJ1OBSQBQJT0RSSPwRCADBRHEMDsIYAbAQH4BAAUABiLBQRBcsQQHQAZQByAE0oVNGCP/LkABQCP9LgQjgCcimBkiBBEiODYgCGkIRTChGRElmCcoXC8i"
"sBlyhRDkJXgnBgRwBSAEkAUABCAOOQgdMDsIUABvI10QdD5MEAEUABPAIlYQFQAgIfgHMQwhJNQlA8gBpAHAAdB8AQxYAFls+SATiAcxxA8D0AbwB2AGLNQg0HcDQTQBPAFYLcwgIA7FD0gi4CciQFIo6BcFFIAbwB0AGEAmOCgx9CDU/wV1IATwBUAEEEwAJGFEAE4CIAQqPC8gDukHGzDoBy7wKCJ0PiKNL0UpKhhElC3RKBEmtC8gDsQPMUA3KNoolAEiPBAmXFrZfxIo4CgihT5DRPckJFokCBggCLUPEiZRRQQojT4gRPkigFwHAAbwBpAG4AdABTzeD2EISilMASKtIDwjWRhQICEFEEYxRT+AJKA3UJGYiytpGAQmFBAgGmEYFjA4CAJTAHQAciPfMGMAaCxEPykNMcBM/waAEUAVABDAEgAgD5ApMdgXIgRcBsgBlAHQAYwBoE5XjAEyGAgBE1MAVCPYKAJUAEMASEAnIBggCCeNWQSwggEQByAHUoOQBCotMUEogCgidFkCSAEEAWRAKCANJDEw7B8BEEAcgCL9Ph4reDjgeAMUEAUgBSBF/JBG/DAFIuRNKKlGkCLsHwAFABALLPiViHJeO0c7Vgc6PyMLoBgwSXUjVHMgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAASBAAEQAA"
"ULEGAGq1ZUFBtmVBC7ZlQWu1ZUFrtWVBgWQIXi97nWkAAc97HyP93jipX3xouE5tM1/0AgBiANMUaAEAEuAD9+q6ErW6Q0QEzAtAkEpAaqqkIQZBkGQZBkGQNRpQEEkyQGMKAEQFbAEEMBiQKqqqoG8CA4D8bAEAFwA0QE0I4lACLqnIENGOJQAqlMfBKomQXTBIeQXTBIAAAAwAACUaCqqqdAsuFQAohBgDIkCqamqqUAAAGAyhLmyUgtmQD4tRkOX5HLwCB0aN/7bDpvyYVjK07aHjQAv3L5AIs63QIC4sAV8DBAekWAEEAAkHJAqmpl0TqW8DAAEQfwEOQ/BxAjl4AQoA9D+qQYLURU+yHpP6SAQDMEAAQFCKQAICAAAAFlB8AQkARAh6hkKhUCikP2R0BAfkP4gcQAAABggETgNggGgCCQUgSBIHSBJdRIRRA0QFAgAAAAWUfAEADAFlAP7/P7/QFRgdKgAAQSfwABAgIAAEBAEBAABIUn0IAIozAwiMA4xqAwCSgQAAgG8EGgfgbAEAHQCCADBaiKn2Q/J+DBaiKn2Q/J/SDgJ7FC5H4XKhIB4U+Mlm8yvYEYHB//4CAgIDfGAAFAkBbQCpAS4AqqSZ7AEEANABDAEEAQgAxAEYAQwAtADQAMgBBADIVAIFARAA2AEYALRHB+QA1FQCDQDAAOAA1ADUAOAAyAEMANxND+BMAQfMAfQBJnsAQQAxZAAADzMAQgBFADYALQAwAEQANQA3AC0ANABGADYA"
"OQAtAEEAQ2wHDi0ANQBFADcAOQBCAEEAMgA3RAYABjMANgBEAH0AhwFqIgoiKiKqQCzqM4ojCnIAIip8AQA9BiAmIEYgZiCmIMYg5iEGISYhSiGqIuYhiiNKIyohyi1qLYpAL+oKQDvqI+oiqiKKIsoKCgf/+f/+f/+f//RWnzCE4NwCIcdWoIOXR7GSzHixcFQgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAnFAARAAApI76E4WzWrlKQSfHxu+nrs6bbPIcMOwBjQVQGAAAvAgAAAgAAACaUbNYHDgAAAAIAAAAAdFMBAAAOeAG0AQR0AAABAAAAbAi0BSAcJQBAhA9eFYAAfBddAg2MGQxBY0RiOkZpbGVEZXBMaXOEJoANIAIZAApMCFwVSAFqAEAGaAFsMVw5XBpdMwx5BQBsGw1BY0RzUHJvdG90eXBlXzFijAYgAxgAAgsAAADYUBSBC4KMAl4ZAAO8N1wJWAh8GwNwcEluZm9cAyAPDQBkUQwDUAF9AKxQPI5RYGe8G4gFfDcEUHJldmlld3QMIA0VAGNIC1wVSAFpAExkAXwZUFVcOV0ACYwFbDcEU3VtbWFyeSATjANsXlAUjRMQjAFoBM2jCIwFbBsHUmV2SGlzdG9yeYQFIAkY"
"AAIEAAAAh8oLP3BlGgBcBd2LB4wIbBtQAQRPYmplY3RziAUgCBgAAwUAAACcM7gLAz0AAABJKL3gZU7BYixBleh9CGZJBkRRc1x9JVl4BVhebO1UBViciLl8ewhPYmpGcmVlU3BhY1wTiAwgBBkAaE0jqcQKnBVcGdxDXDFYCVhCBTpUZW1wbGF0IA+sAVwPXXGCUAKNADeAFi68AWxjTLlsGwNIYW5kbGUgEOwFWBgCZwAAAI+QE04T8RxUBYyzzJeY2GwbAkNsYXNzIBW9AWlJF8ApYRWBTANYAC58A1xwXAVsGwZBdXhIZWFkZXJUBCANDQBqTYvEyQwegDIuvAFsA0w/bBsgF7ABAAEAAABrAAAAKgMAAAAAAAAAAAAAEQAAOwBjQQAAAAAAAAAAAgAAAAAAAAApI76E4WzWrlI7DmNB+AAAAOgAAAACAAAAziZSPQ5iAAAAIAEAAFgAAABgLAAAZUwBAqAsAABmTAECgAoAAGdMAQfABAAAcP///8ABQAMBAAAAb0wCdgIAAEgGAwDAAAAABUAEAsAzAAAGTAECgB8AAGhMAQLgAAAACEwBAsAAAABkTAECIAMAAGpOAQABfRCATAJcFUgBqQAKRAICoAAAAAtMAQIAAwAAFkwBAsAiAAAjTAEC4CIAADBMAQJgKAAAPUwBAoAoAAA+TAEC4AYAAEtMAQJACAAAY0wBAoBnAABpTAEC4A4AAGtMAQACYAMAAG0AAABgAgAAbwAAACABAAARAAA7DmNB"
"AAAAAAAAAAACAAAAAAAAAGhA+PeSKrXvGN0L8fG76evfpts8gww+mVSh8uNpSLghw+2yN0K7i6ZwA1p96dMkH13Uy/xGGUQ7Ew2JCh7brjI5mlDuYHg2/ZJJMvbefUncwk8U8oSqZ9BrxDC3XzuhIpkikZ1wix/a8Q0qnA=="
))
(defun hd:ribbon-data () '(
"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"
))
(c:DTRIBBON)
(princ)
