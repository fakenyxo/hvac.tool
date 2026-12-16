; Run APPLOAD, select this file, then run HVACDXF in the clean drawing.
(defun c:HVACDXF (/ doc target sel result)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        target (getfiled "Export entire clean drawing to a NEW DXF"
                  (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "-HVAC.dxf") "dxf" 1))
  (cond
    ((null target) (princ "\nCancelled."))
    ((findfile target) (princ "\nChoose a new filename. Existing files are preserved."))
    (T
      (setq sel (vla-Add (vla-get-SelectionSets doc) (strcat "HVACTEMP" (itoa (getvar "MILLISECS")))))
      (setq result (vl-catch-all-apply 'vla-Export (list doc (substr target 1 (- (strlen target) 4)) "DXF" sel)))
      (vla-Delete sel)
      (if (vl-catch-all-error-p result)
        (princ (strcat "\nExport failed. Use SAVEAS to ASCII DXF. " (vl-catch-all-error-message result)))
        (princ (strcat "\nOpen this file in index.html: " target)))))
  (princ))

