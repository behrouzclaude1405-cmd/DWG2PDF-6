
;;; ===========================================================================
;;; Launcher support - appended to the engine copy by DWG2PDF Portable.exe
;;; Runs the V10 batch without dialogs and reports completion through a flag file.
;;; ===========================================================================

(defun p2p:l-write (path text / f)
  (if (setq f (open path "w"))
    (progn (write-line text f) (close f))
  )
  (princ)
)

(defun p2p:l-restore-secureload (slfile / f v)
  (if (and slfile (findfile slfile))
    (progn
      (setq f (open slfile "r"))
      (if f
        (progn
          (setq v (read-line f))
          (close f)
          (if v (vl-catch-all-apply 'setvar (list "SECURELOAD" (atoi v))))
        )
      )
    )
  )
)

(defun p2p:l-finish (flag slfile status)
  (p2p:l-restore-secureload slfile)
  (p2p:l-write flag status)
  (princ)
)

;; drop the trailing blank lines (an Enter would repeat the last command) and add one last line
(defun p2p:l-rewrite-script (scr extra / f l lines)
  (setq f (open scr "r"))
  (if f
    (progn
      (while (setq l (read-line f)) (setq lines (cons l lines)))
      (close f)
      (while (and lines (= (vl-string-trim " \t" (car lines)) ""))
        (setq lines (cdr lines)))
      (setq f (open scr "w"))
      (foreach l (reverse lines) (write-line l f))
      (write-line extra f)
      (close f)
      T
    )
  )
)

(defun p2p:headless (root lsp flag slfile / folders conflicts scr oldecho oldbg extra)
  (setq root (p2p:trimslash root))
  (cond
    ((not (vl-file-directory-p root))
     (p2p:l-finish flag slfile "ERROR: root folder not found"))
    (T
     (setq folders   (p2p:folders root)
           conflicts (p2p:open-conflicts folders))
     (if conflicts
       (p2p:l-finish flag slfile
         (strcat "ERROR: close this drawing in AutoCAD first: " (car conflicts)))
       (progn
         (setq oldecho (getvar "cmdecho")
               oldbg   (getvar "backgroundplot")
               scr     (vl-filename-mktemp "DWG2PDF_BATCH_v10_" nil ".scr"))
         (if (p2p:write-batch-script folders lsp scr oldecho 1 oldbg)
           (progn
             (setq extra (strcat "(p2p:l-finish \""
                                 (vl-string-translate "\\" "/" flag) "\" \""
                                 (vl-string-translate "\\" "/" slfile) "\" \"OK\")"))
             (p2p:l-rewrite-script scr extra)
             (command "_.SCRIPT" scr)
           )
           (p2p:l-finish flag slfile "ERROR: could not create the batch script")
         )
       )
     )
    )
  )
  (princ)
)
(princ)
