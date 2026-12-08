;;; karta-export.lsp
;;; Экспорт выбранных полилиний/линий/дуг в буфер обмена для карты «Ситуативка».
;;; Команды:
;;;   KARTA  — выбрать объекты и скопировать данные в буфер обмена
;;;   KARTAF — выбрать объекты и сохранить CSV-файл
;;; Формат: #KARTA 1 ; строки PL;слой;замкнута;x;y;x;y;...
(vl-load-com)

(defun karta:num (v)
  (vl-string-translate "," "." (rtos (float v) 2 6))
)

(defun karta:closed-p (ed / f)
  (setq f (cdr (assoc 70 ed)))
  (and f (= 1 (logand 1 f)))
)

(defun karta:curve-points (e / p0 p1 n i pts pt)
  (setq p0 (vlax-curve-getStartParam e)
        p1 (vlax-curve-getEndParam e))
  (if (or (null p0) (null p1) (<= p1 p0))
    nil
    (progn
      (setq n (fix (* 8.0 (- p1 p0))))
      (if (< n 2) (setq n 2))
      (if (> n 4000) (setq n 4000))
      (setq i 0 pts nil)
      (while (<= i n)
        (setq pt (vlax-curve-getPointAtParam e (+ p0 (* (- p1 p0) (/ (float i) n)))))
        (if pt (setq pts (cons (list (car pt) (cadr pt)) pts)))
        (setq i (1+ i))
      )
      (reverse pts)
    )
  )
)

(defun karta:write (ss path / i e ed layer closed pts line fp)
  (setq fp (open path "w"))
  (if (null fp)
    (progn (princ "\nНе удалось открыть файл.") nil)
    (progn
      (write-line "#KARTA 1" fp)
      (setq i 0)
      (while (< i (sslength ss))
        (setq e (ssname ss i)
              ed (entget e)
              layer (cdr (assoc 8 ed))
              closed (if (member (cdr (assoc 0 ed)) '("CIRCLE" "ELLIPSE"))
                       T
                       (karta:closed-p ed))
              pts (karta:curve-points e))
        (if (and pts (> (length pts) 1))
          (progn
            (setq line (strcat "PL;" (if layer layer "") ";" (if closed "1" "0")))
            (foreach p pts
              (setq line (strcat line ";" (karta:num (car p)) ";" (karta:num (cadr p))))
            )
            (write-line line fp)
          )
        )
        (setq i (1+ i))
      )
      (close fp)
      T
    )
  )
)

(defun karta:clip (path / cmd)
  (setq cmd (strcat "-NoProfile -WindowStyle Hidden -Command \"Get-Content -LiteralPath '" path "' -Raw -Encoding Default | Set-Clipboard\""))
  (startapp "powershell.exe" cmd)
)

(defun karta:select ( / ss)
  (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,LINE,ARC,CIRCLE,SPLINE,ELLIPSE"))))
  (if (null ss) (princ "\nНичего не выбрано."))
  ss
)

(defun c:KARTA ( / ss path)
  (setq ss (karta:select))
  (if ss
    (progn
      (setq path (strcat (if (getenv "TEMP") (getenv "TEMP") (getvar "TEMPPREFIX")) "\\karta_export.csv"))
      (if (karta:write ss path)
        (progn
          (karta:clip path)
          (princ (strcat "\nСкопировано в буфер: " (itoa (sslength ss)) " объект(ов). Вставьте в «Ситуативку» (Ctrl+V)."))
        )
      )
    )
  )
  (princ)
)

(defun c:KARTAF ( / ss path)
  (setq ss (karta:select))
  (if ss
    (progn
      (setq path (getfiled "Сохранить CSV для «Ситуативки»" "karta_export" "csv" 1))
      (if path
        (if (karta:write ss path)
          (princ (strcat "\nСохранено: " path))
        )
      )
    )
  )
  (princ)
)
(princ "\nЗагружено: KARTA — в буфер, KARTAF — в файл. Выберите полилинии/линии/дуги.")
(princ)
