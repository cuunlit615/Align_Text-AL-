;; =========================================================
;; AL & AL_SET (V2.4 - 防止搬移偏移)
;; =========================================================
(setq #DEF_TOT 20.0) ;; 預設雙行內距
(setq #DEF_GAP 40.0) ;; 預設接口間距

;; === Registry 基本設定 ===
(defun AL-Ensure-VL-COM () (vl-load-com) T)

(defun AL-Reg-Root () "HKEY_CURRENT_USER\\Software\\AlignTextAL") ; 你也可改為公司/團隊命名
(defun AL-Reg-Key-TOT () "TOT")
(defun AL-Reg-Key-GAP () "GAP")

(defun AL-Reg-Read-Num (key def)
  (AL-Ensure-VL-COM)
  (setq _v (vl-registry-read (AL-Reg-Root) key))
  (cond
    ((and _v (numberp (read _v))) (read _v))
    ((and _v (eq (type _v) 'STR)) (atof _v))
    (T def)
  )
)

(defun AL-Reg-Write-Num (key num)
  (AL-Ensure-VL-COM)
  ;; 為保險，以字串形式寫入
  (vl-registry-write (AL-Reg-Root) key (rtos num 2 6))
)

;; === 載入初始化 ===
(defun AL-Init-From-Registry (/ _tot _gap)
  (setq _tot (AL-Reg-Read-Num (AL-Reg-Key-TOT) #DEF_TOT))
  (setq _gap (AL-Reg-Read-Num (AL-Reg-Key-GAP) #DEF_GAP))
  ;; 同步給 USERR1/USERR2，讓 c:AL 照舊讀到
  (setvar "USERR1" _tot)
  (setvar "USERR2" _gap)
  ;; 若 Registry 未建，順便補寫（確保永久保存）
  (AL-Reg-Write-Num (AL-Reg-Key-TOT) _tot)
  (AL-Reg-Write-Num (AL-Reg-Key-GAP) _gap)
  (princ)
)

;; 載入即執行初始化（確保 c:AL 有值可用）
(AL-Init-From-Registry)

;; === 設定指令：改為寫入 Registry，同步 USERR1/USERR2 ===
(defun c:AL_SET (/ t_val g_val curTot curGap)
  ;; 先讀目前值（若使用者剛載入也確保有值）
  (setq curTot (getvar "USERR1"))
  (setq curGap (getvar "USERR2"))
  (if (= curTot 0.0) (setq curTot (AL-Reg-Read-Num (AL-Reg-Key-TOT) #DEF_TOT)))
  (if (= curGap 0.0) (setq curGap (AL-Reg-Read-Num (AL-Reg-Key-GAP) #DEF_GAP)))

  ;; 設定雙行內距
  (setq t_val (getdist (strcat "\n設定雙行內距 (或點選兩點) <" (rtos curTot) ">: ")))
  (if t_val
    (progn
      (AL-Reg-Write-Num (AL-Reg-Key-TOT) t_val)
      (setvar "USERR1" t_val)
    )
  )

  ;; 設定接口間距
  (setq g_val (getdist (strcat "\n設定接口間距 (或點選兩點) <" (rtos (getvar "USERR2")) ">: ")))
  (if g_val
    (progn
      (AL-Reg-Write-Num (AL-Reg-Key-GAP) g_val)
      (setvar "USERR2" g_val)
    )
  )

  (princ (strcat
          "\n設定已儲存（Registry）：內距 "
          (rtos (getvar "USERR1"))
          " / 接口 "
          (rtos (getvar "USERR2"))
        )
  )
  (princ)
)


(defun c:AL (/ ss p i lst hf cy g1 g2 tot gap)
  (setvar "CMDECHO" 0)

  ;; --- 自動初始化檢查 ---
  (if (= (getvar "USERR1") 0.0) (setvar "USERR1" #DEF_TOT))
  (if (= (getvar "USERR2") 0.0) (setvar "USERR2" #DEF_GAP))
  
  (setq tot (getvar "USERR1")
        gap (getvar "USERR2")
        hf (/ tot 2.0))

  ;; 步驟 1: 此時 OSNAP 是開啟的，你可以鎖定任何位置
  (if (and (setq ss (ssget '((0 . "TEXT"))))
           (setq p (getpoint "\n選取基準端點 (支援鎖點): ")))
    (progn
      ;; 將點選的點從目前的 UCS 轉換為世界座標 WCS
      (setq p (trans p 1 0)) 
      (setq cy (cadr p) i 0 lst nil)

      (repeat (sslength ss)
        ;; 抓取文字的對齊點 (11)，並記錄為 WCS 座標
        (setq lst (cons (list (ssname ss i) (cdr (assoc 11 (entget (ssname ss i))))) lst)
              i   (1+ i)))
      
      ;; 排序邏輯
      (setq lst (vl-sort lst '(lambda (a b) (> (cadr (cadr a)) (cadr (cadr b))))))
      
      (command "_undo" "_begin")
      
      (while (>= (length lst) 2)
        (setq g1 (nth 0 lst) g2 (nth 1 lst))
        
        ;; 步驟 2: 在搬移指令的「目標點」前面強行加入 "_non"
        ;; 這樣即使你的滑鼠剛好停在某個端點上，程式也會無視它，只去你算的座標
        (command "_move" (car g1) "" 
                 "_non" (trans (cadr g1) 0 1) 
                 "_non" (trans (list (car p) (+ cy hf) (caddr p)) 0 1))
        
        (command "_move" (car g2) "" 
                 "_non" (trans (cadr g2) 0 1) 
                 "_non" (trans (list (car p) (- cy hf) (caddr p)) 0 1))
        
        (setq cy (- cy gap)
              lst (cddr lst)))

      ;; 處理孤立項
      (if (= (length lst) 1)
        (command "_move" (caar lst) "" 
                 "_non" (trans (cadar lst) 0 1) 
                 "_non" (trans (list (car p) cy (caddr p)) 0 1)))
      
      (command "_undo" "_end")
      (princ "\n>> 文字對齊完成。")
    )
  )
  (setvar "CMDECHO" 1) 
  (princ)
)
