;;; init-org-ppt.el --- 从笔记生成或按标题同步 Beamer *_ppt.org -*- lexical-binding: t -*-
;;; Commentary:
;; 散文 Org 笔记对应一份兄弟幻灯片 `NAME_ppt.org'。
;; 第一次生成只保留标题骨架和 Beamer 前言，正文丢掉；已有 `_ppt.org' 时按标题
;; 对齐，只改标题行，PPT 正文、`\framebreak'、字号行和 PPT 独有标题都留下。
;;; Code:

(defun cdadar/org-ppt--section-id (sec)
  (cons (plist-get sec :level) (plist-get sec :headline)))

(defun cdadar/org-ppt--parse-buffer ()
  (unless (derived-mode-p 'org-mode)
    (org-mode))
  (let* ((headlines (org-element-map (org-element-parse-buffer) 'headline #'identity))
         (preamble-end (if headlines
                           (org-element-property :begin (car headlines))
                         (point-max)))
         (sections nil)
         (n (length headlines)))
    (dotimes (i n)
      (let* ((hl (nth i headlines))
             (beg (org-element-property :begin hl))
             (next (if (< (1+ i) n)
                       (org-element-property :begin (nth (1+ i) headlines))
                     (point-max))))
        (goto-char beg)
        (push (list :level (org-element-property :level hl)
                    :headline (org-element-property :raw-value hl)
                    :heading-line (buffer-substring-no-properties
                                   (line-beginning-position) (line-end-position))
                    :body (buffer-substring-no-properties (line-end-position) next))
              sections)))
    (list :preamble (buffer-substring-no-properties (point-min) preamble-end)
          :sections (nreverse sections))))

(defun cdadar/org-ppt--parse-file (file)
  (let ((visiting (find-buffer-visiting file)))
    (if visiting
        (with-current-buffer visiting
          (cdadar/org-ppt--parse-buffer))
      (with-temp-buffer
        (insert-file-contents file)
        (org-mode)
        (cdadar/org-ppt--parse-buffer)))))

(defun cdadar/org-ppt--heading-ids (doc)
  (mapcar #'cdadar/org-ppt--section-id (plist-get doc :sections)))

(defun cdadar/org-ppt--pair (file)
  (let* ((file (expand-file-name file))
         (dir (file-name-directory file))
         (base (file-name-nondirectory file)))
    (cond
     ((string-match "\\`\\(.+\\)_ppt\\.org\\'" base)
      (cons (expand-file-name (concat (match-string 1 base) ".org") dir)
            file))
     ((string-match "\\`\\(.+\\)\\.org\\'" base)
      (cons file
            (expand-file-name (concat (match-string 1 base) "_ppt.org") dir)))
     (t (user-error "Not an Org file: %s" file)))))

(defun cdadar/org-ppt--snippet-file ()
  (let ((path (expand-file-name "snippets/org-mode/export_beamer"
                                user-emacs-directory)))
    (unless (file-exists-p path)
      (user-error "Beamer snippet missing: %s" path))
    path))

(defun cdadar/org-ppt--source-title (source-file)
  (with-temp-buffer
    (insert-file-contents source-file)
    (goto-char (point-min))
    (if (re-search-forward "^#\\+title:[ \t]*\\(.*\\)$" nil t)
        (let ((title (string-trim (match-string 1))))
          (if (string-empty-p title)
              (file-name-base source-file)
            title))
      (file-name-base source-file))))

(defun cdadar/org-ppt--beamer-preamble (title)
  (with-temp-buffer
    (insert-file-contents (cdadar/org-ppt--snippet-file))
    (goto-char (point-min))
    (while (and (not (eobp))
                (looking-at "^# \\(-\\*-\\|name:\\|key:\\|--\\)"))
      (forward-line 1))
    (let ((text (buffer-substring-no-properties (point) (point-max))))
      (setq text (replace-regexp-in-string
                  "\\${\\([0-9]+\\):\\([^}]*\\)}"
                  (lambda (match)
                    (if (string= (match-string 1 match) "1")
                        title
                      ""))
                  text t t))
      (setq text (replace-regexp-in-string "^#\\+\\(SUBTITLE\\|AUTHOR\\):[ \t]*\n" "" text))
      (setq text (replace-regexp-in-string "[ \t]*\\$0[ \t\n]*\\'" "\n" text))
      text)))

(defun cdadar/org-ppt--generate-text (source-file source-doc)
  (concat
   ":PROPERTIES:\n:ID:       " (org-id-new) "\n:END:\n"
   (cdadar/org-ppt--beamer-preamble (cdadar/org-ppt--source-title source-file))
   (mapconcat (lambda (sec)
                (concat (plist-get sec :heading-line) "\n"))
              (plist-get source-doc :sections)
              "")))

(defun cdadar/org-ppt--lcs-pairs (src-ids ppt-ids)
  (let* ((n (length src-ids))
         (m (length ppt-ids))
         (dp (make-vector (1+ n) nil)))
    (dotimes (i (1+ n))
      (aset dp i (make-vector (1+ m) 0)))
    (dotimes (i n)
      (dotimes (j m)
        (aset (aref dp (1+ i)) (1+ j)
              (if (equal (nth i src-ids) (nth j ppt-ids))
                  (1+ (aref (aref dp i) j))
                (max (aref (aref dp i) (1+ j))
                     (aref (aref dp (1+ i)) j))))))
    (let ((i n) (j m) pairs)
      (while (and (> i 0) (> j 0))
        (cond
         ((equal (nth (1- i) src-ids) (nth (1- j) ppt-ids))
          (push (cons (1- i) (1- j)) pairs)
          (setq i (1- i) j (1- j)))
         ((> (aref (aref dp (1- i)) j) (aref (aref dp i) (1- j)))
          (setq i (1- i)))
         (t
          (setq j (1- j)))))
      pairs)))

(defun cdadar/org-ppt--align (src-secs ppt-secs)
  (let* ((pairs (cdadar/org-ppt--lcs-pairs
                 (mapcar #'cdadar/org-ppt--section-id src-secs)
                 (mapcar #'cdadar/org-ppt--section-id ppt-secs)))
         (n (length src-secs))
         (m (length ppt-secs))
         (anchors (append (list (cons -1 -1)) pairs (list (cons n m))))
         (out nil)
         (prev (car anchors)))
    (dolist (cur (cdr anchors))
      (when (and (= (- (car cur) (car prev)) 2)
                 (= (- (cdr cur) (cdr prev)) 2))
        (push (cons (1+ (car prev)) (1+ (cdr prev))) out))
      (when (and (>= (car cur) 0) (< (car cur) n))
        (push cur out))
      (setq prev cur))
    (nreverse out)))

(defun cdadar/org-ppt--empty-section (sec)
  (list :level (plist-get sec :level)
        :headline (plist-get sec :headline)
        :heading-line (plist-get sec :heading-line)
        :body "\n"))

(defun cdadar/org-ppt--sync-sections (src-secs ppt-secs)
  (let* ((pairs (cdadar/org-ppt--align src-secs ppt-secs))
         (out nil)
         (si 0)
         (pi 0))
    (dolist (pair pairs)
      (let ((s (car pair))
            (p (cdr pair)))
        (while (< pi p)
          (push (nth pi ppt-secs) out)
          (setq pi (1+ pi)))
        (while (< si s)
          (push (cdadar/org-ppt--empty-section (nth si src-secs)) out)
          (setq si (1+ si)))
        (let ((src (nth s src-secs))
              (ppt (nth p ppt-secs)))
          (push (list :level (plist-get src :level)
                      :headline (plist-get src :headline)
                      :heading-line (plist-get src :heading-line)
                      :body (plist-get ppt :body))
                out))
        (setq si (1+ s) pi (1+ p))))
    (while (< pi (length ppt-secs))
      (push (nth pi ppt-secs) out)
      (setq pi (1+ pi)))
    (while (< si (length src-secs))
      (push (cdadar/org-ppt--empty-section (nth si src-secs)) out)
      (setq si (1+ si)))
    (nreverse out)))

(defun cdadar/org-ppt--render (preamble sections)
  (concat preamble
          (mapconcat (lambda (sec)
                       (concat (plist-get sec :heading-line)
                               (plist-get sec :body)))
                     sections
                     "")))

(defun cdadar/org-ppt--read-file (file)
  (let ((buf (find-buffer-visiting file)))
    (if buf
        (with-current-buffer buf
          (buffer-substring-no-properties (point-min) (point-max)))
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string)))))

(defun cdadar/org-ppt--write (file text)
  (let ((buf (find-buffer-visiting file)))
    (if buf
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert text)
            (save-buffer)))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region text nil file nil 'silent)))))

;;;###autoload
(defun cdadar/org-sync-ppt ()
  "Create or heading-sync the sibling Beamer file `*_ppt.org'.
From `NAME.org', the PPT file is `NAME_ppt.org' in the same directory.
From `NAME_ppt.org', the source is `NAME.org'.  The source file is never written.
On first generate, copy every source heading and drop the source body.
When the PPT file already exists, rewrite only headings that drifted;
PPT body text and PPT-only headings stay."
  (interactive)
  (require 'org)
  (require 'org-element)
  (require 'org-id)
  (let ((file (buffer-file-name)))
    (unless (and file (string-match-p "\\.org\\'" file))
      (user-error "当前 buffer 没有访问 .org 文件"))
    (let* ((pair (cdadar/org-ppt--pair file))
           (source (car pair))
           (ppt (cdr pair)))
      (unless (file-exists-p source)
        (user-error "找不到源文件: %s" source))
      (let ((source-doc (if (equal (expand-file-name file) source)
                            (cdadar/org-ppt--parse-buffer)
                          (cdadar/org-ppt--parse-file source))))
        (if (not (file-exists-p ppt))
            (progn
              (cdadar/org-ppt--write
               ppt (cdadar/org-ppt--generate-text source source-doc))
              (find-file ppt)
              (message "已生成 %s" (file-name-nondirectory ppt)))
          (let* ((ppt-doc (if (equal (expand-file-name file) ppt)
                              (cdadar/org-ppt--parse-buffer)
                            (cdadar/org-ppt--parse-file ppt)))
                 (src-ids (cdadar/org-ppt--heading-ids source-doc))
                 (ppt-ids (cdadar/org-ppt--heading-ids ppt-doc)))
            (if (equal src-ids ppt-ids)
                (progn
                  (find-file ppt)
                  (message "PPT 标题已与源文件一致"))
              (let* ((merged (cdadar/org-ppt--sync-sections
                              (plist-get source-doc :sections)
                              (plist-get ppt-doc :sections)))
                     (new (cdadar/org-ppt--render
                           (plist-get ppt-doc :preamble) merged))
                     (old (cdadar/org-ppt--read-file ppt)))
                (unless (equal new old)
                  (cdadar/org-ppt--write ppt new))
                (find-file ppt)
                (if (equal new old)
                    (message "PPT 标题骨架已对齐，文件未改")
                  (message "已按源标题同步 %s"
                           (file-name-nondirectory ppt)))))))))))

(provide 'init-org-ppt)
;;; init-org-ppt.el ends here
