;;; rg-test.el -*- lexical-binding: t -*-

(load (expand-file-name "test-helper" (file-name-directory load-file-name)))

(require 'rg)

(defun toncs-test-rg-match-strings (content)
  "CONTENT 1 行のファイルを \"foo\" で rg 検索し、強調されたマッチ文字列のリストを返す。
`rg-use-json-output' は変更せず、`toncs-config-rg-configure' が設定した値で動かす。"
  (let ((dir (make-temp-file "toncs-rg-test" t))
        (buffer-name "*rg*"))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" dir)
            (insert content "\n"))
          (when (get-buffer buffer-name)
            (kill-buffer buffer-name))
          (rg-run "foo" "everything" dir t)
          (let ((buffer (get-buffer buffer-name)))
            (with-timeout (10 (error "rg が 10 秒以内に終了しなかった"))
              (while (get-buffer-process buffer)
                (accept-process-output nil 0.1)))
            (with-current-buffer buffer
              (let ((pos (point-min))
                    matches)
                (while (setq pos (text-property-not-all pos (point-max) 'font-lock-face nil))
                  (let ((end (or (next-single-property-change pos 'font-lock-face)
                                 (point-max))))
                    (when (eq (get-text-property pos 'font-lock-face) 'rg-match-face)
                      (push (buffer-substring-no-properties pos end) matches))
                    (setq pos end)))
                (nreverse matches)))))
      (when (get-buffer buffer-name)
        (kill-buffer buffer-name))
      (delete-directory dir t))))

(ert-deftest rg-highlights-match-after-multibyte-text-test ()
  "多バイト文字の後ろにあるマッチが、正しい範囲で強調される。
rg の JSON 出力の解析は、ripgrep が返すバイト位置を文字位置として扱うため、
`rg-use-json-output' が t のままだと日本語を含む行で args-out-of-range になる。
`toncs-config-rg-configure' はこれを避けるため nil にしている。"
  :tags '(rg)
  (skip-unless (executable-find "rg"))
  (should (equal (toncs-test-rg-match-strings "あいうえお foo bar") '("foo"))))

(ert-deftest rg-wgrep-edit-is-written-to-file-test ()
  "rg の結果バッファで wgrep 編集した内容が、元のファイルへ書き戻される。"
  :tags '(rg)
  (skip-unless (executable-find "rg"))
  (let* ((dir (make-temp-file "toncs-rg-test" t))
         (file (expand-file-name "a.txt" dir))
         (buffer-name "*rg*"))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "あいうえお foo bar\n"))
          (when (get-buffer buffer-name)
            (kill-buffer buffer-name))
          (rg-run "foo" "everything" dir t)
          (let ((buffer (get-buffer buffer-name)))
            (with-timeout (10 (error "rg が 10 秒以内に終了しなかった"))
              (while (get-buffer-process buffer)
                (accept-process-output nil 0.1)))
            (with-current-buffer buffer
              (wgrep-change-to-wgrep-mode)
              (goto-char (point-min))
              (search-forward "あいうえお foo")
              (goto-char (match-beginning 0))
              (search-forward "foo")
              (replace-match "baz")
              (wgrep-finish-edit)))
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "あいうえお baz bar\n")))
      (when-let* ((buffer (get-file-buffer file)))
        (kill-buffer buffer))
      (when (get-buffer buffer-name)
        (kill-buffer buffer-name))
      (delete-directory dir t))))

(ert-deftest rg-highlights-match-in-ascii-text-test ()
  "ASCII だけの行では、設定に依らずマッチが強調される。上の日本語のテストとの対照。"
  :tags '(rg)
  (skip-unless (executable-find "rg"))
  (should (equal (toncs-test-rg-match-strings "abc foo bar") '("foo"))))
