;;; slack-auth-extract-test.el --- credential extraction tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Tests for `slack-auth-extract'.  Everything runs against synthetic
;; fixtures: standard PBKDF2/HMAC test vectors, hand-built snappy
;; streams and a minimal LevelDB SSTable built in this file.  No real
;; credentials, keychain access or network is involved.

;;; Code:

(require 'ert)
(require 'slack-auth-extract)

(defun slack-auth-extract-test-hexify (bytes)
  "Return the hex representation of the unibyte string BYTES."
  (mapconcat (lambda (b) (format "%02x" b)) (append bytes nil) ""))

(defun slack-auth-extract-test-varint (n)
  "Encode N as a LevelDB varint, returned as an unibyte string."
  (let ((out ""))
    (while (>= n 128)
      (setq out (concat out (unibyte-string (logior 128 (logand n 127))))
            n (ash n -7)))
    (concat out (unibyte-string n))))

(defun slack-auth-extract-test-snappy-literals (data)
  "Encode the unibyte string DATA as a raw snappy stream of literals
only, prefixed by the uncompressed-length varint.  Literals longer
than 60 bytes use the extended length encoding."
  (let ((out (slack-auth-extract-test-varint (length data)))
        (i 0))
    (while (< i (length data))
      (let* ((take (min 700 (- (length data) i)))
             (value (1- take))
             (tag (if (< value 60)
                      (unibyte-string (ash value 2))
                    (let* ((nbytes (cond ((< value 256) 1)
                                         ((< value 65536) 2)
                                         (t 4)))
                           (rest value)
                           (bytes ""))
                      (dotimes (_ nbytes)
                        (setq bytes (concat bytes (unibyte-string
                                                   (logand rest 255)))
                              rest (ash rest -8)))
                      ;; tag = (59 + nbytes) << 2: the header stores
                      ;; "extra length bytes - 1" in its top six bits
                      (concat (unibyte-string (ash (+ 59 nbytes) 2))
                              bytes)))))
        (setq out (concat out tag (substring data i (+ i take)))
              i (+ i take))))
    out))

;;; PBKDF2-HMAC-SHA1 (RFC 6070) and HMAC-SHA1 (RFC 2202)

(ert-deftest slack-test-auth-extract-pbkdf2-rfc6070 ()
  "PBKDF2-HMAC-SHA1 matches the RFC 6070 test vectors."
  (should (string= (slack-auth-extract-test-hexify
                    (slack-auth-extract--pbkdf2-sha1 "password" "salt" 1 20))
                   "0c60c80f961f0e71f3a9b524af6012062fe037a6"))
  (should (string= (slack-auth-extract-test-hexify
                    (slack-auth-extract--pbkdf2-sha1 "password" "salt" 2 20))
                   "ea6c014dc72d6f8ccd1ed92ace1d41f0d8de8957"))
  (should (string= (slack-auth-extract-test-hexify
                    (slack-auth-extract--pbkdf2-sha1
                     "password" "salt" 4096 20))
                   "4b007901b765489abead49d926f721d065a429c1"))
  ;; a dklen that needs two PBKDF2 blocks (verified against Python's
  ;; hashlib.pbkdf2_hmac)
  (should (string= (slack-auth-extract-test-hexify
                    (slack-auth-extract--pbkdf2-sha1
                     "passwordPASSWORDsalt" "saltSALT" 4096 25))
                   "a439079b555280760fa8340f817e1041942fd82815ffb53a7d")))

(ert-deftest slack-test-auth-extract-hmac-sha1-rfc2202 ()
  "HMAC-SHA1 matches RFC 2202 vectors, including keys over the block size."
  (should (string= (slack-auth-extract-test-hexify
                    (slack-auth-extract--hmac-sha1
                     "key" "The quick brown fox jumps over the lazy dog"))
                   "de7c9b85b8b78aa6bc8a7a36f70a90701c9db4d9"))
  (should (string= (slack-auth-extract-test-hexify
                    (slack-auth-extract--hmac-sha1
                     (apply #'unibyte-string (make-list 80 #xaa))
                     "Test Using Larger Than Block-Size Key - Hash Key First"))
                   "aa4ae5e15272d00e95705637ce8a3b55ed402112")))

;;; Snappy decompression

(ert-deftest slack-test-auth-extract-snappy-literals ()
  "A literals-only stream decompresses to its input."
  (let ((data (string-as-unibyte "hello snappy world")))
    (should (equal (slack-auth-extract--snappy-decompress
                    (slack-auth-extract-test-snappy-literals data))
                   data))))

(ert-deftest slack-test-auth-extract-snappy-copies ()
  "Copy tags reconstruct repeated data, including overlapping copies."
  ;; "ab" as a literal, then a kind-1 copy of 6 bytes from 2 back
  (let* ((stream (concat (slack-auth-extract-test-varint 8)
                         (unibyte-string (ash 1 2)) ; literal, len 2
                         "ab"
                         (unibyte-string              ; copy len 6 off 2
                          (logior 1 (ash (- 6 4) 2) (ash 0 5))
                          2))))
    (should (equal (slack-auth-extract--snappy-decompress stream)
                   (string-as-unibyte "abababab"))))
  ;; an overlapping copy (offset 1) acts as a run-length repeat
  (let* ((stream (concat (slack-auth-extract-test-varint 5)
                         (unibyte-string 0) ; literal, len 1
                         "a"
                         (unibyte-string              ; copy len 4 off 1
                          (logior 1 (ash (- 4 4) 2) (ash 0 5))
                          1))))
    (should (equal (slack-auth-extract--snappy-decompress stream)
                   (string-as-unibyte "aaaaa")))))

(ert-deftest slack-test-auth-extract-snappy-long-literal ()
  "Literals longer than 60 bytes use the extended length encoding."
  (let ((data (string-as-unibyte (make-string 100 ?x))))
    (should (equal (slack-auth-extract--snappy-decompress
                    (slack-auth-extract-test-snappy-literals data))
                   data))))

;;; LevelDB SSTable parsing

(defun slack-auth-extract-test-block (entries)
  "Build a LevelDB data block from ENTRIES (alist of strings)."
  (let ((block "")
        (key ""))
    (dolist (entry entries)
      (let* ((shared 0)
             ;; shared prefix with the previous key, capped for simplicity
             (limit (min (length key) (length (car entry))))
             (end 0))
        (while (and (< end limit)
                    (= (aref key end) (aref (car entry) end)))
          (setq end (1+ end)))
        (setq shared end)
        (setq block (concat block
                            (slack-auth-extract-test-varint shared)
                            (slack-auth-extract-test-varint
                             (- (length (car entry)) shared))
                            (slack-auth-extract-test-varint
                             (length (cdr entry)))
                            (substring (car entry) shared)
                            (cdr entry))
              key (car entry))))
    ;; one restart at offset 0, then the restart count
    (concat block (unibyte-string 0 0 0 0) (unibyte-string 1 0 0 0))))

(defun slack-auth-extract-test-ldb (entries)
  "Build a minimal SSTable file string holding ENTRIES.
The data block is snappy-compressed so the whole pipeline
(footer, index, block reads, decompression) is exercised."
  (let* ((plain (slack-auth-extract-test-block entries))
         (data-block (slack-auth-extract-test-snappy-literals plain))
         (data-start 0)
         ;; block framing: content + type byte (1 = snappy) + 4 crc bytes
         (data-frame (concat data-block (unibyte-string 1) "crc4"))
         (data-end (length data-frame))
         (index (slack-auth-extract-test-block
                 (list (cons "k" (concat (slack-auth-extract-test-varint
                                          data-start)
                                         (slack-auth-extract-test-varint
                                          (length data-block)))))))
         (index-frame (concat index (unibyte-string 0) "crc4"))
         (index-start (length data-frame))
         (footer (concat (slack-auth-extract-test-varint 0)
                         (slack-auth-extract-test-varint 0)
                         (slack-auth-extract-test-varint index-start)
                         (slack-auth-extract-test-varint (length index))
                         (make-string (- 40 (length (slack-auth-extract-test-varint 0))
                                         (length (slack-auth-extract-test-varint 0))
                                         (length (slack-auth-extract-test-varint index-start))
                                         (length (slack-auth-extract-test-varint (length index))))
                                      0)
                         slack-auth-extract--ldb-magic)))
    (concat data-frame index-frame footer)))

(ert-deftest slack-test-auth-extract-ldb-tokens ()
  "Tokens are recovered from a snappy-compressed SSTable, stale and
duplicate candidates included."
  (let* ((token "xoxc-1111111111-abcdefghijklmnopqrst")
         (file (make-temp-file "slack-auth-extract-ldb"))
         (tokens nil))
    (unwind-protect
        (progn
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert (slack-auth-extract-test-ldb
                     (list (cons (concat "_file://app.slack.com" "\x00\x01" "team")
                                 (concat "{\"token\":\"" token "\"}"))
                           (cons "unrelated" "no tokens here"))))
            (write-region (point-min) (point-max) file nil 'silent))
          (setq tokens (slack-auth-extract--ldb-tokens file))
          (should (equal tokens (list token))))
      (delete-file file))))

(ert-deftest slack-test-auth-extract-scan-tokens-dedupes ()
  "The scan deduplicates candidates across files."
  (let* ((dir (make-temp-file "slack-auth-extract-scan" t))
         (token "xoxc-2222222222-abcdefghijklmnopqrst"))
    (unwind-protect
        (progn
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert token " junk " token)
            (write-region (point-min) (point-max)
                          (expand-file-name "099999.log" dir)
                          nil 'silent))
          (should (equal (slack-auth-extract--scan-tokens dir)
                         (list token))))
      (delete-directory dir t))))

;;; Cookie decryption

(ert-deftest slack-test-auth-extract-decrypt-roundtrip ()
  "A Chromium-style v10 blob decrypts: PBKDF2 key, 16-space IV,
M130 domain-hash prefix stripped.  Encrypted with openssl itself."
  (skip-unless (executable-find "openssl"))
  (let* ((password "a-test-safe-storage-secret")
         (host-key ".slack.com")
         (plaintext "xoxd-9999-a-test-cookie-value")
         (key (slack-auth-extract--pbkdf2-sha1 password "saltysalt" 1003 16))
         (hexkey (slack-auth-extract-test-hexify key))
         (hexiv (slack-auth-extract-test-hexify (make-string 16 #x20)))
         ;; encrypt plaintext WITH the M130 prefix, as Chrome M130+ does
         (with-hash (concat (slack-auth-extract--sha256
                             (slack-auth-extract--unibyte host-key))
                            plaintext))
         (ciphertext (slack-auth-extract--stdout
                      (slack-auth-extract--call
                       "openssl"
                       (list "enc" "-aes-128-cbc" "-K" hexkey "-iv" hexiv)
                       with-hash)))
         (blob (concat "v10" ciphertext)))
    (should ciphertext)
    (should (= (length ciphertext) 64)) ; 61 bytes of plaintext + PKCS#7
    (should (string= (slack-auth-extract-test-hexify
                      (slack-auth-extract--aes-decrypt ciphertext key
                                                       "-aes-128-cbc"))
                     (slack-auth-extract-test-hexify with-hash)))
    (should (equal (slack-auth-extract--decrypt-encvalue blob password host-key)
                   plaintext))))

(ert-deftest slack-test-auth-extract-decrypt-rejects-garbage ()
  "A blob that decrypts to non-printable bytes yields nil."
  (skip-unless (executable-find "openssl"))
  (let* ((password "another-secret")
         (key (slack-auth-extract--pbkdf2-sha1 password "saltysalt" 1003 16))
         (ciphertext (slack-auth-extract--stdout
                      (slack-auth-extract--call
                       "openssl"
                       (list "enc" "-aes-128-cbc"
                             "-K" (slack-auth-extract-test-hexify key)
                             "-iv" (slack-auth-extract-test-hexify
                                    (make-string 16 #x20)))
                       (unibyte-string 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))))
         (blob (concat "v10" ciphertext)))
    (should (null (slack-auth-extract--decrypt-encvalue
                   blob password "writerai.slack.com")))))

;;; misc helpers

(ert-deftest slack-test-auth-extract-hex-decode ()
  "Hex decoding round-trips through hexify."
  (let ((bytes (unibyte-string 0 1 127 128 254 255)))
    (should (equal (slack-auth-extract--hex-decode
                    (slack-auth-extract-test-hexify bytes))
                   bytes))))

(ert-deftest slack-test-auth-extract-printable-p ()
  "Only non-empty printable ASCII counts as a decrypted value."
  (should (slack-auth-extract--printable-p (string-as-unibyte "xoxd-ok")))
  (should (null (slack-auth-extract--printable-p "")))
  (should (null (slack-auth-extract--printable-p (unibyte-string 200 201)))))

(ert-deftest slack-test-auth-extract-d-without-prefix ()
  "Skip the d= in :cookie, but keep it for the validation request."
  (let ((validated-headers nil))
    (cl-letf (((symbol-function 'slack-auth-extract--app-dir)
               (lambda (kind)
                 ""))
              ((symbol-function 'slack-auth-extract--store-password)
               (lambda (kind)
                 ""))
              ((symbol-function 'slack-auth-extract--read-cookies)
               (lambda (dir password)
                 '(("d" . "xoxd-") ("d-s". "123"))))
              ((symbol-function 'slack-auth-extract--scan-tokens)
               (lambda (dir) (list 1)))
              ((symbol-function 'slack-auth-extract--validate)
               (lambda (token header)
                 (push header validated-headers)
                 (list "T"))))
      (should (string= (plist-get (slack-auth-extract--from-store 'desktop) :cookie)
                       "xoxd-; d-s=123"))
      ;; auth.test still needs a well-formed Cookie header: the d
      ;; cookie must carry its name even though :cookie does not.
      (should (equal validated-headers '("d=xoxd-; d-s=123"))))))

;;; Live extraction (opt-in only)
;; Set SLACK_LIVE_TEST=1 to run against the local Slack desktop app and
;; Chrome stores on this machine.  The assertions deliberately only
;; touch source names and string lengths, never credential values, so a
;; failure report cannot leak secrets.

(ert-deftest slack-test-auth-extract-live-credentials ()
  "Extract and validate real credentials from this machine's stores."
  (skip-unless (and (getenv "SLACK_LIVE_TEST")
                    (executable-find "curl")
                    (executable-find "sqlite3")
                    (executable-find "openssl")))
  (let* ((creds (slack-auth-extract-credentials))
         (source (plist-get creds :source))
         (token-length (length (plist-get creds :token)))
         (ent-length (length (plist-get creds :enterprise-token)))
         (cookie-length (length (plist-get creds :cookie))))
    (should (stringp source))
    (should (> token-length 50))
    (should (>= cookie-length 50))
    ;; the desktop app store also holds the enterprise-grid token
    (when (equal source "Slack desktop app")
      (should (> ent-length 50)))
    (message "LIVE extraction: source=%s, token %d chars, enterprise token %d chars, cookie %d chars"
             source token-length ent-length cookie-length)))

(provide 'slack-auth-extract-test)
;;; slack-auth-extract-test.el ends here
