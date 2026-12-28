;;; slack-auth-extract.el --- extract Slack credentials from local clients -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Extract Slack credentials (xoxc tokens and the session cookies:
;; d, dbd, d-s and lc) from the
;; local Chromium stores of the Slack desktop app and Chrome, so
;; `slack-refresh-token' can fill a team without manual copy-paste.
;;
;; Three pieces are involved, all reading documented on-disk formats with
;; system tools only (security/secret-tool, sqlite3, openssl):
;;
;; - tokens: Chromium keeps the web client's localStorage in a LevelDB
;;   database; the tokens are plain strings inside (possibly
;;   snappy-compressed) records, so we parse the SSTable files and scan
;;   for token patterns.  Candidates are then verified against
;;   auth.test, because the stores keep stale rotated copies next to
;;   the live ones.
;; - cookies: Chromium's Cookies SQLite database encrypts values with
;;   AES-CBC, with the key derived via PBKDF2 from a secret held in the
;;   OS keychain ("Slack Safe Storage" / "Chrome Safe Storage" on
;;   macOS).  Chrome M130+ prepends a sha256(host_key) prefix to the
;;   plaintext, which we strip after decryption.
;; - validation: auth.test tells us whether a candidate is alive and,
;;   from team_id, whether it is a workspace (T...) or enterprise org
;;   (E...) token.
;;
;; Note on sessions: the Slack desktop app's session is not bound by
;; DBSC, so its d cookie alone is enough and does not rotate.  A
;; Chrome session is device-bound: its requests need the d cookie AND
;; the dbd cookie, and dbd is re-issued roughly every 30 minutes while
;; Chrome runs, so credentials extracted from Chrome only bridge until
;; the next rotation.  The websocket handshake additionally wants the
;; lc and d-s cookies of the browser session, so those are extracted
;; alongside d and dbd and registered in the same cookie string.
;;
;; sqlite3, openssl and curl are expected on the PATH; when a source
;; fails for any reason the next one is tried.

;;; Code:

(require 'subr-x)
(require 'dash)

(defgroup slack-auth-extract nil
  "Extract Slack credentials from local client stores."
  :prefix "slack-auth-extract-"
  :group 'slack)

(defcustom slack-auth-extract-chrome-profile "Default"
  "Chrome profile directory to extract credentials from."
  :type 'string
  :group 'slack-auth-extract)

(defcustom slack-auth-extract-timeout 15
  "Seconds allowed for one auth.test validation request."
  :type 'integer
  :group 'slack-auth-extract)

(defconst slack-auth-extract--token-regexp
  "xoxc-[A-Za-z0-9%_.~+=-]\\{20,\\}")

(defconst slack-auth-extract--ldb-magic
  (unibyte-string #x57 #xfb #x80 #x8b #x24 #x75 #x47 #xdb)
  "The little-endian LevelDB SSTable footer magic bytes.")

(defun slack-auth-extract--call (program args &optional input)
  "Run PROGRAM with ARGS and INPUT on stdin, return (STATUS . OUTPUT).
OUTPUT is always an unibyte string, so binary subprocess output
survives comparison and slicing.  Returns nil when PROGRAM does
not exist, so a missing optional tool (e.g. kwallet-cli) just
fails that source instead of aborting it."
  (if (not (executable-find program))
      nil
    (let ((coding-system-for-read 'binary)
          (coding-system-for-write 'binary))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (let ((status (apply #'call-process-region input nil program nil t nil args)))
          (cons status (buffer-string)))))))

(defun slack-auth-extract--stdout (result)
  "Return the output of RESULT when its status is zero."
  (when (and (consp result) (zerop (car result)))
    (cdr result)))

(defun slack-auth-extract--unibyte (string)
  "Return STRING as an unibyte string, encoding non-ASCII chars as bytes."
  (encode-coding-string string 'binary))

;;; SHA1 / PBKDF2

(defun slack-auth-extract--sha1 (bytes)
  "Return the SHA1 of the unibyte string BYTES as an unibyte string."
  (secure-hash 'sha1 bytes nil nil t))

(defun slack-auth-extract--sha256 (bytes)
  "Return the SHA256 of the unibyte string BYTES as an unibyte string."
  (secure-hash 'sha256 bytes nil nil t))

(defun slack-auth-extract--xor-block (a b)
  "Return the bytewise XOR of the equal-length unibyte strings A and B."
  (let ((out (make-string (length a) 0)))
    (dotimes (i (length a))
      (aset out i (logxor (aref a i) (aref b i))))
    out))

(defun slack-auth-extract--hmac-sha1 (key msg)
  "Return the HMAC-SHA1 of MSG under KEY, both unibyte strings."
  (setq key (slack-auth-extract--unibyte key) msg (slack-auth-extract--unibyte msg))
  (when (> (length key) 64)
    (setq key (slack-auth-extract--sha1 key)))
  (let ((padded (concat key (make-string (- 64 (length key)) 0)))
        (ipad (make-string 64 #x36))
        (opad (make-string 64 #x5c)))
    (slack-auth-extract--sha1
     (concat (slack-auth-extract--xor-block opad padded)
             (slack-auth-extract--sha1
              (concat (slack-auth-extract--xor-block ipad padded) msg))))))

(defun slack-auth-extract--pbkdf2-sha1 (password salt iterations dklen)
  "Derive DKLEN bytes from PASSWORD and SALT with PBKDF2-HMAC-SHA1."
  (let ((blocks (ceiling dklen 20))
        (out ""))
    (dotimes (block blocks)
      (let* ((index (+ block 1))
             ;; U1 = HMAC(P, S || INT(i)) with INT big-endian
             (u (slack-auth-extract--hmac-sha1
                 password
                 (concat salt
                         (unibyte-string
                          (logand (ash index -24) #xff)
                          (logand (ash index -16) #xff)
                          (logand (ash index -8) #xff)
                          (logand index #xff)))))
             (acc (make-string 20 0)))
        (dotimes (_ iterations)
          (setq acc (slack-auth-extract--xor-block acc u))
          (setq u (slack-auth-extract--hmac-sha1 password u)))
        (setq out (concat out (substring acc 0 (min 20 (- dklen (length out))))))))
    out))

;;; AES decryption via openssl

(defun slack-auth-extract--aes-decrypt (ciphertext key-bytes cipher)
  "Decrypt CIPHERTEXT with AES-CBC using KEY-BYTES and CIPHER (an
openssl name like \"-aes-128-cbc\"), with Chromium's IV of 16 space
bytes.  Returns the decrypted bytes or nil."
  (let* ((iv (make-string 16 #x20))
         (hexkey (mapconcat (lambda (b) (format "%02x" b))
                            (append (slack-auth-extract--unibyte key-bytes) nil) ""))
         (hexiv (mapconcat (lambda (b) (format "%02x" b))
                           (append (slack-auth-extract--unibyte iv) nil) ""))
         (result (slack-auth-extract--call
                  "openssl" (list "enc" cipher "-d" "-K" hexkey "-iv" hexiv)
                  ciphertext)))
    (slack-auth-extract--stdout result)))

(defun slack-auth-extract--printable-p (bytes)
  "Return t when BYTES is a non-empty ASCII printable string."
  (and (> (length bytes) 0)
       (--all-p (and (>= it 32) (< it 127)) (append bytes nil))))

;;; Cookies

(defconst slack-auth-extract--cookie-schemes
  '((16 . 1003) (32 . 1003) (16 . 1) (32 . 1))
  "Key length and PBKDF2 iteration count pairs to try, macOS order
first (1003 iterations), then the Linux v10 variant (1 iteration).")

(defun slack-auth-extract--decrypt-encvalue (blob password host-key)
  "Decrypt the Chromium encrypted cookie BLOB with PASSWORD for HOST-KEY.
Tries the known schemes in `slack-auth-extract--cookie-schemes' and
strips the Chrome M130+ sha256(host_key) plaintext prefix.  Returns
the plaintext string or nil."
  (let* ((blob (slack-auth-extract--unibyte blob))
         (prefix (and (>= (length blob) 3) (substring blob 0 3)))
         (ciphertext (if (member prefix '("v10" "v11"))
                         (substring blob 3)
                       blob))
         (domain-hash (slack-auth-extract--sha256 (slack-auth-extract--unibyte host-key)))
         (schemes slack-auth-extract--cookie-schemes)
         (plain nil))
    (while (and (not plain) schemes)
      (-let* (((keylen . iterations) (car schemes))
              (cipher (if (= keylen 32) "-aes-256-cbc" "-aes-128-cbc"))
              (key (slack-auth-extract--pbkdf2-sha1
                    password "saltysalt" iterations keylen))
              (decrypted (slack-auth-extract--aes-decrypt
                          ciphertext key cipher)))
        (setq schemes (cdr schemes))
        (when (and decrypted (>= (length decrypted) 32)
                   (string= (substring decrypted 0 32) domain-hash))
          (setq decrypted (substring decrypted 32)))
        (when (slack-auth-extract--printable-p decrypted)
          (setq plain decrypted))))
    plain))

(defun slack-auth-extract--store-password (kind)
  "Return the safe-storage secret for KIND, either `desktop' or `chrome'."
  (if (eq system-type 'darwin)
      (-when-let (output (slack-auth-extract--stdout
                          (slack-auth-extract--call
                           "security" (list "find-generic-password" "-s"
                                            (if (eq kind 'chrome)
                                                "Chrome Safe Storage"
                                              "Slack Safe Storage")
                                            "-w"))))
        (string-trim-right output "\n"))
    ;; Linux: try the keyring daemons, then Chromium's well-known default
    (or (-when-let (tool (executable-find "secret-tool"))
          (--some
           (-when-let (output (slack-auth-extract--stdout
                               (slack-auth-extract--call
                                tool (list "lookup" "application" it))))
             (string-trim-right output "\n"))
           (if (eq kind 'chrome) '("chrome" "chromium") '("slack" "chrome"))))
        (-when-let (output (slack-auth-extract--stdout
                            (slack-auth-extract--call
                             "kwallet-cli"
                             (list "read" "-w" "kdewallet"
                                   (if (eq kind 'chrome)
                                       "Chrome Safe Storage"
                                     "Slack Safe Storage")
                                   "Chrome"))))
          (string-trim-right output "\n"))
        "peanuts")))

(defun slack-auth-extract--read-cookies (app-dir password)
  "Return an alist of (NAME . VALUE) for the slack cookies in APP-DIR.
Values are decrypted with PASSWORD.  sqlite3 runs in quote mode, so
blobs come back hex-encoded and survive the pipe."
  (let* ((db (expand-file-name "Cookies" app-dir))
         (tmp (make-temp-file "slack-auth-extract-cookies"))
         (cookies nil))
    (unwind-protect
        (progn
          (copy-file db tmp t)
          ;; Chromium runs the cookie database in WAL mode; a fresh dbd
          ;; cookie may only exist in the -wal file, so bring it along.
          (dolist (side '("-wal" "-shm"))
            (let ((source (concat db side)))
              (when (file-exists-p source)
                (copy-file source (concat tmp side) t))))
          (-when-let (output (slack-auth-extract--stdout
                              (slack-auth-extract--call
                               "sqlite3"
                               (list "-cmd" ".mode quote" tmp
                                     "select host_key, name, encrypted_value from cookies where name in ('d','dbd','d-s','lc') and host_key like '%slack.com';"))))
            (dolist (row (split-string output "\n" t))
              ;; .mode quote renders a row as 'text','text',X'HEX':
              ;; text fields in single quotes, blobs as X'...' hex.
              ;; (Host and cookie names never contain a quoted comma,
              ;; so a single non-greedy match over the row is safe.)
              (when (string-match
                     "^'\\(.+?\\)','\\(.+?\\)',X'\\([0-9A-Fa-f]+\\)'$"
                     row)
                (let* ((host (match-string 1 row))
                       (name (match-string 2 row))
                       (plain (slack-auth-extract--decrypt-encvalue
                               (slack-auth-extract--hex-decode
                                (match-string 3 row))
                               password host)))
                  (when plain
                    (push (cons name plain) cookies)))))))
      (delete-file tmp))
    cookies))

(defun slack-auth-extract--hex-decode (hex)
  "Return the unibyte string encoded as HEX."
  (let ((out (make-string (/ (length hex) 2) 0)))
    (dotimes (i (length out))
      (aset out i (string-to-number (substring hex (* i 2) (+ (* i 2) 2)) 16)))
    out))

;;; Snappy decompression

(defun slack-auth-extract--varint (data i)
  "Read a LevelDB varint from the unibyte string DATA at I.
Returns (VALUE . NEXT-INDEX)."
  (let ((result 0) (shift 0) byte)
    (while (progn
             (setq byte (aref data i) i (1+ i))
             (setq result (logior result (ash (logand byte 127) shift)))
             (not (zerop (logand byte 128))))
      (setq shift (+ shift 7)))
    (cons result i)))

(defun slack-auth-extract--le (data i width)
  "Read a WIDTH-byte little-endian integer from DATA at I.
Returns (VALUE . NEXT-INDEX)."
  (let ((value 0))
    (dotimes (k width)
      (setq value (logior value (ash (aref data (+ i k)) (* 8 k)))))
    (cons value (+ i width))))

(defun slack-auth-extract--snappy-decompress (data)
  "Decompress the raw snappy stream DATA (unibyte string)."
  (setq data (slack-auth-extract--unibyte data))
  (let* ((head (slack-auth-extract--varint data 0))
         (size (car head))
         (i (cdr head))
         (n (length data)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (while (and (< i n) (< (buffer-size) size))
        (let* ((tag (aref data i))
               (kind (logand tag 3)))
          (setq i (1+ i))
          (if (zerop kind)
              ;; literal
              (let* ((len (1+ (ash tag -2))))
                (when (> len 60)
                  (-let (((extra-len . next) (slack-auth-extract--le
                                              data i (- len 60))))
                    (setq len (1+ extra-len) i next)))
                (insert (substring data i (+ i len)))
                (setq i (+ i len)))
            ;; copies: a copy may overlap its own output (offset < length),
            ;; so the pattern is repeated cyclically until LEN bytes exist
            (let ((len nil) (off nil))
              (pcase kind
                (1 (setq len (+ (logand (ash tag -2) 7) 4)
                         off (+ (ash (ash tag -5) 8) (aref data i)))
                   (setq i (1+ i)))
                (2 (-let (((o . next) (slack-auth-extract--le data i 2)))
                     (setq len (+ (ash tag -2) 1) off o i next)))
                (3 (-let (((o . next) (slack-auth-extract--le data i 4)))
                     (setq len (+ (ash tag -2) 1) off o i next))))
              (let* ((pattern (buffer-substring (- (point-max) off) (point-max)))
                     (remaining len))
                (while (> remaining 0)
                  (let ((take (min remaining (length pattern))))
                    (insert (substring pattern 0 take))
                    (setq remaining (- remaining take)))))))))
      (buffer-string))))

;;; LevelDB SSTable parsing

(defun slack-auth-extract--read-block (data offset size)
  "Read the LevelDB block at OFFSET/SIZE from the file string DATA,
decompressing it when snappy-compressed.  Returns the block bytes or
nil for unsupported compression."
  (let ((type (aref data (+ offset size)))
        (raw (substring data offset (+ offset size))))
    (pcase type
      (0 raw)
      (1 (slack-auth-extract--snappy-decompress raw))
      (_ nil))))

(defun slack-auth-extract--block-entries (block)
  "Return the (KEY . VALUE) pairs of the decoded LevelDB BLOCK, or nil."
  (when (and block (> (length block) 4))
    (let* ((restarts (car (slack-auth-extract--le block (- (length block) 4) 4)))
           (limit (- (length block) 4 (* 4 restarts)))
           (i 0)
           (key "")
           (entries nil)
           (done nil))
      (while (and (not done) (< i limit))
        (condition-case nil
            (-let* (((shared . j) (slack-auth-extract--varint block i))
                    ((non-shared . j) (slack-auth-extract--varint block j))
                    ((vlen . j) (slack-auth-extract--varint block j)))
              (if (> (+ j non-shared vlen) limit)
                  (setq done t)
                (setq key (concat (substring key 0 shared)
                                  (substring block j (+ j non-shared)))
                      i (+ j non-shared))
                (push (cons key (substring block i (+ i vlen))) entries)
                (setq i (+ i vlen))))
          (error (setq done t))))
      (nreverse entries))))

(defun slack-auth-extract--ldb-tokens (file)
  "Scan the LevelDB SSTable FILE for xoxc token candidates."
  (let ((tokens nil))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (let ((data (buffer-string))
            (size (buffer-size)))
        (when (> size 48)
          (when (string= (substring data (- size 8))
                         slack-auth-extract--ldb-magic)
            (-let* ((footer (substring data (- size 48)))
                    ((_meta-off . i) (slack-auth-extract--varint footer 0))
                    ((_meta-size . i) (slack-auth-extract--varint footer i))
                    ((idx-off . i) (slack-auth-extract--varint footer i))
                    ((idx-size . _i) (slack-auth-extract--varint footer i))
                    (index (slack-auth-extract--read-block data idx-off idx-size)))
              (dolist (entry (slack-auth-extract--block-entries index))
                (-let* (((_ . handle) entry)
                        ((off . i) (slack-auth-extract--varint handle 0))
                        ((blk-size . _i) (slack-auth-extract--varint handle i))
                        (block (slack-auth-extract--read-block data off blk-size)))
                  (dolist (pair (slack-auth-extract--block-entries block))
                    (dolist (part (list (car pair) (cdr pair)))
                      (let ((pos 0))
                        (while (string-match slack-auth-extract--token-regexp
                                             part pos)
                          (push (match-string 0 part) tokens)
                          (setq pos (match-end 0)))))))))))))
    tokens))

;;; Token scanning

(defun slack-auth-extract--scan-tokens (leveldb-dir)
  "Scan the LevelDB files under LEVELDB-DIR for xoxc token candidates.
SSTable (.ldb) files are parsed with snappy decompression; write-ahead
(.log) files are scanned raw since their latest writes are typically
uncompressed.  Returns a deduplicated list."
  (let ((tokens nil))
    (dolist (file (append (directory-files leveldb-dir t "\\.ldb\\'" t)
                          (directory-files leveldb-dir t "\\.log\\'" t)))
      (if (string-suffix-p ".ldb" file)
          (setq tokens (append (slack-auth-extract--ldb-tokens file) tokens))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (let ((content (buffer-string))
                (pos 0))
            (while (string-match slack-auth-extract--token-regexp content pos)
              (push (match-string 0 content) tokens)
              (setq pos (match-end 0)))))))
    (-distinct tokens)))

;;; Validation

(defun slack-auth-extract--validate (token cookie-header)
  "Verify TOKEN with COOKIE-HEADER against auth.test.
Returns (TEAM-ID . URL) when the token is alive, nil otherwise."
  (-when-let (output (slack-auth-extract--stdout
                      (slack-auth-extract--call
                       "curl"
                       (list "-s" "--max-time"
                             (number-to-string slack-auth-extract-timeout)
                             "-H" (format "Authorization: Bearer %s" token)
                             "-H" (format "Cookie: %s" cookie-header)
                             "https://slack.com/api/auth.test"))))
    (when (and (string-match-p "\"ok\":true" output)
               (string-match "\"team_id\":\"\\([TE][A-Z0-9]+\\)\"" output))
      (cons (match-string 1 output)
            (and (string-match "\"url\":\"\\([^\"]*\\)\"" output)
                 (match-string 1 output))))))

;;; Sources

(defun slack-auth-extract--app-candidate-dirs (kind)
  "Return the candidate data directories of the client for KIND,
most common install first.  Chrome browsers are profile
directories (the profile subdirectory is appended later), the Slack
desktop app is used as-is."
  (pcase kind
    ('desktop (cond ((eq system-type 'darwin)
                     '("~/Library/Application Support/Slack"))
                    ((memq system-type '(gnu/linux gnu kfreebsd))
                     '("~/.config/Slack"
                       "~/snap/slack/current/.config/Slack"))))
    ('chrome (cond ((eq system-type 'darwin)
                    '("~/Library/Application Support/Google/Chrome"))
                   ((memq system-type '(gnu/linux gnu kfreebsd))
                    '("~/.config/google-chrome"
                      "~/.config/chromium"
                      "~/snap/chromium/common/chromium"))))))

(defun slack-auth-extract--app-dir (kind)
  "Return the first existing data directory of the client for KIND,
or nil when the platform is unsupported or nothing is installed."
  (let ((profile-dir (eq kind 'chrome)))
    (--find (file-directory-p it)
            (mapcar
             (lambda (dir)
               (let ((full (expand-file-name dir)))
                 (if profile-dir
                     (expand-file-name slack-auth-extract-chrome-profile full)
                   full)))
             (slack-auth-extract--app-candidate-dirs kind)))))

(defun slack-auth-extract--sort-cookies (cookies)
  "Return the (NAME . VALUE) pairs of COOKIES in a stable order:
the d cookie first (registered cookie strings hand the first
segment to `slack-team-d-cookie'), then the websocket-relevant
companions."
  (let ((order '("d" "dbd" "d-s" "lc")))
    (--sort (< (-elem-index (car it) order)
               (-elem-index (car other) order))
           (--filter (member (car it) order) cookies))))

(defun slack-auth-extract--from-store (kind)
  "Extract and validate credentials from the client store for KIND.
Returns a plist (:source :token :enterprise-token :cookie) or nil.
Note: the :cookie starts with the d cookie withot prefix to fit the requirement of the team.
(it is a bit of a hack because d-s, lc, dbd and so on where added later when Slack restricted authentication cookies.)"
  (-when-let* ((dir (slack-auth-extract--app-dir kind))
               (password (slack-auth-extract--store-password kind))
               (cookies (slack-auth-extract--read-cookies dir password))
               (d (cdr (assoc "d" cookies))))
    (let* ((cookies (slack-auth-extract--sort-cookies cookies))
           (header (string-join
                    (--map (if (string= "d" (car it))
                               d
                             (format "%s=%s" (car it) (cdr it)))
                           cookies)
                    "; "))
           (tokens (slack-auth-extract--scan-tokens
                    (expand-file-name "Local Storage/leveldb" dir)))
           (workspace nil)
           (org nil))
      (dolist (token tokens)
        (unless (and workspace org)
          ;; HEADER starts with the bare d value (that is the form
          ;; `slack-team' expects), but auth.test still wants a
          ;; well-formed Cookie header, so put the d= prefix back.
          (-when-let (verdict (slack-auth-extract--validate
                               token (concat "d=" header)))
            (let ((team-id (car verdict)))
              (cond
               ((string-prefix-p "T" team-id) (setq workspace token))
               ((string-prefix-p "E" team-id) (setq org token)))))))
      (when workspace
        (list :source (if (eq kind 'desktop) "Slack desktop app" "Chrome")
              :token workspace
              :enterprise-token org
              :cookie header)))))

(defun slack-auth-extract-from-desktop ()
  "Extract credentials from the Slack desktop app store.
See `slack-auth-extract-credentials' for the returned shape."
  (slack-auth-extract--from-store 'desktop))

(defun slack-auth-extract-from-chrome ()
  "Extract credentials from the Chrome store.
See `slack-auth-extract-credentials' for the returned shape."
  (slack-auth-extract--from-store 'chrome))

(defun slack-auth-extract-credentials ()
  "Extract Slack credentials from the local clients.
Tries the Slack desktop app first (its d cookie is not DBSC-bound
and does not rotate), then Chrome (whose DBSC-bound session needs
the d and dbd cookies and only bridges until Chrome's next dbd
rotation).  Returns a plist (:source :token :enterprise-token
:cookie) where :cookie is a registered cookie string for
`slack-team', or nil when no source yields a validated workspace
token."
  (or (ignore-errors (slack-auth-extract-from-desktop))
      (ignore-errors (slack-auth-extract-from-chrome))))

(provide 'slack-auth-extract)
;;; slack-auth-extract.el ends here
