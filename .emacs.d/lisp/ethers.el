;;; ethers.el --- Ethereum tools -*- lexical-binding: nil; -*-

;; Copyright (C) 2022 by Jared Flatow

;; Emacs Lisp Archive Entry
;; Filename: ethers.el
;; Author: Jared Flatow <jared@convex.io>
;; Version: 1.0
;; Keywords: extensions, ethereum, tools

;;; Commentary:

;; This file helps interacting with EVM-like chains.
;; You can:
;;  - load etherscan metadata into buffers

;; e.g.
;; (etherscan-abi "0x3a275655586a049fe860be867d10cdae2ffc0f33")
;; (etherscan-source "0x3a275655586a049fe860be867d10cdae2ffc0f33")
;; (etherscan-source "0xBB9bc244D798123fDe783fCc1C72d3Bb8C189413")

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'url-http)
(require 'tar-mode)

(defcustom etherscan-key nil
  "Etherscan-like API key."
  :type 'string
  :group 'ethers)

(cl-defun eth-read-address ()
  "Read an Ethereum address interactively"
  (read-string (format "0x address (%s): " (word-at-point)) nil nil (word-at-point)))

(cl-defun etherscan-get-key (network)
  (if (string= network "base") basescan-key ;; XXX
    etherscan-key))

(cl-defun etherscan-api (network)
  (if (string= network "base") "https://api.basescan.org/api" ;; XXX
    (let ((subdomain (if (string= network "mainnet") "api" (format "api-%s" network))))
      (format "https://%s.etherscan.io/api" subdomain))))

(cl-defun etherscan-www (network path)
  (let ((subdomain (if (string= network "mainnet") "www" (format "%s" network))))
    (format "https://%s.etherscan.io/%s" subdomain path)))

(cl-defun etherscan-goto-address (address &key network)
  "Browse the address in block explorer"
  (interactive (list (eth-read-address)))
  (let* ((address (or address (word-at-point)))
         (network (or network "mainnet")))
    (browse-url (etherscan-www network (format "address/%s" address)))))

(cl-defun etherscan-abi (address &key api-key domain network)
  "Load the contract ABI for an address into a buffer."
  (interactive (list (eth-read-address)))
  (let* ((network (or network "mainnet"))
         (domain (or domain (etherscan-domain network)))
         (api-key (or api-key (etherscan-get-key network)))
         (url (format "%s?module=contract&action=getabi&address=%s&apikey=%s"
                      (etherscan-api network) address api-key))
        (abi-buffer-name (format "*%s/%s.abi*" network address)))
    (url-retrieve url 'etherscan-abi--decode-response (list abi-buffer-name))))

(cl-defun etherscan-abi--decode-response (status abi-buffer-name)
  "Decode the HTTP response buffer into a buffer with the ABI."
  (goto-char url-http-end-of-headers)
  (let-alist (json-read)
    (kill-buffer)
    (with-current-buffer (get-buffer-create abi-buffer-name)
      (erase-buffer)
      (insert .result)
      (ignore-errors (json-pretty-print-buffer))
      (display-buffer (current-buffer)))))

(cl-defun etherscan-source (address &key api-key network)
  "Load the contract source at an address into a buffer."
  (interactive (list (eth-read-address)))
  (let* ((network (or network "mainnet"))
         (api-key (or api-key (etherscan-get-key network)))
         (url (format "%s?module=contract&action=getsourcecode&address=%s&apikey=%s"
                      (etherscan-api network) address api-key))
         (tar-buffer-name (format "*%s/%s.tar*" network address)))
    (url-retrieve url 'etherscan-source--decode-response (list tar-buffer-name))))

(cl-defun etherscan-source--decode-response (status tar-buffer-name)
  "Decode the HTTP response buffer into a buffer with the contract source."
  (goto-char url-http-end-of-headers)
  (let-alist (json-read)
    (ignore-errors
      (kill-buffer)
      (kill-buffer tar-buffer-name))

    (with-current-buffer (get-buffer-create tar-buffer-name)
      (let ((tar-buffer (current-buffer)))
        (tar-mode)

        (etherscan-source--write-json tar-buffer "raw-metadata.json" .result)

        (let-alist (elt .result 0)
          (if (string-prefix-p "{{" .SourceCode)
              (etherscan-source--unpack-source tar-buffer (substring .SourceCode 1 -1))
            (etherscan-source--write-text tar-buffer "raw-source.sol" .SourceCode)))

        (display-buffer (get-buffer tar-buffer-name))))))

(cl-defun etherscan-source--unpack-source (tar-buffer source-json)
  (let* ((json-object-type 'hash-table)
         (.json (json-read-from-string source-json))
         (.language (gethash "language" .json))
         (.sources (gethash "sources" .json)))
    (if (string-equal .language  "Solidity")
        (maphash
         (lambda (path value)
           (etherscan-source--write-text tar-buffer path (gethash "content" value)))
         .sources)
    (error "Unrecognized language: %s" .language))))

(cl-defun etherscan-source--write-json (tar-buffer name json)
  (etherscan-source--tar-entry
   tar-buffer
   name
   (lambda ()
     (insert (json-encode json))
     (ignore-errors (json-pretty-print-buffer)))))

(cl-defun etherscan-source--write-text (tar-buffer name text)
  (etherscan-source--tar-entry
   tar-buffer
   name
   (lambda ()
     (insert (replace-regexp-in-string "\r" "" text))
     (delete-trailing-whitespace))))

(cl-defun etherscan-source--tar-entry (tar-buffer name fun)
  (with-current-buffer tar-buffer
    (read-only-mode 0)
    (tar-new-entry name)
    (forward-line -1)
    (tar-extract)
    (erase-buffer)
    (funcall fun)
    (save-buffer)
    (kill-buffer)))

(provide 'ethers)

;;; ethers.el ends here
