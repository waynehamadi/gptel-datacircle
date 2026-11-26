;;; gptel-datacircle.el --- Datacircle tools for gptel: find the best GTM APIs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Datacircle

;; Author: Wayne Hamadi <wayne@datacircle.dev>
;; Maintainer: Wayne Hamadi <wayne@datacircle.dev>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (gptel "0.9.9.3"))
;; Keywords: comm, tools
;; URL: https://github.com/waynehamadi/gptel-datacircle

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Four gptel tools on Datacircle's open API, https://api.datacircle.dev/v1
;; (its spec: https://api.datacircle.dev/v1/openapi.json).  Datacircle
;; benchmarks the GTM APIs and puts the results on https://datacircle.dev.
;; The API needs no key and no account.
;;
;; - datacircle_list_apis: every API, with its slug, plans, providers and
;;   best plan (GET /apis).
;; - datacircle_best_plans: an API's plans, best first by score
;;   (GET /apis/{slug}/best).
;; - datacircle_search_plans: plans by provider or plan name, sorted by
;;   score, provider or price (GET /plans).
;; - datacircle_provider: the APIs a provider sells and its rank on each
;;   (GET /providers/{slug}).
;;
;; Loading this package adds the four tools to gptel's tools menu, in the
;; category "datacircle", and a preset named datacircle that adds them to a
;; request: type @datacircle in a prompt.  Each call runs in the background
;; through `url-retrieve', so Emacs never waits for the API.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'url-http)
(require 'gptel)

(declare-function json-parse-string "json.c")

(defgroup gptel-datacircle nil
  "Datacircle tools for gptel: find the best GTM APIs."
  :group 'gptel
  :prefix "gptel-datacircle-")

(defcustom gptel-datacircle-base-url "https://api.datacircle.dev/v1"
  "The address of Datacircle's API."
  :type 'string)

(defcustom gptel-datacircle-timeout 30
  "Seconds a call to the API may take."
  :type 'integer)

(defconst gptel-datacircle-version "0.1.0"
  "The version of gptel-datacircle.")

;;;; Calls to the API

(defun gptel-datacircle--query (query)
  "Return QUERY, an alist of names and values, as a URL's query.
A value that is nil or empty is left out."
  (let ((parts (delq nil (mapcar (lambda (pair)
                                   (let ((value (cdr pair)))
                                     (unless (or (null value) (equal value ""))
                                       (concat (car pair) "=" (url-hexify-string (format "%s" value))))))
                                 query))))
    (if parts (concat "?" (string-join parts "&")) "")))

(defun gptel-datacircle--json-read (text)
  "Read TEXT as JSON: objects as alists, arrays as vectors, null as nil."
  (if (json-available-p)
      (json-parse-string text :object-type 'alist :array-type 'array
                         :null-object nil :false-object :json-false)
    (let ((json-object-type 'alist) (json-array-type 'vector) (json-key-type 'symbol)
          (json-null nil) (json-false :json-false))
      (json-read-from-string text))))

(defun gptel-datacircle--network-error (status)
  "Return what failed in STATUS, the plist `url-retrieve' gives its callback."
  (let ((err (plist-get status :error)))
    (concat "datacircle: "
            (if err
                (string-trim (replace-regexp-in-string
                              "[ \t\n]+" " " (mapconcat (lambda (part) (format "%s" part)) (cdr err) " ")))
              "no answer"))))

(defun gptel-datacircle--answer (status)
  "Read the API's answer in the current buffer, given STATUS from `url-retrieve'.
Returns (ANSWER) for a 2xx, (nil . ERR) else, or (retry . SECONDS) for a 429."
  (let ((code (and (boundp 'url-http-response-status) url-http-response-status))
        (end (and (boundp 'url-http-end-of-headers) url-http-end-of-headers)))
    (if (not (and (integerp code) (> code 0) end))
        (cons nil (list :message (gptel-datacircle--network-error status)))
      (let* ((retry-after (save-excursion
                            (goto-char (point-min))
                            (and (re-search-forward "^Retry-After: *\\([0-9]+\\)" end t)
                                 (string-to-number (match-string 1)))))
             (body (decode-coding-string (buffer-substring-no-properties end (point-max)) 'utf-8))
             (answer (condition-case nil (gptel-datacircle--json-read body) (error 'unread))))
        (cond
         ((= code 429) (cons 'retry (if (and retry-after (<= 1 retry-after 60)) retry-after 60)))
         ((<= 400 code 499)
          (let ((message (and (consp answer) (alist-get 'error answer))))
            (cons nil (list :status code :message (if (stringp message) message (format "HTTP %d" code))))))
         ((or (>= code 300) (< code 200) (eq answer 'unread))
          (cons nil (list :message (format "datacircle: HTTP %d" code))))
         (t (list answer)))))))

(defun gptel-datacircle--get (path query done &optional retried)
  "Call PATH of the API with QUERY, an alist, and give DONE the answer.
DONE gets the API's JSON and nil, or nil and an error plist: its :status
is the API's 4xx and its :message the API's own words; a call that got
no answer (the network, a 5xx) has no :status.  A 429 is waited for once,
as its Retry-After says or a minute.  RETRIED is t on that second call."
  (let* ((url (concat (replace-regexp-in-string "/+\\'" "" gptel-datacircle-base-url)
                      path (gptel-datacircle--query query)))
         (finished nil)
         (timer nil)
         (buffer nil)
         (stop (lambda ()
                 (setq finished t)
                 (when timer (cancel-timer timer))))
         (finish (lambda (answer err)
                   (unless finished
                     (funcall stop)
                     (funcall done answer err)))))
    (setq timer
          (run-at-time gptel-datacircle-timeout nil
                       (lambda ()
                         (funcall finish nil (list :message (format "datacircle: no answer in %s seconds"
                                                                    gptel-datacircle-timeout)))
                         (when (buffer-live-p buffer)
                           (let ((process (get-buffer-process buffer)))
                             (when process
                               (set-process-sentinel process #'ignore)
                               (delete-process process)))
                           (kill-buffer buffer)))))
    (condition-case err
        (let ((url-request-method "GET")
              (url-request-extra-headers '(("Accept" . "application/json")))
              (url-user-agent (concat "gptel-datacircle/" gptel-datacircle-version)))
          (setq buffer
                (url-retrieve
                 url
                 (lambda (status)
                   (let ((response (current-buffer)))
                     (unwind-protect
                         (unless finished
                           (let ((read (gptel-datacircle--answer status)))
                             (if (and (eq (car read) 'retry) (not retried))
                                 (progn
                                   (funcall stop)
                                   (run-at-time (cdr read) nil #'gptel-datacircle--get path query done t))
                               (if (eq (car read) 'retry)
                                   (funcall finish nil (list :status 429 :message "datacircle: too many calls, wait a minute"))
                                 (funcall finish (car read) (cdr read))))))
                       (when (buffer-live-p response) (kill-buffer response)))))
                 nil t t)))
      (error (funcall finish nil (list :message (concat "datacircle: " (error-message-string err))))))
    buffer))

;;;; What each tool gives the LLM

(defconst gptel-datacircle--for-provider
  "A provider's plans: datacircle_search_plans with its name as query, like bright data, or datacircle_provider."
  "Where a provider's plans are, for a model that sent its name as an API's.")

(defconst gptel-datacircle--for-api
  "An API's best providers: datacircle_best_plans with the API's slug, like email-finder."
  "Where an API's best providers are, for a model that sent it as a provider.")

(defconst gptel-datacircle--plan-keys
  '(api rank provider plan score perThousand notFoundPerThousand billing pay currency
        units unit strengths latencyMs page pricingPage docs)
  "The keys that choose a plan.
A plan holds about 90 keys: the rest is on its page.")

(defun gptel-datacircle--brief (item keys)
  "Return the KEYS of ITEM, an alist, that are there and not null, in order."
  (let (kept)
    (dolist (key keys (nreverse kept))
      (let ((cell (assq key item)))
        (when (and cell (cdr cell)) (push cell kept))))))

(defun gptel-datacircle--objects (value)
  "Return the objects in VALUE when it is an array, else nil."
  (and (vectorp value) (seq-filter #'consp (append value nil))))

(defun gptel-datacircle--brief-plans (answer)
  "Return ANSWER with each of its plans cut to the keys that choose a plan."
  (setf (alist-get 'plans answer)
        (vconcat (mapcar (lambda (plan) (gptel-datacircle--brief plan gptel-datacircle--plan-keys))
                         (gptel-datacircle--objects (alist-get 'plans answer)))))
  answer)

(defun gptel-datacircle--text (value)
  "Return VALUE, an argument the model sent, as trimmed text.
The text is empty when the argument was left out or null."
  (cond ((memq value '(nil :null :json-false :false)) "")
        ((stringp value) (string-trim value))
        (t (string-trim (format "%s" value)))))

(defun gptel-datacircle--number (value)
  "Return the whole part of VALUE, a number the model sent or a string of one.
Return nil when VALUE is no number."
  (let ((n (cond ((numberp value) value)
                 ((and (stringp value) (string-match-p "\\`[ \t]*-?[0-9]+\\(?:\\.[0-9]*\\)?[ \t]*\\'" value))
                  (string-to-number value)))))
    (and n (not (and (floatp n) (isnan n))) (< (abs n) 1e15) (truncate n))))

(defun gptel-datacircle--bounded (value high)
  "Return VALUE as a limit from 1 to HIGH, or nil for the API's default."
  (let ((n (gptel-datacircle--number value)))
    (and n (>= n 1) (min n high))))

(defun gptel-datacircle-slugify (name)
  "Return NAME as a slug: lowercase letters and digits, the rest a hyphen.
That is the API's own rule for a slug."
  (string-trim (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase (gptel-datacircle--text name)))
               "-+" "-+"))

(defun gptel-datacircle--placeholder-p (value)
  "Return non-nil when VALUE is a placeholder copied from an example.
A placeholder is like <api-slug>."
  (string-match-p "[<>{}]" (gptel-datacircle--text value)))

(defun gptel-datacircle--words (value)
  "Return the words of VALUE in lowercase, a hyphen read as a space."
  (split-string (replace-regexp-in-string "-" " " (downcase (gptel-datacircle--text value))) "[ \t\n\r]+" t))

(defun gptel-datacircle--json (answer)
  "Return ANSWER, an alist, as JSON text for the LLM."
  (let ((json-encoding-pretty-print nil))
    (json-encode answer)))

(defun gptel-datacircle--error (message)
  "Return MESSAGE as the tool's error, JSON text for the LLM."
  (gptel-datacircle--json `((error . ,message))))

(defun gptel-datacircle-list-apis (callback &optional query limit)
  "Give CALLBACK the APIs that match the most words of QUERY.
A word matches when an API's name or slug has it.
Every API in the sheet's order when QUERY is empty, at most LIMIT of them
\(20 when nil)."
  (gptel-datacircle--get
   "/apis" nil
   (lambda (apis err)
     (if err
         (funcall callback (gptel-datacircle--error (plist-get err :message)))
       (let ((words (gptel-datacircle--words query)) (order 0) found)
         (dolist (api (gptel-datacircle--objects apis))
           (cl-incf order)
           (let* ((name (downcase (concat (gptel-datacircle--text (alist-get 'api api)) " "
                                          (replace-regexp-in-string "-" " " (gptel-datacircle--text (alist-get 'slug api))))))
                  (matched (cl-count-if (lambda (word) (string-search word name)) words)))
             (when (or (> matched 0) (null words))
               (push (list order matched api) found))))
         ;; The most words matched first, the sheet's order within each.
         (setq found (sort (nreverse found)
                           (lambda (a b) (if (/= (nth 1 a) (nth 1 b)) (> (nth 1 a) (nth 1 b)) (< (car a) (car b))))))
         (let ((answer `((total . ,(length found))
                         (apis . ,(vconcat (mapcar (lambda (entry)
                                                     (gptel-datacircle--brief
                                                      (nth 2 entry) '(api slug plans providers best bestPage sheetPage)))
                                                   (seq-take found (or (gptel-datacircle--bounded limit 200) 20))))))))
           (when (and words (or (null found) (< (nth 1 (car found)) (length words))))
             ;; A provider's name sent as an API's, like Bright Data, whose data matches many APIs: where its plans are.
             (setq answer (append answer `((note . ,(format "No API's name holds every word of %s. A provider's plans: datacircle_search_plans with its name as query, or datacircle_provider."
                                                            (gptel-datacircle--json (gptel-datacircle--text query))))))))
           (funcall callback (gptel-datacircle--json answer))))))))

(defun gptel-datacircle-best-plans (callback slug &optional limit)
  "Give CALLBACK the plans of the API whose slug is SLUG, best first.
At most LIMIT of them, 1 to 50 (10 when nil)."
  (let ((api (gptel-datacircle-slugify slug))
        (limit (gptel-datacircle--bounded limit 50)))
    (cl-labels ((best (slug then)
                  (gptel-datacircle--get (concat "/apis/" slug "/best") `(("limit" . ,limit))
                                         (lambda (answer err)
                                           (funcall then (and answer (gptel-datacircle--brief-plans answer)) err)))))
      (cond
       ((gptel-datacircle--placeholder-p slug)
        (funcall callback (gptel-datacircle--error
                           (concat (gptel-datacircle--json (gptel-datacircle--text slug))
                                   " is a placeholder. Give the API's own slug, like email-finder: datacircle_list_apis gives every slug."))))
       ((string-empty-p api)
        (funcall callback (gptel-datacircle--error
                           (concat "Give an API's slug, like email-finder: datacircle_list_apis gives every slug. "
                                   gptel-datacircle--for-provider))))
       (t
        (best api
              (lambda (answer err)
                (cond
                 (answer (funcall callback (gptel-datacircle--json answer)))
                 ((not (eql (plist-get err :status) 404))
                  (funcall callback (gptel-datacircle--error (plist-get err :message))))
                 (t
                  (let ((unknown (gptel-datacircle--error
                                  (concat (plist-get err :message) ". datacircle_list_apis gives every API's slug. "
                                          gptel-datacircle--for-provider)))
                        ;; The slug with "api" after it, like serp-api, as the sheet's address reads
                        ;; (/serp-api-pricing): the API's own.
                        (bare (replace-regexp-in-string "-api\\'" "" (replace-regexp-in-string "-api-pricing\\'" "" api))))
                    (if (or (equal bare api) (string-empty-p bare))
                        (funcall callback unknown)
                      (best bare
                            (lambda (again _err)
                              (funcall callback
                                       (if again
                                           (gptel-datacircle--json
                                            (append again `((note . ,(format "No API has the slug %s: these are %s's plans." api bare)))))
                                         unknown)))))))))))))))

(defun gptel-datacircle-search-plans (callback &optional api query sort limit offset)
  "Give CALLBACK the plans that match every word of QUERY.
A word matches when the plan's provider or plan name has it.
Only API's plans when API is given.  SORT is score, provider or price.
At most LIMIT plans (10 when nil), after OFFSET of them."
  (let* ((sort (gptel-datacircle--text sort))
         (offset (gptel-datacircle--number offset))
         (limit (gptel-datacircle--bounded limit 50))
         (api-text (gptel-datacircle--text api))
         (query-text (gptel-datacircle--text query))
         (notes nil))
    (cl-labels ((search (api query then)
                  (gptel-datacircle--get "/plans" `(("api" . ,api) ("query" . ,query)
                                                    ("sort" . ,(unless (string-empty-p sort) sort))
                                                    ("limit" . ,limit)
                                                    ("offset" . ,(and offset (> offset 0) offset)))
                                         then))
                (finish (answer)
                  (gptel-datacircle--brief-plans answer)
                  (when notes
                    (setq answer (append answer `((note . ,(string-join (reverse notes) " "))))))
                  (funcall callback (gptel-datacircle--json answer)))
                (found (api query answer)
                  (if (or (not (eql (alist-get 'total answer) 0)) (not (string-search "-" query)))
                      (finish answer)
                    ;; A slug sent as a name, like bright-data, which no name holds: its words, like bright data.
                    ;; A name with a hyphen, like A-Leads, is found as it is first.
                    (let ((words (string-join (gptel-datacircle--words query) " ")))
                      (search api words
                              (lambda (again _err)
                                (if (not again)
                                    (finish answer)
                                  (push (format "No provider's or plan's name holds %s: these are the plans whose name holds %s."
                                                (gptel-datacircle--json query) (gptel-datacircle--json words))
                                        notes)
                                  (finish again))))))))
      (search api-text query-text
              (lambda (answer err)
                (cond
                 (answer (found api-text query-text answer))
                 ((not (and (eql (plist-get err :status) 400)
                            (string-search "api must be" (plist-get err :message))
                            (string-empty-p query-text)))
                  (funcall callback (gptel-datacircle--error (plist-get err :message))))
                 (t
                  ;; A provider's name sent as the API: the plans whose provider or plan name holds it.
                  (search "" api-text
                          (lambda (again err2)
                            (if (not again)
                                (funcall callback (gptel-datacircle--error (plist-get err2 :message)))
                              (push (format "No API is named %s: these are the plans whose provider or plan name holds it."
                                            (gptel-datacircle--json api-text))
                                    notes)
                              (found "" api-text again)))))))))))

(defun gptel-datacircle--best-plan (plans)
  "Return the best of a provider's PLANS on an API.
That is the plan with the lowest rank, the first when none has a rank."
  (or (car (sort (seq-filter (lambda (plan) (numberp (alist-get 'rank plan))) (copy-sequence plans))
                 (lambda (a b) (< (alist-get 'rank a) (alist-get 'rank b)))))
      (car plans)))

(defun gptel-datacircle-provider (callback slug)
  "Give CALLBACK each API the provider SLUG sells, and its rank on each.
Its best rank comes first.  SLUG is the provider's slug, like bright-data,
or its name, like Bright Data."
  (let ((provider (gptel-datacircle-slugify slug)))
    (cond
     ((gptel-datacircle--placeholder-p slug)
      (funcall callback (gptel-datacircle--error
                         (concat (gptel-datacircle--json (gptel-datacircle--text slug))
                                 " is a placeholder. Give the provider's own slug or name, like bright-data or Bright Data."))))
     ((string-empty-p provider)
      (funcall callback (gptel-datacircle--error "Give a provider's slug or name, like bright-data or Bright Data")))
     (t
      (gptel-datacircle--get
       (concat "/providers/" provider) nil
       (lambda (answer err)
         (cond
          ;; An API's slug sent as a provider's, like email-finder: the API's words, and where an API's best providers are.
          ((eql (plist-get err :status) 404)
           (funcall callback (gptel-datacircle--error (concat (plist-get err :message) ". " gptel-datacircle--for-api))))
          (err (funcall callback (gptel-datacircle--error (plist-get err :message))))
          (t
           (let* ((order 0)
                  (apis (mapcar (lambda (entry)
                                  (let* ((plans (gptel-datacircle--objects (alist-get 'plans entry)))
                                         (best (gptel-datacircle--best-plan plans))
                                         (kept (append (gptel-datacircle--brief entry '(api slug rank bestPage))
                                                       `((plans . ,(length plans))))))
                                    (when best
                                      (setq kept (append kept `((best . ,(gptel-datacircle--brief best '(plan score perThousand page)))))))
                                    (cons (cl-incf order) kept)))
                                (gptel-datacircle--objects (alist-get 'apis answer))))
                  (rank (lambda (entry) (let ((rank (alist-get 'rank (cdr entry)))) (if (numberp rank) rank 1.0e+INF)))))
             ;; Its best rank first, the APIs where it has none last, in the API's order.
             (setq apis (sort apis (lambda (a b)
                                     (if (/= (funcall rank a) (funcall rank b))
                                         (< (funcall rank a) (funcall rank b))
                                       (< (car a) (car b))))))
             (setf (alist-get 'apis answer) (vconcat (mapcar #'cdr apis)))
             (setf (alist-get 'total answer) (length apis))
             (setf (alist-get 'ranked answer) (cl-count-if (lambda (entry) (numberp (alist-get 'rank (cdr entry)))) apis))
             (when (and apis (eql (alist-get 'ranked answer) 0))
               ;; ranked 0 read as a rank of 0: said in words.
               (setq answer (append answer `((note . ,(format "%s has no rank yet on any of the %d APIs it sells. A rank is a provider's place on an API, 1 the best."
                                                              (or (alist-get 'provider answer) provider) (length apis)))))))
             (funcall callback (gptel-datacircle--json answer)))))))))))

;;;; The tools

(defvar gptel-datacircle-tools
  (list
   (gptel-make-tool
    :name "datacircle_list_apis"
    :function #'gptel-datacircle-list-apis
    :async t
    :description "Lists the GTM APIs on Datacircle's sheet (https://datacircle.dev). GTM means go-to-market. GTM APIs are the APIs sales and marketing teams use. Gives each API's slug, how many plans and providers it has and its best plan. Call it first to find an API's slug."
    :args (list '(:name "query" :type string :optional t
                  :description "Words of the API's name or slug, like email or linkedin profile: the APIs that hold the most of them come first. Left out, the sheet's order")
                '(:name "limit" :type integer :optional t
                  :description "How many APIs to give, 1 to 200. 20 when left out: the sheet has about 150"))
    :category "datacircle")
   (gptel-make-tool
    :name "datacircle_best_plans"
    :function #'gptel-datacircle-best-plans
    :async t
    :description "Gives an API's plans best first by their score out of 100 on Datacircle's benchmark (https://datacircle.dev), each with its rank, provider, plan, $ per 1,000 calls and its page. perThousand is a plan's price of 1,000 items in dollars, pay the plan's whole price in its currency."
    :args (list '(:name "slug" :type string
                  :description "The API's slug, like email-finder or linkedin-profile, as datacircle_list_apis gives it")
                '(:name "limit" :type integer :optional t
                  :description "How many plans to give, 1 to 50. 10 when left out"))
    :category "datacircle")
   (gptel-make-tool
    :name "datacircle_search_plans"
    :function #'gptel-datacircle-search-plans
    :async t
    :description "Searches every plan on Datacircle's sheet (https://datacircle.dev), or one API's, by provider or plan name, sorted by score, provider or price. Gives how many were found and up to limit of them. perThousand is a plan's price of 1,000 items in dollars, pay the plan's whole price in its currency."
    :args (list '(:name "api" :type string :optional t
                  :description "Only this API's plans: its name or slug, like email-finder. A provider's name goes in query, never here. Left out, every API")
                '(:name "query" :type string :optional t
                  :description "Words that must all appear in the provider's or plan's name, like bright data. Left out, every plan")
                '(:name "sort" :type string :optional t :enum ["score" "provider" "price"]
                  :description "score (best first, the default), provider (A to Z) or price ($ per 1,000, lowest first)")
                '(:name "limit" :type integer :optional t
                  :description "How many plans to give, 1 to 50. 10 when left out")
                '(:name "offset" :type integer :optional t
                  :description "How many found plans to skip first. 0 when left out"))
    :category "datacircle")
   (gptel-make-tool
    :name "datacircle_provider"
    :function #'gptel-datacircle-provider
    :async t
    :description "Gives each API one provider sells and its rank on each on Datacircle's benchmark (https://datacircle.dev), with its best plan there, its best rank first. A rank is a provider's place on an API, 1 the best. total is how many APIs it sells, ranked on how many of them it has a rank. For an API's best providers, call datacircle_best_plans."
    :args (list '(:name "slug" :type string
                  :description "The provider's slug, like bright-data, or its name, like Bright Data: the name is made a slug"))
    :category "datacircle"))
  "The four Datacircle tools, as `gptel-tool' structs.
Loading this package adds them to gptel's tools menu, in the category
\"datacircle\".  To send them with every request:

  (setq gptel-tools (append gptel-tools gptel-datacircle-tools))")

(gptel-make-preset 'datacircle
  :description "Datacircle: find the best GTM APIs, their plans, scores and prices"
  :tools '(:append ("datacircle")))

(defun gptel-datacircle-call (name &rest args)
  "Run the tool NAME on ARGS, a plist like :slug \"email-finder\".
Return the text the LLM reads, JSON.  This waits for the API's answer,
as a script would, at most `gptel-datacircle-timeout' seconds and a
minute more after a 429."
  (let* ((tool (or (seq-find (lambda (tool) (equal (gptel-tool-name tool) name)) gptel-datacircle-tools)
                   (error "Datacircle: no tool named %s" name)))
         (result nil)
         (deadline (+ (float-time) gptel-datacircle-timeout 95)))
    (apply (gptel-tool-function tool)
           (lambda (text) (setq result text))
           (mapcar (lambda (arg) (plist-get args (intern (concat ":" (plist-get arg :name)))))
                   (gptel-tool-args tool)))
    (while (and (null result) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (or result (error "Datacircle: no answer in time"))))

(provide 'gptel-datacircle)
;;; gptel-datacircle.el ends here
