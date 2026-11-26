;;; gptel-datacircle-live-test.el --- Each tool on the live API, as gptel runs it -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs each tool's function as gptel runs an async tool, with a callback
;; and the arguments of the LLM's call in the tool's order, on the live API
;; at https://api.datacircle.dev/v1.  More at https://datacircle.dev
;;
;;   emacs --batch -L . -L /path/to/gptel -l test/gptel-datacircle-live-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'json)
(require 'gptel-datacircle)

(defun gptel-datacircle-test--run (tool-name call)
  "Run TOOL-NAME as gptel runs it, on CALL, the arguments the LLM sent as a plist.
Return the tool's text read as JSON, or the text when it is no JSON."
  (let* ((tool (gptel-get-tool (list "datacircle" tool-name)))
         (text nil)
         (deadline (+ (float-time) 150)))
    (should (gptel-tool-async tool))
    (apply (gptel-tool-function tool)
           (lambda (result) (setq text result))
           (mapcar (lambda (arg) (plist-get call (intern (concat ":" (plist-get arg :name)))))
                   (gptel-tool-args tool)))
    (while (and (null text) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should (stringp text))
    (condition-case nil
        (let ((json-object-type 'alist) (json-array-type 'list) (json-key-type 'symbol))
          (json-read-from-string text))
      (error text))))

(ert-deftest gptel-datacircle-test-registered ()
  "The four tools are in gptel's registry and the preset adds them."
  (should (equal (sort (mapcar #'gptel-tool-name (gptel-get-tool "datacircle")) #'string<)
                 '("datacircle_best_plans" "datacircle_list_apis" "datacircle_provider" "datacircle_search_plans")))
  (should (gptel-get-preset 'datacircle)))

(ert-deftest gptel-datacircle-test-list-apis ()
  (let ((answer (gptel-datacircle-test--run "datacircle_list_apis" '(:query "email" :limit 5))))
    (should (> (alist-get 'total answer) 0))
    (should (<= (length (alist-get 'apis answer)) 5))
    (should (alist-get 'slug (car (alist-get 'apis answer))))))

(ert-deftest gptel-datacircle-test-best-plans ()
  (let ((answer (gptel-datacircle-test--run "datacircle_best_plans" '(:slug "email-finder" :limit 3))))
    (should (= (length (alist-get 'plans answer)) 3))
    (should (equal (alist-get 'rank (car (alist-get 'plans answer))) 1))))

(ert-deftest gptel-datacircle-test-best-plans-sheet-slug ()
  "A slug read off the sheet's address, like serp-api, gives the API's plans."
  (let ((answer (gptel-datacircle-test--run "datacircle_best_plans" '(:slug "serp-api" :limit "2"))))
    (should (= (length (alist-get 'plans answer)) 2))
    (should (stringp (alist-get 'note answer)))))

(ert-deftest gptel-datacircle-test-search-plans ()
  (let ((answer (gptel-datacircle-test--run "datacircle_search_plans"
                                            '(:query "bright data" :sort "price" :limit 3 :api nil))))
    (should (> (alist-get 'total answer) 0))
    (should (<= (length (alist-get 'plans answer)) 3))))

(ert-deftest gptel-datacircle-test-search-plans-accents ()
  "A plan's name with accents reads as the API wrote it."
  (let ((answer (gptel-datacircle-test--run "datacircle_search_plans" '(:query "até 999" :limit 1))))
    (should (> (alist-get 'total answer) 0))
    (should (string-search "até" (alist-get 'plan (car (alist-get 'plans answer)))))))

(ert-deftest gptel-datacircle-test-search-plans-provider-as-api ()
  "A provider's name sent as the API gives that provider's plans."
  (let ((answer (gptel-datacircle-test--run "datacircle_search_plans" '(:api "Bright Data" :limit 2))))
    (should (> (alist-get 'total answer) 0))
    (should (string-search "No API is named" (alist-get 'note answer)))))

(ert-deftest gptel-datacircle-test-provider ()
  (let ((answer (gptel-datacircle-test--run "datacircle_provider" '(:slug "Bright Data"))))
    (should (> (alist-get 'total answer) 0))
    (should (alist-get 'api (car (alist-get 'apis answer))))))

(ert-deftest gptel-datacircle-test-unknown-slug ()
  "An unknown slug is the tool's error, with the API's words and a hint."
  (let ((answer (gptel-datacircle-test--run "datacircle_best_plans" '(:slug "no-such-api"))))
    (should (string-search "no API has the slug" (alist-get 'error answer)))
    (should (string-search "datacircle_list_apis" (alist-get 'error answer)))))

(ert-deftest gptel-datacircle-test-placeholder ()
  (let ((answer (gptel-datacircle-test--run "datacircle_provider" '(:slug "<provider-slug>"))))
    (should (string-search "placeholder" (alist-get 'error answer)))))

(ert-deftest gptel-datacircle-test-network-error ()
  "A call that gets no answer gives the network's error."
  (let* ((gptel-datacircle-base-url "http://127.0.0.1:9")
         (answer (gptel-datacircle-test--run "datacircle_list_apis" nil)))
    (should (string-prefix-p "datacircle: " (alist-get 'error answer)))))

(ert-deftest gptel-datacircle-test-call ()
  "`gptel-datacircle-call' waits and gives the text the LLM reads."
  (let ((text (gptel-datacircle-call "datacircle_best_plans" :slug "email-finder" :limit 1)))
    (should (string-prefix-p "{" text))))

(provide 'gptel-datacircle-live-test)
;;; gptel-datacircle-live-test.el ends here
