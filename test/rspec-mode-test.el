;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'ert)
(require 'rspec-mode)

;;; Test regexp matches in compilation buffer
(defun rspec--test-compilation-match-p (example &optional type)
  "Check if string `example' with type `type' matches any of compilation regexps"
  (let* ((type (or type 'error))
         (types '((error . 2) (warning . 1) (info . 0)))
         (type-num (cdr (assq type types))))
    (cl-some (lambda (n) (and (string-match (nth 1 n) example) (= type-num (nth 5 n)))) rspec-compilation-error-regexp-alist-alist)))

(ert-deftest rspec--test-regexp-backtrace ()
  "matches backtrace"
  (should (rspec--test-compilation-match-p "    # ./app/controllers/posts_controller.rb:7:in `create'")))

(ert-deftest rspec--test-regexp-summary ()
  "matches rspec summary lines"
  (should (rspec--test-compilation-match-p "rspec ./spec/foo/bar_spec.rb:21 # description")))

(ert-deftest rspec--test-regexp-deprecation ()
  "does not match deprecation warnings"
  (should-not (rspec--test-compilation-match-p "/path/to/file.rb:112: warning: duplicated key at line 132 ignored: :foobar")))

(ert-deftest rspec--test-regexp-pending ()
  "matches pending specs as info"
  (let ((example "    # ./spec/controllers/pages_controller_spec.rb:65"))
    (should-not (rspec--test-compilation-match-p example 'error))
    (should-not (rspec--test-compilation-match-p example 'info))
    (should (rspec--test-compilation-match-p example 'warning))))

(ert-deftest rspec--test-screenshot ()
  "matches screenshot"
  (should (rspec--test-compilation-match-p "     [Screenshot Image]: ./capybara/some_file_123.png" 'info))
  (should (rspec--test-compilation-match-p "     [Screenshot]: ./capybara/some_file_123.png" 'info))
  (should (rspec--test-compilation-match-p "     Image Screenshot: ./capybara/some_file_123.png" 'info)))

(defmacro rspec--with-test-controller (&rest body)
  "Run BODY with a temporary controller and both spec paths."
  (declare (indent 0))
  `(let* ((default-directory (file-name-as-directory (make-temp-file "rspec-" t)))
          (source (expand-file-name "app/controllers/admin/users_controller.rb"))
          (controller-spec (expand-file-name "spec/controllers/admin/users_controller_spec.rb"))
          (request-spec (expand-file-name "spec/requests/admin/users_spec.rb"))
          (rspec-prefer-request-specs nil))
     (unwind-protect
         (progn
           (make-directory (file-name-directory controller-spec) t)
           (make-directory (file-name-directory request-spec) t)
           (make-directory (file-name-directory source) t)
           (write-region "" nil "Gemfile" nil 'silent)
           (write-region "" nil source nil 'silent)
           ,@body)
       (delete-directory default-directory t))))

(ert-deftest rspec-controller-to-existing-spec ()
  (dolist (kind '(controller request))
    (rspec--with-test-controller
      (let ((existing (if (eq kind 'controller) controller-spec request-spec)))
        (write-region "" nil existing nil 'silent)
        (dolist (rspec-prefer-request-specs '(nil t))
          (should (equal (rspec-spec-file-for source) existing)))))))

(ert-deftest rspec-spec-to-controller ()
  (rspec--with-test-controller
    (write-region "" nil controller-spec nil 'silent)
    (write-region "" nil request-spec nil 'silent)
    (should (equal (rspec-target-file-for controller-spec) source))
    (should (equal (rspec-target-file-for request-spec) source))))

(ert-deftest rspec-controller-without-existing-specs ()
  (rspec--with-test-controller
    (should (equal (rspec-spec-file-for source) controller-spec))
    (let ((rspec-prefer-request-specs t))
      (should (equal (rspec-spec-file-for source) request-spec)))))
