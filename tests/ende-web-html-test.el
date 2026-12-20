;;; ende-web-html-test.el --- HTML extraction tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Samarin
;;
;; Author: Peter Samarin <peter.samarin@gmail.com>
;; Maintainer: Peter Samarin <peter.samarin@gmail.com>
;; Keywords: lisp, tools
;; URL: https://github.com/oetr/ende-mode
;; SPDX-License-Identifier: AGPL-3.0-only

;; This file is part of Ende.

;; Ende is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, version 3 of the License.
;;
;; Ende is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with Ende.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Local fixtures for readable HTML text, block offsets and link IDs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ende-web-html)

(ert-deftest ende-test/web-html-extracts-body-past-large-head ()
  (skip-unless (libxml-available-p))
  (let ((page (ende-web-html-extract
               (concat "<head><style>" (make-string 120000 ?x) "</style>"
                       "<title>  Page &amp;\n title </title></head>"
                       "<body><nav><a href='/menu'>Menu</a></nav>"
                       "<header><h2>Caf&eacute;&nbsp;🙂</h2></header>"
                       "<p>A <b><i>bold</i></b> \n <img alt=''><em>word</em>!</p>"
                       "<script>noise</script><!-- hidden --><footer>noise</footer>"
                       "<div>tail"))))
    (should (equal (plist-get page :title) "Page & title"))
    (should (equal (plist-get page :text) "Café 🙂\nA bold word!\ntail"))
    (should (equal (plist-get page :blocks)
                   [(heading 0 6 2) (paragraph 7 19 nil) (paragraph 20 24 nil)]))
    (should (equal (plist-get page :links) []))))

(ert-deftest ende-test/web-html-rows-keep-their-own-table-header ()
  (skip-unless (libxml-available-p))
  (let ((page (ende-web-html-extract
               (concat "<table><tr><th>Key</th><th>Value</th></tr>"
                       "<tr><th>α</th><td><p>some</p><p>text</p></td></tr>"
                       "<tr><td>β</td><td>2</td></tr>"
                       "<tr><td></td><td>3</td></tr></table>"
                       "<table><tr><td>Other</td></tr></table>"))))
    (should (equal (plist-get page :text) "Key | Value\nα | some text\nβ | 2\n| 3\nOther"))
    (should (equal (plist-get page :blocks)
                   [(row 0 11 nil) (row 12 25 "Key | Value")
                    (row 26 31 "Key | Value") (row 32 35 "Key | Value")
                    (row 36 41 nil)]))))

(ert-deftest ende-test/web-html-links-keep-original-targets-and-visible-labels ()
  (skip-unless (libxml-available-p))
  (let ((page (ende-web-html-extract
               (concat "<base href='https://ignored.example/'>"
                       "<p>See <a href='../a?x=1&amp;y=2#p'>A &amp; <b>B</b></a>, "
                       "<a href='//cdn.example/c'><img alt='C'></a>.</p>"
                       "<a href='https://example.org/'><h3>More</h3></a>"
                       "<p><a href='#top'>local</a> <a href='JavaScript:void(0)'>script</a> "
                       "<a href='mailto:x'>email</a> <a href='data:,x'>data</a></p>"))))
    (should (equal (plist-get page :links)
                   [("A & B" "../a?x=1&y=2#p") ("C" "//cdn.example/c")
                    ("More" "https://example.org/")]))
    (should (equal (plist-get page :text) "See A & B[1], C[2].\nMore[3]\nlocal script email data"))
    (should (equal (plist-get page :blocks)
                   [(paragraph 0 19 nil) (heading 20 27 3) (paragraph 28 51 nil)]))))

(ert-deftest ende-test/web-html-code-preserves-indent-and-breaks ()
  (skip-unless (libxml-available-p))
  (let ((page (ende-web-html-extract
               (concat "<p>Begin</p><pre><code>  <span>x</span> &lt; 2\n"
                       "\tβ<br><br>  end\n</code></pre><p>After</p>"))))
    (should-not (plist-get page :title))
    (should (equal (plist-get page :text) "Begin\n  x < 2\n\tβ\n\n  end\nAfter"))
    (should (equal (plist-get page :blocks)
                   [(paragraph 0 5 nil) (code 6 24 nil) (paragraph 24 29 nil)]))))

(ert-deftest ende-test/web-html-returns-nil-for-raw-fallback ()
  (should-not (ende-web-html-extract "<title>Title alone</title><p>&nbsp;</p>"))
  (should-not (ende-web-html-extract "<table><tr><td></td><td></td></tr></table>"))
  (cl-letf (((symbol-function 'libxml-available-p) #'ignore))
    (should-not (ende-web-html-extract "<p>Body</p>")))
  (cl-letf (((symbol-function 'libxml-available-p) #'always)
            ((symbol-function 'libxml-parse-html-region)
             (lambda (&rest _) (error "No parse tree"))))
    (should-not (ende-web-html-extract "<p>Body</p>"))))

(provide 'ende-web-html-test)
;;; ende-web-html-test.el ends here
