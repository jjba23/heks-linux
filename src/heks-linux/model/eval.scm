;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The eval: a question in, a verdict out, and a number beside it.
;;
;; "The local model is good" is an opinion until something counts it.  This
;; module runs the cases in @file{eval-cases.scm} against the endpoint and
;; reports per-case pass or fail, a total, the tokens per second llama.cpp
;; reported and the peak memory the runner reached - so a prompt, a corpus or a
;; weight change is a before and after table rather than a claim.
;;
;; A case is scored on the words its answer has to carry, as words and phrases
;; rather than substrings: `no' matches an answer that says "no" and not one
;; that says "know".  A case whose premise is a file in the tree checks it before
;; it is scored; a premise that moved is reported stale, which is a fact about
;; the tree and not a wrong answer.
;;
;; The peak memory is the runner's @code{VmHWM}, read from @file{/proc}, so it
;; is the memory the endpoint reached whoever started it; a machine with no
;; runner process answers @code{#f} and the report says it was not measured.

;;; Code:

(define-module (heks-linux model eval)
  #:declarative? #t
  #:use-module (heks-linux model corpus)
  #:use-module (heks-linux model retrieval)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (eval-case
            eval-case?
            eval-case-id
            eval-case-kind
            eval-case-question
            eval-case-expect
            eval-case-check
            eval-answer-mentions?
            eval-answer-passes?
            eval-score-case
            eval-peak-ram-kb
            eval-run
            eval-report-lines))

;; --- A case ---

(define-record-type <eval-case>
  (%eval-case id kind question expect check)
  eval-case?
  (id eval-case-id)
  (kind eval-case-kind)
  (question eval-case-question)
  (expect eval-case-expect)
  (check eval-case-check))

(define* (eval-case id #:key kind question expect (check #f))
  "Declare one eval case.

@var{id} is a symbol naming the case in a report, @var{kind} is @code{factual},
@code{convention} or @code{general}, @var{question} is what the endpoint is
asked, and @var{expect} is the list of clauses the answer must carry.  Each
clause is a list of alternatives, any one of which passes it; a bare string is
a clause with one alternative.  @var{check}, when given, is a thunk answering
whether the case's premise still holds in the tree - a stale premise is
reported, never scored as a wrong answer.

@example
(eval-case 'arithmetic #:kind 'general
           #:question \"What is 17 times 3?\" #:expect '((\"51\")))
@end example"
  (unless (and (symbol? id) (string? question) (list? expect)
            (pair? expect)
            (every (lambda (clause)
                     (if (string? clause)
                       #t
                       (and (pair? clause)
                         (every string? clause))))
                   expect))
    (error "eval-case: a case needs an id, a question and what its answer says:" id))
  (unless (memq kind '(factual convention general))
    (error "eval-case: a kind is factual, convention or general:" kind))
  (%eval-case id kind question expect (or check (lambda () #t))))

;; --- Scoring an answer ---

(define (eval-prefix? needle tokens)
  "Return @code{#t} when @var{needle} is a leading run of @var{tokens}."
  (cond
    [(null? needle) #t]
    [(null? tokens) #f]
    [(string=? (car needle) (car tokens))
     (eval-prefix? (cdr needle) (cdr tokens))]
    [else #f]))

(define (eval-answer-mentions? answer fragment)
  "Return @code{#t} when @var{answer} says @var{fragment} as a word or a phrase.

Words are compared as tokens, so @code{no} does not match @code{know}; a phrase
matches when its tokens appear in order, whatever whitespace or markup came
between them."
  (let ((needle (retrieval-tokenize fragment))
        (tokens (retrieval-tokenize answer)))
    (and (pair? needle)
      (let loop ((rest tokens))
        (cond
          [(null? rest) #f]
          [(eval-prefix? needle rest) #t]
          [else (loop (cdr rest))])))))

(define (eval-clause-satisfied? answer clause)
  "Return @code{#t} when @var{answer} carries one of @var{clause}'s alternatives."
  (let ((alternatives (if (string? clause) (list clause) clause)))
    (any (lambda (fragment) (eval-answer-mentions? answer fragment))
         alternatives)))

(define (eval-answer-passes? case answer)
  "Return @code{#t} when @var{answer} carries every clause @var{case} asks for."
  (every (lambda (clause) (eval-clause-satisfied? answer clause))
         (eval-case-expect case)))

(define (eval-score-case case answer)
  "Return @var{case} scored against @var{answer}, as an alist.

The alist is @code{((case . ID) (kind . KIND) (passed . BOOL) (reason . TEXT))};
a stale premise is the case's failure and says so, rather than blaming the
answer for a tree that changed."
  (let ((id (eval-case-id case))
        (kind (eval-case-kind case)))
    (cond
      [(not ((eval-case-check case)))
       (list (cons 'case id) (cons 'kind kind)
             (cons 'passed #f)
             (cons 'reason "the case's premise is stale: the tree changed"))]
      [(not (eval-answer-passes? case answer))
       (list (cons 'case id) (cons 'kind kind)
             (cons 'passed #f)
             (cons 'reason "the answer lacks what the case asks for"))]
      [else
        (list (cons 'case id) (cons 'kind kind)
              (cons 'passed #t)
              (cons 'reason "ok"))])))

;; --- Measuring the runner ---

(define (eval-read-file path)
  "Return the text of @var{path}, or @code{#f} when it cannot be read."
  (catch #t
         (lambda () (call-with-input-file path get-string-all))
         (lambda _ #f)))

(define (eval-status-field pid field)
  "Return @var{field} of @file{/proc/PID/status} as a number, or @code{#f}."
  (catch #t
         (lambda ()
           (call-with-input-file (format #f "/proc/~a/status" pid)
                                 (lambda (port)
                                   (let loop ((line (get-line port)))
                                     (cond
                                       [(eof-object? line) #f]
                                       [(string-prefix? (string-append field ":") line)
                                        (let ((parts (string-tokenize
                                                      (substring line
                                                                 (1+ (string-length field))))))
                                          (and (pair? parts) (string->number (car parts))))]
                                       [else (loop (get-line port))])))))
         (lambda _ #f)))

(define (eval-peak-ram-kb)
  "Return the peak RSS in kB a running @command{llama-server} reached, or @code{#f}.

The peak is the runner's own @code{VmHWM} from @file{/proc}: the highest
resident memory the process ever held, which is what a tier costs while it
answers.  No runner process answers @code{#f}, and the report says it was not
measured rather than printing a zero."
  (let* ((entries (catch #t
                         (lambda ()
                           (scandir "/proc"
                                    (lambda (name)
                                      (and (string->number name) #t))))
                         (lambda _ '())))
         (peaks (filter-map
                 (lambda (name)
                   (let* ((pid (string->number name))
                          (comm (eval-read-file (format #f "/proc/~a/comm" pid))))
                     (and comm
                       (string=? (string-trim-both comm) "llama-server")
                       (eval-status-field pid "VmHWM"))))
                 entries)))
    (and (pair? peaks) (apply max peaks))))

;; --- The run ---

(define* (eval-run cases #:key socket port (model "heks-local") send)
  "Run @var{cases} against the endpoint and return the report as an alist.

@var{model} is the name the report prints for what was measured; the endpoint
is still asked for its @code{heks-local} alias.  @var{send}, when given, answers
one question with the completion alist @code{((answer . TEXT) (predicted-n . N)
(predicted-ms . MS))}; the default is the conversation @command{heks-model ask}
has, over the corpus on disk.  An error from the endpoint - no corpus, no
answer - is returned as @code{((error . TEXT))} rather than scored.

@example
(eval-run (eval-cases) #:socket (model-socket-path) #:model \"qwen2.5-coder-7b\")
@end example"
  (let* ((sections (corpus-sections))
         (ask (or send
                (lambda (question)
                  (if sections
                    (retrieval-complete question sections
                                        #:socket socket #:port port)
                    (list (cons 'error
                                "no corpus yet - run: heks-model index")))))))
    (let loop ((remaining cases) (rows '()) (tokens 0) (milliseconds 0))
      (if (null? remaining)
        (let* ((passed (length (filter (lambda (row)
                                         (assoc-ref row 'passed))
                                       rows)))
               (failed (- (length cases) passed)))
          (list (cons 'model model)
                (cons 'cases (length cases))
                (cons 'passed passed)
                (cons 'failed failed)
                (cons 'predicted-n tokens)
                (cons 'predicted-ms milliseconds)
                (cons 'tokens-per-second
                      (and (> milliseconds 0)
                        (/ (* tokens 1000.0) milliseconds)))
                (cons 'peak-ram-kb (eval-peak-ram-kb))
                (cons 'rows (reverse rows))))
        (let* ((case (car remaining))
               (completion (if ((eval-case-check case))
                             (ask (eval-case-question case))
                             (list (cons 'answer "")))))
          (if (assoc-ref completion 'error)
            (list (cons 'error (assoc-ref completion 'error)))
            (let* ((answer (or (assoc-ref completion 'answer) ""))
                   (scored (append (eval-score-case case answer)
                                   (list (cons 'answer answer)))))
              (loop (cdr remaining)
                    (cons scored rows)
                    (+ tokens (or (assoc-ref completion 'predicted-n) 0))
                    (+ milliseconds
                       (or (assoc-ref completion 'predicted-ms) 0))))))))))

(define (eval-format-rate result)
  "Return the tokens per second of @var{result} as text."
  (let ((rate (assoc-ref result 'tokens-per-second)))
    (if rate (format #f "~,1f" rate) "not measured")))

(define (eval-format-ram result)
  "Return the peak RAM of @var{result} as text."
  (let ((kb (assoc-ref result 'peak-ram-kb)))
    (if kb
      (format #f "~,2f GB" (/ kb 1048576.0))
      "not measured")))

(define* (eval-report-lines result #:key (per-case? #f))
  "Return @var{result} as the lines @command{heks-model eval} prints.

With @var{per-case?} each case is a line of its own - @code{PASS} or
@code{FAIL}, its kind, its name and the reason - above the totals; without it
only the totals, the tokens per second and the peak RAM are printed."
  (append
   (if per-case?
     (append
      (map (lambda (row)
             (format #f "~a ~a ~a - ~a"
                     (if (assoc-ref row 'passed) "PASS" "FAIL")
                     (assoc-ref row 'kind)
                     (assoc-ref row 'case)
                     (assoc-ref row 'reason)))
           (assoc-ref result 'rows))
      (list ""))
     '())
   (list (format #f "model     ~a" (assoc-ref result 'model))
         (format #f "cases     ~a" (assoc-ref result 'cases))
         (format #f "passed    ~a" (assoc-ref result 'passed))
         (format #f "failed    ~a" (assoc-ref result 'failed))
         (format #f "tokens/s  ~a" (eval-format-rate result))
         (format #f "peak RAM  ~a" (eval-format-ram result)))))

;;; eval.scm ends here
