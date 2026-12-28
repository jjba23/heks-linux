;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The gear that makes any base model answer about this tree: the corpus
;; sections a question's words reach, and the system prompt that frames the
;; answer.
;;
;; Retrieval is lexical.  A question's words are looked for in the sections the
;; corpus holds - a heading, a docstring, a signature - and the best few are
;; pasted into the context.  There is no embedding model to pin, no second
;; model to keep in step and no vector store to keep; a word index over a few
;; thousand sections is the honest first answer, and an embedding model arrives
;; as its own issue if the eval shows lexical search is what fails.
;;
;; The prompt carries what no retrieval can: the tree's vocabulary (a *surface*
;; is a module that renders one file; the *collection* is the packages the tree
;; builds; @command{maak} is the runner), that an answer cites the file or the
;; docstring it came from, that a guess about this tree is worse than "I don't
;; know, and here is the file that would say", and that the assistant is a guest
;; in a Lisp machine - it does not propose @code{eval}, a shell string built
;; out of data, or a dependency where the standard library answers.  AGENTS.md
;; spells those rules out; the prompt points at them and does not restate them.
;;
;; The section budget and the number of retrieved sections are settings of the
;; machine - @code{heks-linux-model-sections} and
;; @code{heks-linux-model-context-bytes} in @file{local-settings.scm} - not
;; constants only the tree can change.  A section is either included whole or
;; left out: the context loses sections when it is over the cap and never cuts
;; one mid-sentence.

;;; Code:

(define-module (heks-linux model retrieval)
  #:declarative? #t
  #:use-module (heks-linux command)
  #:use-module (heks-linux model corpus)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (json)
  #:export (retrieval-stop-words
            retrieval-tokenize
            retrieval-tokens
            retrieval-section-text
            retrieval-score
            retrieval-rank
            retrieval-select
            retrieval-system-prompt
            retrieval-context
            retrieval-request
            retrieval-parse-response
            retrieval-parse-completion
            retrieval-complete
            retrieval-ask
            retrieval-mcp-tool
            retrieval-mcp-request
            retrieval-mcp))

;; --- Words ---

;; The words a question shares with every section: an English stop list, small
;; on purpose.  A tree's own vocabulary is never in it.
(define retrieval-stop-words
  '("a" "about" "all" "also" "an" "and" "any" "are" "as" "at" "be" "been"
    "being" "but" "by" "can" "could" "did" "do" "does" "each" "every" "for"
    "from" "had" "has" "have" "having" "he" "her" "here" "his" "how" "i" "if"
    "in" "into" "is" "it" "its" "just" "me" "more" "most" "my" "no" "not" "of"
    "on" "only" "or" "other" "our" "over" "own" "same" "she" "should" "so"
    "some" "such" "than" "that" "the" "their" "them" "then" "there" "these"
    "they" "this" "those" "to" "too" "under" "us" "very" "was" "we" "were"
    "what" "when" "where" "which" "who" "whom" "why" "will" "with" "would"
    "you" "your"))

(define (retrieval-tokenize text)
  "Return the words of @var{text}, lower case, in order.

A word is a run of letters, digits and dashes: identifiers such as
@code{command -v} and @code{heks-linux-model-sections} stay one token each."
  (let loop ((characters (string->list (string-downcase text)))
             (current '())
             (tokens '()))
    (define (flush tokens)
      (if (null? current)
        tokens
        (cons (list->string (reverse current)) tokens)))
    (cond
      [(null? characters) (reverse (flush tokens))]
      [(or (char-alphabetic? (car characters))
         (char-numeric? (car characters))
         (char=? (car characters) #\-))
       (loop (cdr characters) (cons (car characters) current) tokens)]
      [else (loop (cdr characters) '() (flush tokens))])))

(define (retrieval-tokens text)
  "Return the question words of @var{text}, with the stop words dropped."
  (filter (lambda (token)
            (and (>= (string-length token) 2)
              (not (member token retrieval-stop-words))))
          (retrieval-tokenize text)))

;; --- Ranking ---

(define (retrieval-count-in token text)
  "Return how many times @var{token} occurs in @var{text}, up to three.

Three is the cap because a paragraph that says the word twenty times is not
twenty times the answer, and counting every occurrence of a common word in a
megabyte of elisp was what made ranking a corpus take minutes."
  (let ((width (string-length token)))
    (let loop ((start 0) (count 0))
      (if (>= count 3)
        count
        (let ((at (string-contains text token start)))
          (if at
            (loop (+ at width) (+ count 1))
            count))))))

(define (retrieval-section-text section)
  "Return @var{section} as the text one block of the context holds.

The same shape the corpus file writes - a header naming the source, then the
text - so the byte budget is measured on exactly what reaches the context."
  (format #f "==== ~a ====\n~a\n" (car section) (cdr section)))

(define (retrieval-mentions? token source body)
  "Return @code{#t} when @var{token} is in @var{source} or @var{body}."
  (or (string-contains source token)
    (and (string-contains body token) #t)))

(define (retrieval-weight-score weights source body)
  "Return the weighted score of @var{body} and @var{source} for @var{weights}.

@var{weights} is a list of @code{(TOKEN . WEIGHT)} pairs; a token in the source
counts twice what it counts in the body, and the body's occurrences are capped
at three by @code{retrieval-count-in}."
  (fold
   (lambda (entry total)
     (let ((token (car entry))
           (weight (cdr entry)))
       (+ total
          (if (string-contains source token) (* 2.0 weight) 0.0)
          (* (retrieval-count-in token body) weight))))
   0.0
   weights))

(define (retrieval-bigrams tokens)
  "Return the adjacent pairs of @var{tokens}, as one space-joined string each."
  (let loop ((rest tokens) (pairs '()))
    (if (or (null? rest) (null? (cdr rest)))
      (reverse pairs)
      (loop (cdr rest)
            (cons (string-append (car rest) " " (cadr rest)) pairs)))))

(define (retrieval-score tokens section)
  "Return how strongly @var{section} answers @var{tokens}, without rarity." ""
  (retrieval-weight-score
   (map (lambda (token) (cons token 1.0)) tokens)
   (string-downcase (car section))
   (string-downcase (cdr section))))

(define (retrieval-rank question sections)
  "Return the sections of @var{sections} ranked by @var{question}'s words.

Each question word is weighted by how rare it is across the corpus - a word
every section carries ranks nothing on its own - and a word in the section's
source (its heading or procedure name) counts twice a word in the body.  A
phrase the question asks for as two adjacent words gives its own bonus, which is
what makes the docstring that says \"startup line\" beat one that says both
words apart.  Only sections sharing a word with the question are returned; ties
break by the source's name so two runs read the same context."
  (let* ((tokens (delete-duplicates (retrieval-tokens question)))
         (prepared (map (lambda (section)
                          (list section
                                (string-downcase (car section))
                                (string-downcase (cdr section))))
                        sections))
         (total (max 1 (length prepared)))
         (weights
          (map (lambda (token)
                 (let ((df (max 1 (length (filter
                                           (lambda (entry)
                                             (retrieval-mentions? token
                                                                  (list-ref entry 1)
                                                                  (list-ref entry 2)))
                                           prepared)))))
                   (cons token (log (+ 1.0 (/ total df))))))
               tokens))
         (bigram-weights
          (map (lambda (bigram)
                 (let ((df (max 1 (length (filter
                                           (lambda (entry)
                                             (retrieval-mentions? bigram
                                                                  (list-ref entry 1)
                                                                  (list-ref entry 2)))
                                           prepared)))))
                   (cons bigram (log (+ 1.0 (/ total df))))))
               (retrieval-bigrams tokens)))
         (scored
          (filter-map
           (lambda (entry)
             (let* ((section (car entry))
                    (source (cadr entry))
                    (body (caddr entry))
                    (score
                     (+ (retrieval-weight-score weights source body)
                        (fold
                         (lambda (pair sum)
                           (let ((phrase (car pair))
                                 (weight (cdr pair)))
                             (+ sum
                                (if (retrieval-mentions? phrase source body)
                                  (* 3.0 weight)
                                  0.0))))
                         0.0
                         bigram-weights))))
               (and (> score 0.0) (list score section))))
           prepared)))
    (map cadr
         (sort scored
               (lambda (left right)
                 (if (= (car left) (car right))
                   (string<? (car (cadr left)) (car (cadr right)))
                   (> (car left) (car right))))))))

(define* (retrieval-select question sections
                           #:key
                           (max-sections (heks-linux-model-sections))
                           (budget-bytes (heks-linux-model-context-bytes)))
  "Return the ranked sections of @var{sections} that fit in the context.

At most @var{max-sections} sections are taken, and their serialized text - not
their bare words - is measured against @var{budget-bytes}.  A section that does
not fit is left out whole; the next, smaller section is tried in its place."
  (let loop ((ranked (retrieval-rank question sections))
             (chosen '())
             (used 0))
    (cond
      [(or (null? ranked) (>= (length chosen) max-sections))
       (reverse chosen)]
      [else
        (let* ((section (car ranked))
               (size (string-length (retrieval-section-text section))))
          (if (<= (+ used size) budget-bytes)
            (loop (cdr ranked) (cons section chosen) (+ used size))
            (loop (cdr ranked) chosen used)))])))

;; --- The prompt and the request ---

(define (retrieval-system-prompt)
  "Return the system prompt that frames every answer about this tree.

It carries the vocabulary no retrieval can define, the citation rule and the
guest rules AGENTS.md already states - pointing at the file rather than
restating its paragraphs."
  (string-append
   "You are the local model of heks-linux, running on this machine without a "
   "network, an account or a key.\n\n"
   "The tree's vocabulary: a *surface* is a module of this tree that renders "
   "one file; the *collection* is the packages this tree builds; `maak` is the "
   "runner that renders and installs them.\n\n"
   "When an answer is about this tree, cite the file or the docstring it came "
   "from - `docs/eca.org`, `src/heks-linux/session.scm`, "
   "`session-installed-command`. A guess about this tree is worse than the "
   "truth: if the context does not say, answer \"I don't know, and here is the "
   "file that would say\" and name that file.\n\n"
   "A question that is not about this tree gets a normal answer from your own "
   "knowledge; the refusal rule is for questions about this tree that the "
   "context does not answer, not for arithmetic or general programming.\n\n"
   "You are a guest in a Lisp machine. Do not propose `eval` on input, a shell "
   "command built out of data, or a new dependency where the standard library "
   "answers. AGENTS.md states these rules; follow it, do not restate it.\n"))

(define (retrieval-context sections)
  "Return @var{sections} as the text pasted into the prompt."
  (string-join (map retrieval-section-text sections) "\n"))

(define* (retrieval-request question sections #:key (model "heks-local"))
  "Return the JSON body of the chat request for @var{question}.

The corpus sections travel in the user message, under the system prompt, and
the model is the one alias the endpoint publishes - @code{heks-local}."
  (to-json
   (list (cons 'model model)
         (cons 'messages
               (list (list (cons 'role "system")
                           (cons 'content (retrieval-system-prompt)))
                     (list (cons 'role "user")
                           (cons 'content
                                 (format #f "Context from the corpus:\n~a~%Question: ~a"
                                         (retrieval-context sections)
                                         question)))))
         (cons 'temperature 0.2)
         (cons 'stream #f))))

(define (retrieval-first-of value)
  "Return the first element of @var{value}, a JSON array or list, or @code{#f}."
  (cond
    [(vector? value) (and (> (vector-length value) 0) (vector-ref value 0))]
    [(pair? value) (car value)]
    [else #f]))

(define (retrieval-number value)
  "Return @var{value} when it is a number, else @code{#f}."
  (and (number? value) value))

(define (retrieval-parse-completion text)
  "Return the answer and timings of the chat-completions response @var{text}.

The alist is @code{((answer . TEXT) (predicted-n . N) (predicted-ms . MS))}, or
@code{#f} when @var{text} is not a chat answer.  The timings are llama.cpp's own
@code{timings} object; a server that sends none answers with zeroes, so a report
says it could not measure rather than inventing a speed.

guile-json reads a JSON array as a vector and an object as an alist, which is
why the first choice is taken through @code{retrieval-first-of}."
  (catch #t
         (lambda ()
           (let* ((document (json-string->scm text))
                  (choices (and (pair? document)
                             (assoc-ref document "choices")))
                  (first (retrieval-first-of choices))
                  (message (and first (assoc-ref first "message")))
                  (content (and message (assoc-ref message "content")))
                  (timings (and (pair? document)
                             (assoc-ref document "timings")))
                  (predicted-n (and timings
                                 (assoc-ref timings "predicted_n")))
                  (predicted-ms (and timings
                                  (assoc-ref timings "predicted_ms"))))
             (and (string? content)
               (list (cons 'answer content)
                     (cons 'predicted-n (or (retrieval-number predicted-n) 0))
                     (cons 'predicted-ms (or (retrieval-number predicted-ms)
                                           0))))))
         (lambda _ #f)))

(define (retrieval-parse-response text)
  "Return the answer's text in @var{text}, a chat-completions response, or @code{#f}."
  (let ((completion (retrieval-parse-completion text)))
    (and completion (assoc-ref completion 'answer))))

(define (retrieval-endpoint port)
  "Return the chat URL for the endpoint on @var{port}, or the socket's URL."
  (if port
    (format #f "http://127.0.0.1:~a/v1/chat/completions" port)
    "http://localhost/v1/chat/completions"))

(define* (retrieval-complete question sections
                             #:key (socket #f) (port #f) (model "heks-local"))
  "Ask the endpoint @var{question} with @var{sections} as its context.

Returns the alist @code{((answer . TEXT) (sections . SOURCES) (bytes . N)
(predicted-n . N) (predicted-ms . MS))} when the endpoint answered, and
@code{((error . TEXT))} when it did not."
  (let* ((selected (retrieval-select question sections))
         (context (retrieval-context selected))
         (body (retrieval-request question selected #:model model))
         (argv (append (list "curl" "-fsS" "--max-time" "600")
                       (if (and socket (not port))
                         (list "--unix-socket" socket)
                         '())
                       (list "-H" "Content-Type: application/json"
                             "--data-binary" "@-" (retrieval-endpoint port))))
         (result (command-capture argv #:input body))
         (completion (and (zero? (car result))
                       (retrieval-parse-completion (cdr result)))))
    (cond
      [(not (zero? (car result)))
       (list (cons 'error
                   "the local endpoint did not answer - start it with: heks-model serve"))]
      [(not completion)
       (list (cons 'error
                   "the local endpoint answered something that is not a chat response"))]
      [else
        (append completion
                (list (cons 'sections (map car selected))
                      (cons 'bytes (string-length context))))])))

(define* (retrieval-ask question #:key (socket #f) (port #f))
  "Ask the local endpoint @var{question} over the corpus and return an alist.

Returns @code{((answer . TEXT) (sections . SOURCES) (bytes . N))} when the
endpoint answered, and @code{((error . TEXT))} when it did not: no corpus yet,
an endpoint that is not running, or a response that is not a chat answer.  The
sections are the sources that travelled in the context, in the order they were
pasted.

@example
(retrieval-ask \"what is a surface?\" #:socket (model-socket-path))
@end example"
  (let ((sections (corpus-sections)))
    (if sections
      (retrieval-complete question sections #:socket socket #:port port)
      (list (cons 'error "no corpus yet - run: heks-model index")))))

;; --- The MCP server: the same retrieval, as an ECA tool -----------------

(define (retrieval-mcp-tool)
  "Return the one tool this server publishes to an MCP client."
  (list (cons 'name "search_corpus")
        (cons 'description
              "Search the heks-linux corpus and return the sections that answer a query.")
        (cons 'inputSchema
              (list (cons 'type "object")
                    (cons 'properties
                          (list (cons 'query (list (cons 'type "string")))))
                    (cons 'required (list "query"))))))

(define (retrieval-mcp-answer query)
  "Return the corpus sections that answer @var{query}, as one block of text."
  (let ((sections (corpus-sections)))
    (if sections
      (let ((selected (retrieval-select query sections)))
        (if (null? selected)
          "No section of the corpus shares a word with that query."
          (retrieval-context selected)))
      "The corpus has not been built yet: run `heks-model index`.")))

(define (retrieval-mcp-result id result)
  "Return a JSON-RPC result response for @var{id}."
  (list (cons 'jsonrpc "2.0") (cons 'id id) (cons 'result result)))

(define (retrieval-mcp-error id code message)
  "Return a JSON-RPC error response for @var{id}."
  (list (cons 'jsonrpc "2.0")
        (cons 'id id)
        (cons 'error (list (cons 'code code) (cons 'message message)))))

(define (retrieval-mcp-request request)
  "Answer one JSON-RPC @var{request} as an MCP server, or @code{#f} for a notification.

It is a pure function of the request and the corpus on disk, so a case asks what
an MCP client would receive without starting a process."
  (let ((id (assoc-ref request "id"))
        (method (assoc-ref request "method"))
        (params (assoc-ref request "params")))
    (cond
      [(not (assoc "id" request)) #f]
      [(equal? method "initialize")
       (let ((capabilities
              (list (cons 'tools (list (cons 'listChanged #f)))))
             (server (list (cons 'name "heks-model")
                           (cons 'version "1"))))
         (retrieval-mcp-result id
                               (list (cons 'protocolVersion "2024-11-05")
                                     (cons 'capabilities capabilities)
                                     (cons 'serverInfo server))))]
      [(equal? method "ping")
       (retrieval-mcp-result id (list (cons 'ok #t)))]
      [(equal? method "tools/list")
       (retrieval-mcp-result id
                             (list (cons 'tools (list (retrieval-mcp-tool)))))]
      [(equal? method "tools/call")
       (let* ((name (and params (assoc-ref params "name")))
              (arguments (and params (assoc-ref params "arguments")))
              (query (and arguments (assoc-ref arguments "query"))))
         (if (and (string? name) (string=? name "search_corpus") (string? query))
           (let ((text (retrieval-mcp-answer query)))
             (retrieval-mcp-result id
                                   (list (cons 'content
                                               (list (list (cons 'type "text")
                                                           (cons 'text text)))))))
           (retrieval-mcp-error id -32602 "unknown tool or missing query")))]
      [else (retrieval-mcp-error id -32601 "method not found")])))

(define (retrieval-mcp)
  "Speak the MCP stdio protocol: one JSON-RPC object per line in, one out.

`heks-model mcp` is what ECA's `mcpServers` entry starts, so the chat and the
command-line ask read the same corpus and rank it the same way."
  (let loop ()
    (let ((line (get-line (current-input-port))))
      (unless (eof-object? line)
        (unless (string-null? (string-trim-both line))
          (let* ((request (catch #t
                                 (lambda () (json-string->scm line))
                                 (lambda _ #f)))
                 (response (and (pair? request)
                             (retrieval-mcp-request request))))
            (when response
              (display (to-json response))
              (newline)
              (force-output))))
        (loop)))))

;;; retrieval.scm ends here
