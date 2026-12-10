;;; portfolio.el --- Helper funcs for portfolio allocations. -*- lexical-binding: t -*-

;;; Code:
(require 'cl-lib)

(defun leafp (x)
  (let ((er (cl-third x)))
    (or (numberp er)
        (null er))))

(defun tail (x)
  (cddr x))

(defun round-to (num prec)
  "NUM decimal number.
PREC deciaml precision to round to."
  (let ((divisor (expt 10 prec)))
    (/ (round (* num divisor)) (float divisor))))

(cl-defun build-lst (alloc total original-total)
  "Convert a portfolio of percentages to hard allocation numbers.
Also show percent against the original-total."
  (when (null alloc) ; base case
    (cl-return-from build-lst '()))

  (let* ((x (car alloc))
         (x-name (cl-first x))
         (x-percent (* 0.01 (cl-second x)))
         ;; if er is null, default to 0
         (x-er (or (cl-third x) 0)))

    (cond ((leafp x) ; it's a thing to buy
           ;; NOTE: `round-to' may cause a failure in `verify-allocs' later but keep for now.
           (let* ((hard-amt (round-to (* total x-percent) 4))
                  (hard-per (round-to (* (/ hard-amt original-total) 100) 4)))
             (append `((,x-name
                        ,hard-amt
                        ,hard-per
                        ,x-er))
                     (build-lst (cl-rest alloc) total original-total))))
          (t ; else it's a group category
           (append (build-lst (tail x) (* total x-percent) original-total)
                   (build-lst (cl-rest alloc) total original-total))))))


(defun build-report-list (portfolio total)
  "Build a report. Output as a lisp list."
  (let* ((allocs (build-lst portfolio total total))
         (sanity-check (verify-allocs allocs total))
         (weighted-er (weighted-er allocs))
         (er-fee (er-fee total weighted-er)))
    `(:allocs ,allocs
              :sanity-check ,sanity-check
              :weighted-er ,weighted-er
              :er-fee ,er-fee)))




(defvar indent "    ")

(cl-defun build-report-relative (alloc total original-total tabs)
  "Print the relative allocs in a buffer. Tab indented."
  (when (null alloc) ; base case
    (cl-return-from build-report-relative '()))

  (let* ((x (car alloc))
         (x-name (cl-first x))
         (percent-printable (cl-second x))
         (x-percent (* 0.01 (cl-second x)))
         ;; if er is null, default to 0
         (x-er (or (cl-third x) 0)))

    (cond ((leafp x) ; it's a thing to buy
           (let* ((hard-amt (* total x-percent))
                  (hard-per (* (/ hard-amt original-total) 100)))
             (insert (format "%s%.5g %s\n" tabs percent-printable x-name))
             (build-report-relative (cl-rest alloc) total original-total tabs)))
          (t ; else it's a group category
           (insert (format "%s%.5g %s\n" tabs percent-printable x-name))
           (build-report-relative (tail x) (* total x-percent) original-total (concat tabs indent))
           (build-report-relative (cl-rest alloc) total original-total tabs)))))

(cl-defun build-report (alloc total)
  "Build a report. Output in a buffer."
  (interactive)
  (let* ((buff (get-buffer-create "*alloc-report*"))
         (absolute-allocs (build-lst alloc total total))
         (er-weighted (weighted-er absolute-allocs))
         (er-fee (* total (* er-weighted 0.01))))

    (with-current-buffer buff
      (erase-buffer)
      (insert "~~~~ Categorized allocations ~~~~\n")
      ;; print the relative allocs. tab indented
      (build-report-relative alloc total total "")

      (insert "\n\n~~~~ Absolute allocations ~~~~\n")
      ;; print the absolute-allocs
      (insert "     %\t\t$\t\tER\n") ; col header
      (cl-loop for x in absolute-allocs
               do
               (let ((ticker (symbol-name (cl-first x)))
                     (amt (cl-second x))
                     (percent (cl-third x))
                     ;; if er is null, default to 0
                     (er (or (cl-fourth x) 0)))
                 (insert (format "%s %.4g\t%.13g\t%.4g\n" ticker percent amt er))))

      ;; print total portfolio weighted ER and fee
      (insert "\n\n~~~~ Total portfolio weighted ER ~~~~\n")
      (insert (format "ER: %.4g\n" er-weighted))
      (insert (format "Fee/yr on $%.13g: $%.13g\n" total er-fee)))
    ;; show report buffer
    (switch-to-buffer-other-window buff)
    (text-mode)
    (num3-mode)))

;; test report
(when nil
  (let ((total 1000))
    (build-report '((bond 10 (vbil 100 0.07))
                    (stock 90
                           (usa 80
                                (schk 90 0.03)
                                (avuv 10 0.25))
                           (intl 20
                                 (devel 95
                                        (schf 80 0.03)
                                        (avdv 20 0.33))
                                 (emerging 5
                                           (vexc 100 0.07)))))
                  total)))


(defun verify-allocs (allocs total)
  "Check if portfolio allocs are wrong.
Maybe due to the portfolio input allocs being wrong.
Or floating point arithmetic error.
In the case of floating point error sum should be very close to total.
sum-percents should be 100."
  (let* ((sum (cl-loop for x in allocs
                       sum (cl-second x)))
         (diff (- total sum))
         (sum-percents (cl-loop for x in allocs
                                sum (cl-third x))))
    `(:correct? ,(cond ((and (= total sum)
                             (= sum-percents 100))
                        "yes")
                       ((and (< (abs diff) 0.7)
                             (< (abs (- 100 sum-percents)) 0.01))
                        "Off a slight amt due to floating point arithmetic.")
                       (t "NO!"))
      :total ,total
             :sum ,sum
             :diff ,diff
             :sum-percents ,sum-percents)))


(defun balance (des-alloc cur-alloc)
  "DES-ALLOC is the output of `build-lst'
CUR-ALLOC is list of (sym amt) pairs; you must manully populate the currrent amounts."
  (let ((to-buy '())
        (total (apply #'+ (mapcar #'cl-second cur-alloc))))
    (cl-loop for x in des-alloc do
             (let* ((sym (car x))
                    (amt-tar (cl-second x))
                    (per-tar (cl-third x))
                    (curr-obj (assoc sym cur-alloc))
                    (amt-curr (cl-second curr-obj))
                    (per-curr (* (/ (* 1.0 amt-curr) total)
                                 100) ;x100 to make it like the other percents in des-alloc
                              ))
               (push `(,sym
                       ,(- amt-tar amt-curr) ; to-buy amount. positive is buy. neg is sell.
                       ;; percent off relative. 1.0 is on target. 1+ overweight. 1- underweight
                       ;; TODO: confirm correctness with testing.
                       ,(if (not (= amt-tar 0))
                            (/ amt-curr (* 1.0 amt-tar)) ; force decimal
                          ;; else avoid divide by 0.
                          (/ amt-curr 0.1) ; divide by small amount instead of 0.
                          ;; else avoid divide by 0.
                          ;; Since amt-tar is 0 we can tranlate per-curr to the 1.0-style weight directly
                          ;; actually this is not quite right, as percent relative to toal is not the same as percent relative to target.
                          ;; (+ 1 (/ per-curr 100))
                          )
                       ,per-curr ; percent current. informational purposes.
                       )
                     to-buy)))
    (reverse to-buy)))

(defun sum-of-squares (balance-output)
  "Sqaure the diffs then sum."
  (apply #'+
         (mapcar (lambda (x)
                   (let ((diff (cl-second x)))
                     (* diff diff)))
                 balance-output)))


;; from https://www.reddit.com/r/portfolios/comments/1pu3uwo/how_do_you_optimally_rebalance_a_portfolio_when/
;; 1. The V = Σ cvᵢ is your current total portfolio value. The T = V + extra_cash is the total after adding new money.

;; 2. For each asset i:

;;     current value: cvᵢ

;;     target weight: wᵢ

;;     desired value after deposit: desiredᵢ = wᵢ × T

;; 3. If you can only buy (no selling):

;;     neededᵢ = max(0, desiredᵢ − cvᵢ) (overweight assets get 0)

;; 4. If Σ neededᵢ ≤ extra_cash, you can rebalance perfectly. If Σ neededᵢ > extra_cash, scale the buys:

;;     buyᵢ = neededᵢ × (extra_cash / Σ neededᵢ) This gives the closest possible allocation with the cash you have.

;; 5. Extra insight: the minimum cash needed to perfectly rebalance without selling is max(cvᵢ / wᵢ) − V. Below that amount, perfect buy-only rebalancing is mathematically impossible.

(cl-defun buy-or-sell (des-alloc cur-alloc amt)
  "Calculate how much of each ticker to buy sell.
Postive AMT means buy. Negative AMT means sell.
Spreads AMT among tickers to bring them closer to target allocs.

Used in a simlar way to the `balance' fn above. But within the context of AMT, not a
full rebalance.

Taxable account friendly. Avoids suggesting full rebalance to target allocs. The realloc
is contained within the AMT value. Does not sell at all if AMT is positive.
If AMT negative the sells will be exactly AMT, not more."

  ;; 1. calculate a full rebalance via `balance'.
  (let* ((bal (balance des-alloc cur-alloc))
         (sellp (< amt 0))
         (buyp (> amt 0))
         (sum-overweight (apply #'+
                                (mapcar (lambda (b)
                                          (let ((amt (cl-second b)))
                                            (if (< amt 0) ;negative (ie to sell overweight)
                                                (* -1 amt) ; flip to positive
                                              0)))
                                        bal)))
         ;; always the same absolute val as sum-overweight. making separate var to clarify intent in calcs
         (sum-underweight sum-overweight)
         (sell-contained-p (and sellp (<= (* -1 amt) sum-overweight)))
         (buy-contained-p (and buyp (<= amt sum-underweight)))
         (sell-lst '())
         (buy-lst '()))
    ;; GUARD; can't buy/sell 0
    (when (= amt 0)
      (let ((msg "Abort: can't buy/sell 0"))
        (message msg)
        (cl-return-from buy-or-sell msg)))

    ;; 2. sort bal by relative overweightness. most overweight fund will be first.
    ;; ie first in line for selling
    (setq bal (cl-sort bal (lambda (a b)
                             (let ((a-val (nth 2 a))
                                   (b-val (nth 2 b)))
                               (> a-val b-val)))))
    (cond
     ;; 3-a. if sell amt (negative) is contained within sum-overweight. sell only from overweight funds
     (sell-contained-p
      (cl-loop for b in bal
               do
               (let ((tick (cl-first b))
                     (sell-amt (cl-second b)))
                 (when (< sell-amt 0) ; sells only (negative)
                   ;; fund-sell-amt = (* withdrawl-amt (/ fund-Overweight
                   ;;                                     sum-overweight) )
                   (push `(,tick ,(round-to (* (* -1 amt) (/ (* -1 sell-amt) sum-overweight))
                                            2))
                         sell-lst)))))
     ;; 3-b. sel amt (negative) overflows the combined overweight amounts of all funds.
     (sellp
      ;; TODO: implement
      )
     ;; 3-c. buy amt (positive) is contained withint sum-underweight. buy only the underweight funds.
     (buy-contained-p
      (cl-loop for b in bal
               do
               (let ((tick (cl-first b))
                     (buy-amt (cl-second b)))
                 (when (> buy-amt 0) ; buys only (postive)
                   ;; fund-buy-amt = (* deposit-amt (/ fund-underweight
                   ;;                                  sum-underweight) )
                   (push `(,tick ,(round-to (* amt (/ buy-amt sum-underweight))
                                            2))
                         buy-lst)))))
     ;; 3-d. buy amt (positive) overflows the combined underweight amounts of all funds.
     (buyp
      ;; TODO: implement
      ))
    ;; 4. output
    `(:full-rebalance ,bal
           :sum-overweight ,sum-overweight
           :sum-underweight ,sum-underweight
           :sell-lst ,sell-lst
           :buy-lst ,buy-lst)))

(defun weighted-er (port)
  "Calculate the weighted expense ratio of the entire portfolio."
  (round-to (apply #'+
                   (mapcar (lambda (x)
                             (let ((tick (nth 0 x))
                                   ;; convert whole number percent to decimal percent. ie 1% -> 0.01
                                   (per (/ (nth 2 x) 100))
                                   (er (nth 3 x)))
                               (* per er)))
                           port))
            10))

(defun er-fee (total weighted-er)
  (round-to (* total (* weighted-er 0.01))
            2))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sample portfolio
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(let* ((portfolio '((bond 10  (schr 100 0.03))
                    (stock 90
                           (usa 70
                                ;; 95/5 schk/avuv roughly cap weight
                                (schk 85  0.03)
                                (avuv 15  0.25))
                           (intl 30
                                 ;; 75/25 reweight to 81/19 due to ex-C
                                 (devel 90
                                        ;; 90/10 roughly cap weight
                                        (schf 70  0.03)
                                        (avdv 30  0.33))
                                 (emerging 10
                                           (vexc 100  0.07))))))
       (total 1000.0)
       (allocs (build-lst portfolio total total))
       (sanity-check (verify-allocs allocs total))
       (er (weighted-er allocs)))
  `(:allocs ,allocs
            :sanity-check ,sanity-check
            :weighted-er ,er
            :er-fee ,(* total (* er 0.01)))
  ;; (build-report portfolio total)
  )



;;; sample balance
(balance '((baz 10000.0 10.0) ;target
           (foo 70000 70.0)
           (bar 20000 20.0))
         '((baz 2.80) ; current
           (foo 50000)
           (bar 100000)))

;;; sample weighted ER
(weighted-er '((foo 100 50.0 0)
               (bar 100 50.0 0.6)))


(provide 'portfolio)

;;; portfolio.el ends here
