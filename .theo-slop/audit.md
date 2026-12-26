# Conversion and test audit

Stage 1 review of all 925 source lines (L) and 1626 test lines (T), the Makefile, Cask, pre-commit hook and workflow. Findings await independent verification. With T764 renamed and one closing parenthesis moved from T1197 to T1187 in an isolated copy, Cort registers and passes 177 cases versus 167 in the baseline. No tautological active assertions or fixed sleeps found.

L refers to leaf-convert.el and T to leaf-convert-test.el. See baseline.json for the Cort revision and timings.

## 1. Test coverage (T764-822,1300-1312)

Cort replaces nine rainbow-mode cases when the second leaf-convert/diminish group registers. Only jiggle-mode and abbrev-mode remain. Give the groups distinct names.

## 2. Test coverage (T1180-1197)

The custom-set-variables example is the third element of the first custom* pair. Cort consumes only its first two elements. The registry contains one custom* case. Make the second pair a sibling.

## 3. Duplicate tests (T519,642-650,707-715,841)

Three equal input and expectation pairs recur across groups. Two defvar cases recur in setq and the tex/auctex case occurs in both package installation and ensure. These assertions can fail.

## 4. Comments (T939-958,1050-1067,1201,1322)

Binding captions repeat the adjacent operation and keyword. The custom-face caption mentions custom* and a delight caption mentions diminish.

## 5. Dead work (L530-585)

The files accumulator has no reader outside a commented loop. The descriptor branch searches load-path solely for that list. The fallback lookup still supplies metadata.

## 6. Duplicate logic (L147-163,288-302,360-374)

Map branches repeat cell parsing, bind-key and leaf-key repeat key normalization, and both face paths repeat the splice guard. Preserve package conflicts and distinct override maps when testing consolidation.

## 7. Shadowed path (L262-266,468-472)

The outer dispatcher handles the guarded autoload before the inner matcher. Internal direct calls to the inner function do not generate this pattern. Check direct callers before pruning.

## 8. Redundant wrapper (L483,491,513)

Each toplevel* binding wraps toplevel in a single-operand or and passes the same value through.

## 9. Keyword typo (L75,807)

The list preference spells :auth-setq-default as :auth-setq-defualt. Contents ((auth-setq-default (a . b))) emit (a . b) without the extra list used by sibling options.

## 10. Conversion bug (L376-383)

(setq x 1) (before) (require 'a) (require 'b) emits only :require a b. Each require overwrites pre-setq and init even when no new entries exist.

## 11. Conversion bug (L386-391)

The vector constructor always returns a truthy vector. (bind-chord dynamic 'undo) becomes :chord ((dynamic . undo)) despite lacking a literal key. Check vectorp and preserve computed keys in config.

## 12. Conversion bug (L463-465,490-495)

(when a (foo)) (bar) emits :when a :config (foo) (bar). The independent bar call becomes conditional. Check scope before lifting a guard across siblings.

## 13. Conversion bug (L482-489)

With zero conditions the recursion takes only the first body form. Both (when (and) (foo) (bar)) and (unless (and) (foo) (bar)) emit :config (foo). The former should run both calls and the latter neither.

## 14. Conversion bug (L418-429,806)

(setq x 1) (setq x 2) (setq x 1) loses the final assignment. Deduplication across forms leaves x at 2. Repeated config calls and key rebindings also lose occurrences.
