# Independent disproof at f11b6279709e6094b1c9cd2275339a5545a9006d

Static review of the pinned source, tests, README, build, workflow and all six Stage 1 artifacts. Dependency line numbers use baseline.json revisions. Cloud provisioning failed before shell setup. No local Emacs runs. Timings and baseline passes are Stage 1 observations.

L denotes leaf-convert.el and T denotes leaf-convert-test.el. Preserve all five commands and interactive behavior, both macros, leaf-convert-from-contents, all three options, all three public variables, feature and group in api-surface.before.txt. Macro and region paths converge at L450 and L779. No victim sleeps found or shortened.

## Audit decisions

10 survived, 1 disproved, 3 vetoed. Disproved rejects the proposed equivalence. Vetoed items have insufficient benefit to justify a change.

### 1. Nine missing diminish cases (survived)

T764-822,1300-1312

T767-820 has nine distinct rainbow-mode examples. T1300 reuses the exact definition symbol for two other modes. Cort L166-181 matches the definition name by eq and removes all previous matches, even when case bodies differ. Keep the later group name and give the earlier group a distinct name.

### 2. Missing custom* case (survived)

T1180-1197

At T1187 the three closing parentheses end the option, option list and leaf form. The test pair remains open. Cort L229-254,294-299 uses car and cadr for :equal, so T1190 is ignored as a third element. Move one close from T1197 to T1187. Together with #1 this predicts 167 + 9 + 1 = 177 cases on the baseline configuration.

### 3. Repeated assertions (vetoed)

T519,642-650,707-715,841

T518-523 matches T840-845 and T641-650 matches T706-715 after excluding group delimiters. The groups have distinct names and test real results from L229-232 and the use-package expansion path. Removing examples changes group coverage. No measured suite benefit warrants deleting them.

### 4. Test captions (vetoed)

T939-958,1050-1067,1201,1322

T1201 and T1322 name the wrong keywords, but T1199-1210 and T1314-1326 assert the correct ones. The binding captions distinguish related APIs. Comment edits alone have no coverage or conversion effect.

### 5. Unused file collection (survived)

L530-585

In leaf-convert--fill-info the sole consumer at L585 is commented out. L574 searches load-path only to push the result. Drop that search, the files local and both pushes. Keep L546-568 intact apart from the push at L549. That file supplies headers and the builtin path check for template insertion. Preserve the :file keyword itself.

### 6. No single interchangeable conversion path (disproved)

L147-163,288-302,360-374

L142-163 shares a loop but the package arm records conflicts that force raw config at L184-185. L293 and L302 target different override maps. L359-374 accepts multiple quoted or backquoted specs in one arm and a single backquoted apply in the other. The shared expressions give no evidence of incorrect output or a measured win. Reject consolidation.

### 7. Unreachable inner guarded autoload (survived)

L262-266,468-472

L468-472 handles both matching and mismatching symbols before L522, independent of toplevel. Direct recursive calls to the inner helper construct load-path, define-key, customize, require or delight forms. L475 permits only diminish or delight. Neither tests nor public entry points call the inner helper directly. Only L262-266 is redundant. Keep the helper, bare autoload at L260 and outer guard including mismatch fallback. Check T900-936.

### 8. Single-argument or (vetoed)

L483,491,513

Each wrapper is an identity, but the bindings feed real guard decisions and L495 passes the value on. There is no behavior fix or measured gain. Leave the bindings alone as a standalone change.

### 9. Misspelled preference default (survived)

L75,807

Leaf L202,238,257 recognizes :auth-setq-default. L785-791 validates that spelling but L75 lists :auth-setq-defualt, so L807-809 splices ((a . b)) into (a . b) for that key. Leaf accepts both shapes. This is a default formatting defect in the public contents API, not lost assignments. Correct only the factory default and respect saved user preferences.

### 10. Second require erases earlier forms (survived)

L376-383

For (setq x 1) (before) (require 'a) (require 'b), the first require moves both pending lists and clears their sources. The second sets both destinations to nil. L800 skips them. T886-898 covers one boundary only. Check an intervening call too. Preserve evaluation order across boundaries, using raw forms when one :init section cannot express it.

### 11. Computed chord misclassified (survived)

L386-391

The vector constructor returns a non-nil vector for every input. For (bind-chord dynamic 'undo) the original symbol becomes the key. Leaf-keywords L223-225,651-664,689-703 treats (dynamic . undo) as a map with an invalid atomic tail. Use vectorp in all three arms and keep computed forms in :config. Retain the literal string and vector cases at T1351-1369.

### 12. Guard captures independent siblings (survived)

L463-465,490-495

L813-816 wraps all inputs in progn. L465 grants the first form top-level status even with siblings. For (when a (foo)) (bar), L494 records a shared :when. Leaf L93 wraps the entire remaining body, suppressing bar when a is nil. T1211-1245 covers isolated guards. Keep those conversions and preserve local scope in multi-form input, including equal siblings.

### 13. Empty conjunction loses control flow (survived)

L482-489

At top level (and) is true. L487 runs zero iterations and L489 takes only (car body) for either operator. With (foo) (bar), when must run both in order and unless must run neither. T1224 tests a nonempty conjunction. Check zero and multiple body forms and retain the nested raw fallback.

### 14. Deduplication changes effects (survived)

L418-429,806

T1451 guards a repeated target within one form. L421 resets vars for each new form. After L802 restores order, L806 reduces separate x assignments 1,2,1 to 1,2. Leaf L195 emits them sequentially. Two (tick) calls also become one, and global-set-key A,B,A on one key loses the last A. Preserve effect order and multiplicity. Check the earlier binding-specific deduplication at L191-194 separately. Avoid changing set-like metadata globally.

## Supplementary leads outside the 14 findings

### 10wh.md (survived)

Only for the 10,000 distinct target source-load workload. Both benchmark substitutions match L422-426. The list does 49,995,000 comparisons. An eq table with true markers preserves memq identity and repeat rejection. Recomputing all ten logged ratios gives minimum 4.6758x, geometric mean 6.1276x and one-sided 95% lower bound 5.4522x under the stated assumptions. Fixed A then B ordering may bias timings. No inference for small forms or compiled CI. Preserve malformed and repeated form fallback at T1446-1458.

### ci-wins.md (vetoed)

test.yml runs six distinct versions with lint only on 31.1. Make reuses .cask. The projected 259 - 6 * 20 = 139 runner seconds requires a superseding PR run and simultaneous progress. An isolated run saves zero. No deterministic saving or workflow change.

No actions.lock update is needed.
