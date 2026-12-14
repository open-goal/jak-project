;; "project file" for text make tool.
;; it's very simple... a list of (action args...)
;; There are two actions:
;; - file-json (A path to a json file)
;;   - args: (language_id text_version group_name '(filename list))
;; - file (A path to a GOAL data file)
;;   - the same arguments are provided within the file itself

(text
  ;; these are the decompiler-generated files!
  (file "$DECOMP/assets/game_text.txt")
  (file "$DECOMP/assets/game_subs.txt")
  (file-json 0 jakx "common" '("game/assets/jakx/text/game_custom_text_en-US.json"))
  (file-json 11 jakx "common" '("game/assets/jakx/text/game_custom_text_en-GB.json"))
  )
