;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.port
  "The tier's ports. Protocols only, no requires, so load order cannot break.

   ONE. Every verb that needs the syntax tree of a JavaScript or TypeScript
   file asks an `IAstSource`, and the node helper behind it is the only
   implementation. There is no second port for the oracle: JavaScript has no
   canonical formatter, so the ORACLE IS THE PARSER, and the parser is this
   same host.")

(defprotocol IAstSource
  "JavaScript / TypeScript SOURCE TEXT -> the TypeScript compiler API's tree
   as data."
  (available?
    [host]
    "True iff this host can answer right now. Never throws.")
  (ast-of
    [host source]
    [host source opts]
    "Source -> one file as data: `{:declarations [...] :diagnostics [...]
     :language \"js\"|\"ts\"}`, or a map carrying `:error`. `opts` may carry
     `:lang` or `:script-kind`, and `:path`, the file the source belongs to,
     from which the script kind is derived. A parse failure is a VALUE, not an
     exception.")
  (index-of
    [host root]
    "Every js/ts source under `root` -> `{:files [{:file rel :language :ok
     :declarations}] :errors [...]}`, or a map carrying `:error`. One process
     for the whole root, so indexing a module does not pay a start-up per
     file.")
  (refs-of
    [host root file name pos]
    "Every reference site of the declaration named at `pos` (`{:line :col}`,
     1-based) of `file` under `root` -> `{:name :sites [...] :errors [...]}`,
     or a map carrying an `:error`. Sites are the compiler's, so a name in a
     string or a comment is never one."))
