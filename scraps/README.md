# Miscellaneous scraps

I’m not really ready to add these to the top-level directory. They also might
lack build system support and are untested for now.

Parsing:

- [**parse_sexpr.ml**](./parse_sexpr.ml):
  Recursive descent parser for S-expressions.
- [**parse_grammar.ml**](./parse_grammar.ml):
  Parser for a simple grammar specification language.
- [**parse_grammar_lexer.ml**](./parse_grammar_lexer.ml):
  A simple grammar specification language with support for custom lexers.
- [**parse_regex_derivatives.ml**](./parse_regex_derivatives.ml):
  Regular expression matching with derivatives.

Evaluation:

- [**eval_lc_cps.ml**](./eval_lc_cps.ml): A tree-walking interpreter for the
  lambda calculus, refactored into continuation-passing-style.
- [**eval_lc_cek.ml**](./eval_lc_cek.ml): A tree-walking interpreter for the
  lambda calculus, refactored into continuation-passing-style in the style of
  the CEK machine.
- [**eval_lc_except_cps.ml**](./eval_lc_except_cps.ml): An interpreter for the
  lambda calculus that supports the raising and handling of exceptions.
- [**eval_lc_prims_spine.ml**](./eval_lc_prims_spine.ml): A lambda calculus
  evaluator that supports the partial application of primitive operations.
- [**eval_lc_prims_hoas.ml**](./eval_lc_prims_hoas.ml): A lambda calculus
  evaluator that encodes primitive operations using higher order abstract syntax.
- [**eval_lc_prims_clos.ml**](./eval_lc_prims_clos.ml): A version of
  `eval_lc_prims_hoas` with defunctionalised closures.
- [**eval_lc_prims_clos_gadt.ml**](./eval_lc_prims_clos_gadt.ml): A version of
  `eval_lc_prims_clos` that uses GADTs to track the arity of primitives.
- [**eval_control_flow_cps.ml**](./eval_control_flow_cps.ml):
  An evaluator for imperative control flow (loop, break, continue) implemented
  using continuation passing style
- [**eval_extensible.ml**](./eval_extensible.ml): Extensible interpreters for
  lambda calculus and arithmetic expressions.
- [**eval_fofl.ml**](./eval_fofl.ml):
  Evaluation for a simple, first-order functional programming language with
  top-level items and mutual recursion.
- [**eval_imp.ml**](./eval_imp.ml):
  A simple imperative language.
- [**eval_stlc_gadt.ml**](./eval_stlc_gadt.ml):
  A well-typed lambda calculus evaluator using GADTs.
- [**eval_stlc_gadt_values_hoas.ml**](./eval_stlc_gadt_values_hoas.ml):
  A well-typed lambda calculus evaluator, with a separate value datatype.
- [**eval_stlc_gadt_values_closures.ml**](./eval_stlc_gadt_values_closures.ml):
  A well-typed lambda calculus evaluator, with a separate value datatype, this
  time using defunctionalised closures in the semantic domain.
- [**eval_stlc_gadt_globals.ml**](./eval_stlc_gadt_globals.ml):
  A well-typed lambda calculus evaluator, extended with some global definitions.
- [**eval_stlc_gadt_prims.ml**](./eval_stlc_gadt_prims.ml):
  A well-typed lambda calculus evaluator, extended with some primitive operations.
- [**eval_stlc_gadt_index_repr.ml**](./eval_stlc_gadt_index_repr.ml):
  A well-typed lambda calculus evaluator with an optimised representation of de
  Bruijn indices
- [**eval_cbpv_gadt.ml**](./eval_cbpv_gadt.ml):
  A well-typed evaluator for a lambda calculus in the style of call-by-push-value.

Type checking:

- [**check_stlc_bidir.rs**](./check_stlc_bidir.rs):
  Bidirectional type checker for a simple functional language
- [**check_stlc_inference_rules.ml**](./check_stlc_inference_rules.ml):
  A demonstration of translating inference rules for the STLC into a type
  inference algorithm.
- [**check_stlc_inference_rules_bidir.ml**](./check_stlc_inference_rules_bidir.ml):
  A demonstration of translating bidirectional inference rules for the STLC into
  a type inference algorithm.
- [**check_stlc_union_find.ml**](./check_stlc_union_find.ml):
  Type inference for a simply typed lambda calculus using a union-find data structure.
- [**check_poly_algorithm_j.ml**](./check_poly_algorithm_j.ml):
  Type inference for a polymorphic polymorphic functional language using
  in-place, imperative unification (i.e. Algorithm J). Levels are used to
  improve the performance of generalisation.
- [**check_dependent.ml**](./check_dependent.ml):
  A cleaned up version of [check_dependent_coquand_1996_nbe.ml](./check_dependent_coquand_1996_nbe.ml)
  that further departs from the original paper.
- [**check_dependent_coquand_1996.ml**](./check_dependent_coquand_1996.ml):
  Implementation of “An algorithm for type-checking dependent types” by Thierry Coquand.
- [**check_dependent_coquand_1996_nbe.ml**](./check_dependent_coquand_1996_nbe.ml):
  Altered version of [check_dependent_coquand_1996.ml](./check_dependent_coquand_1996.ml)
  that brings it more in line with NbE-style approaches.
- [**check_dependent.pl**](./check_dependent.pl):
  A small dependent type system, implemented in SWI-Prolog using normalisation-by-evaluation.
- [**check_plain_data.ml**](./check_plain_data.ml):
  A simple implementation of type inference for JSON-style objects.
- [**check_linear_lc.ml**](./check_linear_lc.ml):
  A linear lambda calculus that ensures each binding is used exactly once.
- [**check_graded_lc.ml**](./check_graded_lc.ml):
  A graded lambda calculus with coeffects for tracking variable usage, information flow, etc.
- [**check_arith.lean**](./check_arith.lean):
  Verified type system implementations for arithmetic expressions.

Elaboration:

- [**elab_stlc_bidir.rs**](./elab_stlc_bidir.rs):
  Bidirectional elaborator for a simple functional language
  (compare with [check_stlc_bidir.rs](./check_stlc_bidir.rs)).
- [**elab_stlc_bidir.ml**](./elab_stlc_bidir.ml):
  Bidirectional elaboration for a simply typed lambda calculus.
- [**elab_stlc_bidir_effects.ml**](./elab_stlc_bidir_effects.ml):
  An elaborator that uses effects to keep a record of local bindings.
- [**elab_stlc_gadt.ml**](./elab_stlc_gadt.ml):
  An elaborator from an untyped surface language into a well-typed core language.
- [**elab_stlc_gadt_bidir.ml**](./elab_stlc_gadt_bidir.ml):
  An elaborator from an untyped surface language into a well-typed core language,
  allowing more type annotations to be omitted in the surface language.
- [**elab_poly_generics.ml**](./elab_poly_generics.ml):
  Elaboration for a polymorphic functional language with explicit type
  parameters (similar to languages like Rust, Typescript, C#, and Java).
- [**elab_poly_generics_lettype.ml**](./elab_poly_generics_lettype.ml):
  A polymorphic functional language with local type definitions, that uses
  normalisation-by-evaluation in types.
- [**elab_poly_generics_lettype_params.ml**](./elab_poly_generics_lettype_params.ml):
  A polymorphic functional language with parameterised local type definitions.
- [**elab_poly_generics_letrec.ml**](./elab_poly_generics_letrec.ml):
  Elaboration for a polymorphic functional language with explicit type
  parameters and general recursion.
- [**elab_poly_algorithm_j.ml**](./elab_poly_algorithm_j.ml):
  Elaboration for a polymorphic polymorphic functional language using
  in-place, imperative unification (i.e. Algorithm J). Levels are used to
  improve the performance of generalisation.

Compilation:

- [**compile-arith-rust**](./compile-arith-rust/):
  Arithmetic expression evaluators and compilers in Rust.
- [**compile-arith-verified**](./compile-arith-verified/):
  A formally verified arithmetic expression compiler and decompiler in Lean 4.
- [**compile_arith_stack_listreps.ml**](./compile_arith_stack_listreps.ml):
  Compile arithmetic expressions to stack machine instructions using various
  list representations.
- [**compile_lc_anf_fresh.ml**](compile_lc_anf_fresh.ml):
  Compiling de Bruijn indexed lambda terms to freshly named lambda terms in A-normal form.
- [**compile_lc_anf_nameless_hoas.ml**](compile_lc_anf_nameless_hoas.ml):
  Compiling de Bruijn indexed lambda terms to de Bruijn indexed lambda terms in A-normal form.
- [**compile_lc_anf_nameless_levels.ml**](compile_lc_anf_nameless_levels.ml):
  Compiling de Bruijn indexed lambda terms to de Bruijn indexed lambda terms in
  A-normal form, using de Bruijn levels to generate fresh variables.
- [**compile_lc_closure_conv_fresh.ml**](compile_lc_closure_conv_fresh.ml):
  Closure conversion with fresh variable generation.
- [**compile_lc_closure_conv_fresh_pretty.ml**](compile_lc_closure_conv_fresh_pretty.ml):
  Closure conversion with fresh variable generation and support for pretty
  printing, where name hints are stored on binders in the AST.
- [**compile_lc_closure_conv_fresh_pretty2.ml**](compile_lc_closure_conv_fresh_pretty2.ml):
  Closure conversion with fresh variable generation and support for pretty
  printing, where name hints are stored inside the fresh variables.
- [**compile_lc_nested_actions.ml**](compile_lc_nested_actions.ml):
  Translating “!-notation”/“nested actions” to monadic bind operations.
- [**compile_lc_secd.ml**](compile_lc_secd.ml):
  Compiling untyped lambda expressions to Landin’s SECD Machine.
- [**compile_fofl_anf.ml**](./compile_fofl_anf.ml):
  Compiling a first-order functional programming language to A-normal form.
- [**compile_fofl_wasm.ml**](./compile_fofl_wasm.ml):
  Compiling a first-order functional programming language to Web Assembly.

Languages and embedded DSLs:

- [**lang_miniadapton**](lang_miniadapton.ml):
  An implementation of miniAdapton in OCaml.
- [**lang_triple_store.ml**](./lang_triple_store.ml):
  Example of inferring facts from a triple store.
- [**lang_unsure_calculator**](./lang_unsure_calculator.ml):
  Probabilistic calculator based on Filip Hracek’s _Unsure Calculator_.

Miscellaneous:

- [**misc-llvm-ir**](./misc-llvm-ir):
  Experiments with LLVM IR
- [**misc_adt_properties.ml**](./misc_adt_properties.ml):
  Some examples of abstract data types with their associated properties.
- [**misc_algebraic_graphs.ml**](./misc_algebraic_graphs.ml):
  Graph library based on a small set of construction primitives.
- [**misc_ast_folds.ml**](./misc_ast_folds.ml):
  Folding over an AST using recursion schemes.
- [**misc_ast_submodules.ml**](./misc_ast_submodules.ml):
  A pattern for nesting mutually recursive datatypes in submodules without
  duplicating the datatype definitions.
- [**misc_ast_subst_monad.ml**](./misc_ast_subst_monad.ml):
  Variable Substitution as a monad.
- [**misc_circular_traversals.ml**](./misc_circular_traversals.ml):
  Using laziness to patch up a data structure after-the-fact in a single
  traversal, without using mutable references.
- [**misc_clowns_and_jokers.ml**](./misc_clowns_and_jokers.ml):
  Generalised derivatives of data structures and tail-recursive transformations.
- [**misc_effects_build_system.ml**](./misc_effects_build_system.ml):
  Memoized build system using OCaml 5’s algebraic effects and handlers.
- [**misc_effects_come_from.ml**](./misc_effects_come_from.ml):
  COMEFROM in OCaml, implemented with algebraic effects and handlers.
- [**misc_effects.ml**](./misc_effects.ml):
  Some basic effects, implemented with algebraic effects and handlers.
- [**misc_fresh_name_avoidance.ml**](./misc_fresh_name_avoidance.ml):
  Fresh name generation that avoids previously used names.
- [**misc_isorecursion_vs_equirecursion.ml**](./misc_isorecursion_vs_equirecursion.ml):
  Comparing isorecursive variant types with equirecursive variant types in OCaml.
- [**misc_landins_knot.ml**](./misc_landins_knot.ml):
  Demonstration of Landin’s Knot, an approach to encoding general recursion
  using higher-order references and backpatching.
- [**misc_local_datatypes.ml**](./misc_local_datatypes.ml):
  Demonstration local datatype definitions in OCaml.
- [**misc_nat_int_repr.ml**](./misc_nat_int_repr.ml):
  Natural numbers, represented internally as integers for improved performance.
- [**misc_local_datatypes.ml**](./misc_local_datatypes.ml):
  Demonstration local datatype definitions in OCaml.
- [**misc_objects_as_closures_over_state.ml**](./misc_objects_as_closures_over_state.ml):
  Objects and classes arising from a combination of closures and mutable state.
- [**misc_option_shapes.ml**](./misc_option_shapes.ml):
  Exposing introduction and elimination forms for variant types, without
  exposing the underlying representation.
- [**misc_set_objects.ml**](./misc_set_objects.ml):
  Comparing set ADTs vs. set objects in OCaml.
- [**misc_struct_layout.ml**](./misc_struct_layout.ml):
  Computing packed and aligned data structure layouts.
- [**misc_unembedding_hoas**](./misc_unembedding_hoas.ml):
  Converting HOAS-encoded lambda terms into a de Bruijn-indexed representation.
- [**misc_unembedding_hoas_effects**](./misc_unembedding_hoas_effects.ml):
  Converting HOAS-encoded lambda terms into a de Bruijn-indexed representation,
  implemented using algebraic effects.
- [**misc_unembedding_hoas_gadt**](./misc_unembedding_hoas_gadt.ml):
  Converting typed HOAS-encoded lambda terms into a well-typed, de Bruijn-indexed representation.
- [**misc_variadic_cps.ml**](./misc_variadic_cps.ml): Variadic functions using CPS.
- [**misc_variadic_printf.ml**](./misc_variadic_printf.ml):
  Type-safe formatting strings with continuation passing.

Work in progress projects:

- [**wip-elab-builtins**](./wip-elab-builtins/):
  An elaborator that supports built-in types and operations.
- [**wip-compile-closure-conv**](./wip-compile-closure-conv):
  Typed closure conversion and lambda lifting for a simply typed lambda calculus
  with booleans and integers.
- [**wip-compile-stlc**](./wip-compile-stlc):
  A type preserving compiler for the simply typed lambda calculus.
- [**wip-compile-stratify**](./wip-compile-stratify/):
  Compiling a dependently typed lambda calculus into a stratified intermediate
  language.
- [**wip-compile-uncurry**](./wip-compile-uncurry/):
  Compiling single-parameter functions to multiparameter functions.
