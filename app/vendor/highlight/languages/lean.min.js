/* Lean 4 for highlight.js, which has no Lean: installed by minted-data.py as
   app/vendor/highlight/languages/lean.min.js (Pygments' lean, lean3, lean4).
   Commands and declarations are keywords, tactics built-ins, the types of
   the core types, #commands and attributes meta. */
hljs.registerLanguage('lean', (() => {
    'use strict';
    return hljs => {
        const KEYWORDS = {
            $pattern: /#?[A-Za-z_][\w'!?]*/,
            keyword: [
                'def', 'theorem', 'lemma', 'example', 'abbrev', 'instance', 'structure', 'class',
                'inductive', 'coinductive', 'where', 'match', 'with', 'fun', 'let', 'have', 'show',
                'from', 'by', 'do', 'if', 'then', 'else', 'for', 'in', 'return', 'mut', 'unless',
                'break', 'continue', 'try', 'catch', 'finally', 'namespace', 'section', 'end', 'open',
                'export', 'import', 'variable', 'universe', 'axiom', 'noncomputable', 'private',
                'protected', 'partial', 'unsafe', 'opaque', 'mutual', 'macro', 'syntax',
                'macro_rules', 'elab', 'elab_rules', 'notation', 'infix', 'infixl', 'infixr',
                'prefix', 'postfix', 'deriving', 'extends', 'attribute', 'local', 'scoped',
                'set_option', 'calc', 'at', 'only', 'using', 'renaming', 'hiding',
                'termination_by', 'decreasing_by', 'suffices', 'nomatch', 'nofun', 'omit',
                'include',
            ],
            built_in: [
                'intro', 'intros', 'rintro', 'apply', 'exact', 'refine', 'rw', 'rewrite', 'rwa',
                'simp', 'simp_all', 'simpa', 'dsimp', 'omega', 'decide', 'rfl', 'cases', 'rcases',
                'obtain', 'induction', 'constructor', 'use', 'exists', 'existsi', 'linarith',
                'nlinarith', 'positivity', 'norm_num', 'ring', 'ring_nf', 'field_simp', 'aesop',
                'assumption', 'contradiction', 'exfalso', 'unfold', 'specialize', 'subst',
                'trivial', 'left', 'right', 'ext', 'funext', 'congr', 'gcongr', 'calc', 'conv',
                'change', 'generalize', 'injection', 'split', 'next', 'case', 'first', 'repeat',
                'all_goals', 'any_goals', 'focus', 'symm', 'trans', 'exact?', 'apply?', 'simp?',
                'sorry', 'admit',
            ],
            type: [
                'Type', 'Prop', 'Sort', 'Nat', 'Int', 'Rat', 'Real', 'Bool', 'String', 'Char',
                'List', 'Array', 'Option', 'Unit', 'Float', 'Fin', 'IO', 'Except', 'Prod', 'Sum',
                'Set', 'Finset',
            ],
            literal: ['true', 'false', 'True', 'False', 'none', 'some'],
        };
        const COMMENTS = [
            hljs.COMMENT('--', '$'),
            // nested, and doc comments (/-- -/, /-! -/)
            hljs.COMMENT(/\/-/, /-\//, { contains: ['self'] }),
        ];
        return {
            name: 'Lean',
            aliases: ['lean4', 'lean3'],
            keywords: KEYWORDS,
            contains: [
                ...COMMENTS,
                // #check, #eval, #print...
                { scope: 'meta', match: /#[A-Za-z_]\w*/ },
                // @[simp], attributes
                { scope: 'meta', begin: /@\[/, end: /\]/, contains: [hljs.QUOTE_STRING_MODE] },
                hljs.QUOTE_STRING_MODE,
                // characters, not the primes of names (x')
                { scope: 'string', match: /(?<![\w'])'(?:\\.|[^'\\])'/ },
                // (not the projections, h.2)
                { scope: 'number', match: /(?<![\w.])(?:0x[0-9A-Fa-f_]+|0b[01_]+|\d[\d_]*(?:\.\d+)?(?:[eE][+-]?\d+)?)\b/ },
                // the name of a declaration
                {
                    match: [/\b(?:def|theorem|lemma|abbrev|instance|structure|class|inductive|axiom|opaque)/, /\s+/,
                            /[A-Za-z_\u00C0-\uFFFF][\w'.!?\u00C0-\uFFFF]*/],
                    scope: { 1: 'keyword', 3: 'title.function' },
                },
                // Unicode and ASCII operators
                { scope: 'operator', match: /[→←↔∀∃λ∧∨¬≠≤≥∘×⁻¹∈∉⊆⊂∪∩∑∏⟨⟩▸·]|:=|=>|<;>|\|>|<\||->|<-|<->|\|\||&&|==|!=|<=|>=/ },
            ],
        };
    };
})());
