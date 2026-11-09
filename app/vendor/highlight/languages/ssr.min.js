/* SSReflect (Rocq/Coq) for highlight.js: the lexer `ssr` of ssrmint
   (https://github.com/affeldt-aist/ssrmint, BSD), installed by
   minted-data.py as app/vendor/highlight/languages/ssr.min.js. Its words
   are those of ssrmint, in the same groups, each a token type of Pygments
   that its style `ssr` (deploy/pygments-style-ssr.py) colors: vernacular
   (Keyword.Namespace), Gallina and sorts (Keyword.Type), tactics
   (Keyword.Constant), terminators (Keyword.Pseudo), tacticals
   (Keyword.Reserved), primitive types (Name.Literal); operators and
   punctuation are operators, as there. */
hljs.registerLanguage('ssr', (() => {
    'use strict';
    return hljs => {
        const KEYWORDS = {
            $pattern: /[A-Za-z_][\w']*/,
            'keyword.namespace': [
                'Section', 'Module', 'End', 'Require', 'Import', 'Export', 'Variable', 'Variables', 'Parameter',
                'Parameters', 'Axiom', 'Hypothesis', 'Hypotheses', 'Notation', 'Local', 'Tactic', 'Reserved',
                'Scope', 'Open', 'Close', 'Delimit', 'Definition', 'Let', 'Ltac', 'Fixpoint', 'Function',
                'CoFixpoint', 'Morphism', 'Relation', 'Implicit', 'Arguments', 'Set', 'Unset', 'Contextual',
                'Strict', 'Prenex', 'Implicits', 'Inductive', 'Variant', 'CoInductive', 'Record', 'Structure',
                'Canonical', 'Coercion', 'Theorem', 'Lemma', 'Corollary', 'Proposition', 'Fact', 'Remark',
                'Example', 'Proof', 'Goal', 'Save', 'Qed', 'Defined', 'Hint', 'Resolve', 'Rewrite', 'View',
                'Search', 'Show', 'Locate', 'Print', 'Printing', 'All', 'Graph', 'Projections', 'inside',
                'outside', 'About', 'Check', 'Global', 'Instance', 'Existing', 'Universe', 'Polymorphic',
                'Monomorphic', 'Context', 'Program', 'Eval', 'Compute', 'Obligation', 'Obligations', 'Solve',
                'From',
            ],
            'keyword.type': [
                'forall', 'exists', 'exists2', 'fun', 'fix', 'cofix', 'struct', 'match', 'end', 'in', 'return',
                'let', 'if', 'is', 'then', 'else', 'for', 'of', 'nosimpl', 'with', 'as',
                'Type', 'Prop',
            ],
            'keyword.constant': [
                'pose', 'set', 'move', 'case', 'elim', 'apply', 'clear', 'hnf', 'intro', 'intros', 'generalize',
                'rename', 'pattern', 'after', 'destruct', 'induction', 'using', 'refine', 'inversion',
                'injection', 'rewrite', 'congr', 'unlock', 'compute', 'ring', 'field', 'replace', 'fold',
                'unfold', 'change', 'cutrewrite', 'simpl', 'have', 'suff', 'wlog', 'suffices', 'without', 'loss',
                'nat_norm', 'cut', 'trivial', 'revert', 'bool_congr', 'nat_congr', 'transitivity', 'auto',
                'split', 'left', 'right', 'autorewrite', 'tauto', 'setoid_rewrite', 'intuition', 'eauto',
                'eapply', 'econstructor', 'etransitivity', 'constructor', 'erewrite', 'red', 'cbv', 'lazy',
                'vm_compute', 'native_compute', 'subst', 'fourier', 'nstaz', 'lra', 'program_simpl', 'under',
                'eexists',
            ],
            // (tauto is a tactic there first)
            'keyword.pseudo': [
                'by', 'done', 'exact', 'reflexivity', 'romega', 'omega', 'assumption', 'solve', 'contradiction',
                'discriminate', 'congruence',
            ],
            'keyword.reserved': ['do', 'last', 'first', 'try', 'idtac', 'repeat'],
            'name.literal': ['unit', 'nat', 'bool', 'string', 'ascii', 'list'],
        };
        return {
            name: 'SSReflect',
            aliases: ['ssreflect'],
            keywords: KEYWORDS,
            contains: [
                // nested
                hljs.COMMENT(/\(\*/, /\*\)/, { contains: ['self'] }),
                { scope: 'string', begin: /"/, end: /"/, contains: [{ match: /""/ }] },
                { scope: 'variable.language', match: /\b(?:false|true)\b|\(\)|\[\]/ },
                // (not the digits of names, x1)
                { scope: 'number', match: /(?<![\w'])(?:0[xX][\da-fA-F][\da-fA-F_]*|0[oO][0-7][0-7_]*|0[bB][01][01_]*|\d[\d_]*)/ },
                // the operators and punctuation of ssrmint (_ alone, not that of names)
                { scope: 'operator',
                  match: /<->|:=|::|:>|->|<-|=>|\/\\|\\\/|\{\||\|\}|\[<|\[>|\[\||\|\]|>\]|>\}|\{<|;;|\.\.|-\.|&&|!=|\?\?|(?<![\w'])_|[!$%&*+\-.\/:<=>?@^|~#(),;\[\]{}`Πλ]/ },
            ],
        };
    };
})());
