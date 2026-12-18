# Retrie plugin for the [Haskell Language Server](https://github.com/haskell/haskell-language-server#readme)

This plugin uses the [retrie](https://github.com/xich/retrie) library to apply source-to-source transformations across the workspace.

The following transformations are currently provided:
* Unfold replaces every usage of a function with it's body
* Inline a single usage with the function's body
* Fold replaces any instance of a function's body with a call to that function
* Apply a type synonym (forwards, or backwards)
* Apply a rule (forwards, or backwards)

![Example](example.gif)

### What's supported
* Inlining of top-level definitions, infix operators and sections
* Inlining of let and where bindings
* Patterns in the definitions arguments
* Bindings in the expression are renamed to avoid capture
* Where bindings in the definition are rewritten as let bindings in the rewrite
* Use sites that are not fully applied get lambdas inserted
* Cross-module support (including adding of imports)

### Currently unsupported scenarios
* Definitions with several clauses, guards or a record wildcard construction: the inline is refused rather than spliced from one right-hand side
* We do not emit changes for non-active CPP branches. Retrie does provide support for this, but it is not used due to accuracy and performance reasons.
* Visible type application
* Recursive functions
* Functions that reference a type variable in the expression
* Cross-module inlining where the target module is missing a language pragma
* Type constraints solved by the expressions signature are not propagated to the inlining site
* Duplication of arguments (inlining could cause an argument to be evaluated multiple times)
* Modules that have not been indexed yet are not rewritten. Fold, unfold, rules and type synonyms find the modules to rewrite through the same index as find references.
* Capture avoidance outside of the substitution (if a binder somewhere on the path to the splice point captures a free variable in the template, we reject the inline). When tested on real code this case happens so infrequently that it’s not worth the extra effort to support.

## Inlining

Retrie natively supports Fold and Unfolds on top-level definitions. For an interactive refactoring tool it's also nice to be able to select a binding in a let or where statement. This plugin provides that via an "Inline" action, distinct from the Fold and Unfold actions.
