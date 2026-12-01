Use Scala 3.10.1 on JDK 21 with the Soundness libraries 0.55.0 for concurrency and HTTP
(`dev.soundness:exoskeleton-core:0.55.0`, `dev.soundness:nomenclature-core:0.55.0`,
`dev.soundness:parasite-core:0.55.0`, `dev.soundness:quantitative-units:0.55.0` and
`dev.soundness:telekinesis-core:0.55.0` on Maven Central; these artifacts have no Scala version suffix). Use Scala CLI to
avoid build tool overhead: declare the Scala version, dependencies and compiler options with `//> using scala 3.10.1`,
`//> using dep ...` and
`//> using options -experimental -Yexplicit-nulls -Xprint-suspension -language:experimental.modularity -language:experimental.genericNumberLiterals -language:experimental.saferExceptions -language:experimental.erasedDefinitions -language:experimental.namedTypeArguments -Xmax-inlines 100`
directives in the source file, and run it with `scala-cli run`.
