# Diário de estudo

O que cada exercício ensinou, nas minhas palavras, e onde travei. As notas em
[`notes/`](notes/) explicam a teoria; este diário guarda o que ficou depois de
fazer, para reler uma semana depois. Mais recente primeiro.

## Módulo 5, exercício 1 — os applicatives do `base` à mão (2026-12-16)

Código em [`core/M05/Applicatives.hs`](../core/M05/Applicatives.hs),
[`core/M04/Functors.hs`](../core/M04/Functors.hs) e
[`core/Testing/Check.hs`](../core/Testing/Check.hs), testes em
[`test/core/M05/ApplicativesSpec.hs`](../test/core/M05/ApplicativesSpec.hs).

| peça | ideia |
| --- | --- |
| `Result` | a primeira `Error` ganha e o resto nem é olhado |
| `Pair a` com `Monoid a` | um valor com um log: `pure` precisa de um log vazio e `<*>` junta os dois |
| `Reader r` | os dois lados leem o mesmo `r`; o tipo só deixa escrever uma versão total |
| `Zip` | o `pure` é infinito, porque o `zip` para na lista mais curta |
| `Applicative Gen` | o `<*>` passa a seed de um gerador para o outro; `mapGen` já era o `fmap` e `constant` já era o `pure` |
| `<*>` × `andThen` | se o gerador só junta resultados, `<*>`; se um sorteio decide o próximo (o tamanho da lista, o `halt` da árvore), `andThen` |

## Módulo 4, exercício 4 — sistema de arquivos em memória (2026-12-08)

Código em [`core/M04/FileSystem.hs`](../core/M04/FileSystem.hs), testes em
[`test/core/M04/FileSystemSpec.hs`](../test/core/M04/FileSystemSpec.hs).

| peça | ideia |
| --- | --- |
| `Dir` sem tamanho, sem `Path` | um campo que só tem um valor válido, ou que pode ser calculado, não deve ser guardado: as cópias deixam de bater ao renomear |
| `size` como campo de registro | campo presente em só alguns construtores vira função parcial (`No match in record selector`), e o `-Wall` não avisa; daí o `-Wpartial-fields` |
| `entrySize (Dir _) = 0` | na função quem fixa o 0 é a definição, não quem constrói; e o 0 é o `mempty` do `Sum`, "não contribui" |
| `Maybe (Max (Int, String))` | o `Maybe` por fora dá o "nada" que o `Max` não tem; a tupla compara o tamanho primeiro e traz o nome junto |
| as quatro consultas | o diretório sempre contribui com o `mempty` do monoide da vez (0, 0, `Nothing`, `False`) |
| `fileSystemMetrics` | uma tupla de monoides também é um monoide: tudo numa passada só |
| gerador com arquivo vazio 1 em 37 | o `forAll` só testa o que o gerador produz: as duas respostas de `hasEmptyFile` precisam aparecer com frequência |
| `filePaths` | o que depende dos nós acima não cabe no `foldMap`: é recursão levando o caminho para baixo |
| `Rose Entry` × tipo próprio | a `Rose` dá `Foldable` de graça mas aceita arquivo com filhos; um tipo próprio proíbe isso, mas tem *kind* `*` e perde a classe inteira |

**Onde travei:** a ordem de `Maybe` e `Max` (o `Maybe` fica por fora) e o que
vai dentro do `Max` (uma tupla com o tamanho primeiro, não a `Entry`, que não
tem `Ord` e cuja ordem derivada começaria pelo nome).
