# Diário de estudo

O que cada exercício ensinou, nas minhas palavras, e onde travei. As notas em
[`notes/`](notes/) explicam a teoria; este diário guarda o que ficou depois de
fazer, para reler uma semana depois. Mais recente primeiro.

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
