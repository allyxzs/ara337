# ARA 337 — Teoria das Categorias

![ARA 337](assets/logo.svg)

> **“Tudo é uma seta.”**

Agente de **teoria das categorias** em **Racket**, por [allyxzs](https://github.com/allyxzs).
Categorias, funtores, transformações naturais, o lema de Yoneda,
adjunções e mônadas — tudo em Racket puro, sem nenhum pacote externo.

![Demo](assets/demo.gif)

![Print](assets/print.png)

## O que é teoria das categorias?

A teoria das categorias estuda a matemática **pelas setas**: em vez de
olhar para dentro dos objetos, olhamos para os morfismos entre eles e
para como eles se compõem. Uma **categoria** é uma coleção de objetos e
setas `f : A → B` com duas regras: toda seta pode ser composta com a
próxima (`g ∘ f`), a composição é **associativa**, e cada objeto tem uma
seta **identidade** que não muda nada.

Este agente trabalha com cinco ideias:

1. **Categorias** — objetos e morfismos com composição, identidade e os
   axiomas verificados por enumeração: **Set** (conjuntos finitos e
   funções), **Mon** (monoides e homomorfismos), **Grp** (grupos
   pequenos, como Z/2, Z/3 e S₃) e **Pos** (conjuntos parcialmente
   ordenados e mapas monótonos).
2. **Funtores** — mapas entre categorias que preservam identidades e
   composição: o esquecimento `U : Grp → Set`, o funtor livre, o
   produto, o funtor `Hom(-, A)` (contravariante) e o funtor lista.
3. **Transformações naturais** — uma família de setas `η_X : F(X) → G(X)`
   que faz todos os quadrados comutarem: `G(f) ∘ η_X = η_Y ∘ F(f)`.
4. **Lema de Yoneda** — um objeto é determinado pelas setas que chegam
   nele: `Nat(Hom(-, A), F) ≅ F(A)`. O agente verifica a bijeção por
   enumeração exaustiva numa categoria pequena.
5. **Mônadas** — `Maybe` e `Lista`, com as três leis (identidade à
   esquerda, identidade à direita, associatividade) e a composição de
   Kleisli associativa.

## Instalação

Pré-requisitos: **Racket** (só a distribuição base) e **Python 3 com PIL**
(só para regenerar os GIFs).

```bash
sudo apt install racket
git clone https://github.com/allyxzs/ara337.git
cd ara337
make build
```

## Uso

```bash
./bin/ara337 --version
./bin/ara337 demo
```

### CLI

| Comando | O que faz |
|---|---|
| `demo` | Mostra a demonstração do ARA 337 |
| `--version` | Mostra a versão (`ARA 337 1.0.0`) |
| `categoria <nome>` | Axiomas de uma categoria: `set`, `mon`, `grp`, `pos` |
| `funtor <nome>` | Leis de um funtor: `esquecimento-grp`, `esquecimento-mon`, `lista`, `hom` |
| `yoneda` | O lema de Yoneda numa categoria pequena |
| `monada <nome>` | Leis de uma mônada: `maybe`, `lista` |
| `serve [--port 3370]` | Sobe o servidor web local |

### Exemplos

```bash
./bin/ara337 categoria grp
./bin/ara337 funtor hom
./bin/ara337 yoneda
./bin/ara337 monada maybe
./bin/ara337 serve --port 3370
```

## Demonstração

```
ARA 337 — Teoria das Categorias
Tudo é uma seta.
== Categorias ==
Set: 4 objetos, 60 morfismos, axiomas: OK
Mon: 3 objetos, 12 morfismos, axiomas: OK
Grp: 3 objetos, 27 morfismos, axiomas: OK
Pos: 4 objetos, 55 morfismos, axiomas: OK
Hom(Z/2, S3) = 4 morfismos; Hom(Z/3, S3) = 3; End(S3) = 10
Produto {a,b} x {1,2,3} tem 6 elementos; coproduto tem 5
== Funtores ==
U : Grp -> Set: leis OK
U : Mon -> Set: leis OK
List : Set -> Set: leis OK
Hom(-, {a b}) : Set^op -> Set: leis OK
Adjunção livre -| esquecimento: |Hom_Mon(F({a,b}), Z/2)| = 4 = |Hom_Set({a,b}, {0,1})| = 4
== Transformações naturais ==
η : Id => List (singleton): natural sim
ρ : List => List (reverso): natural sim
λ : List => K_N (comprimento): natural sim
η falsa : Id => List (constante): natural não (contraexemplo)
== Lema de Yoneda ==
F = Hom(-, {x y}), A = {1}: |F(A)| = 2, |Nat(Hom(-,A), F)| = 2, bijeção: OK
== Mônadas ==
Maybe: 3 leis OK; Kleisli associativa: sim
Lista: 3 leis OK; Kleisli associativa: sim
(just 2) >>= (λx. just (x+1)) = (just 3)
(list 1 2) >>= (λx. (list x (+ x 1))) = (1 2 2 3)
```

## A matemática, passo a passo

### 1. Categorias: objetos, setas e axiomas

Um morfismo é uma tabela total entre os elementos da origem e os do
destino. A composição é a composição das tabelas, e a identidade é a
tabela diagonal. Com essa representação concreta, os axiomas podem ser
verificados por enumeração:

- **Identidade**: `id ∘ f = f` e `f ∘ id = f`, para todo morfismo `f`.
- **Associatividade**: `h ∘ (g ∘ f) = (h ∘ g) ∘ f`, para todo trio
  componível.

Os números conferidos pelo agente:

| Categoria | Objetos | Morfismos | Axiomas |
|---|---|---|---|
| Set | 4 | 60 | OK |
| Mon | 3 | 12 | OK |
| Grp | 3 | 27 | OK |
| Pos | 4 | 55 | OK |

Alguns hom-sets que o agente enumera:

- `|Hom_Set({a,b}, {1,2,3})| = 9` — todas as funções entre os dois conjuntos.
- `|Hom_Grp(Z/2, S₃)| = 4` — a identidade e as 3 transposições são os
  únicos elementos de S₃ com ordem dividindo 2.
- `|Hom_Grp(Z/3, S₃)| = 3` — a identidade e os 2 3-ciclos.
- `|End(S₃)| = 10` — os 6 automorfismos internos, o trivial e os 3
  mapas sobre subgrupos de ordem 2.
- `|Hom_Pos(C₃, C₃)| = 10` — os mapas monótonos da cadeia de 3 elementos
  nela mesma.

### 2. Limites: produto, coproduto, terminal, inicial e equalizador

Em **Set**, as construções universais são conjuntos com descrição direta:

- **Produto** `A × B`: os pares `(a, b)`, com projeções `π₁` e `π₂`.
  Para `A = {a,b}` e `B = {1,2,3}`, o produto tem `2 × 3 = 6` elementos.
  A propriedade universal diz que dar um mapa `X → A × B` é o mesmo que
  dar dois mapas `X → A` e `X → B`: o mediador é `<f, g>`.
- **Coproduto** `A + B`: a união disjunta, com elementos marcados
  `(esq, a)` e `(dir, b)`. Para os mesmos conjuntos, tem `2 + 3 = 5`
  elementos.
- **Objeto terminal**: o conjunto de um elemento `{x}` — há exatamente
  um mapa de qualquer conjunto para ele.
- **Objeto inicial**: o conjunto vazio `∅` — há exatamente um mapa dele
  para qualquer conjunto.
- **Equalizador**: para `f, g : {1,2,3} → {a,b}` com
  `f = (a, a, b)` e `g = (a, b, b)`, o equalizador é `{1, 3}`, o
  subconjunto onde as duas funções concordam.

### 3. Funtores: mapas entre categorias

Um funtor `F : C → D` leva objetos em objetos e setas em setas,
preservando identidades e composição:

- `F(id_A) = id_F(A)`
- `F(g ∘ f) = F(g) ∘ F(f)`

Os funtores do agente, todos com as leis verificadas:

- **`U : Grp → Set`** e **`U : Mon → Set`** — o esquecimento: o objeto
  vira seu conjunto subjacente e o homomorfismo vira a função.
- **`List : Set → Set`** — leva `X` no conjunto das listas curtas
  (comprimento ≤ 2) sobre `X`, e `f` no `map` de `f`. É um subfuntor do
  funtor lista usual: `|List({a,b})| = 1 + 2 + 4 = 7`.
- **`Hom(-, A) : Set^op → Set`** — contravariante: leva `X` no conjunto
  de mapas `X → A`, e `f : X → Y` na pré-composição `h ↦ h ∘ f`.
  As leis invertem a ordem: `F(g ∘ f) = F(f) ∘ F(g)`.
- **Livre** — o funtor livre `F : Set → Mon` leva `X` no monoide livre
  sobre `X`. Como `F(X)` é infinito, o agente trabalha com a
  propriedade universal: um homomorfismo de `F(X)` é determinado pelas
  imagens dos geradores. Por isso a adjunção pode ser contada:
  `|Hom_Mon(F({a,b}), Z/2)| = 2² = 4 = |Hom_Set({a,b}, {0,1})|`.

### 4. Transformações naturais: quadrados que comutam

Uma transformação natural `η : F ⇒ G` é uma família de setas
`η_X : F(X) → G(X)` tal que, para todo `f : X → Y`, o quadrado comuta:

```
F(X) --η_X--> G(X)
 | F(f)        | G(f)
 v             v
F(Y) --η_Y--> G(Y)
```

Exemplos verificados pelo agente:

- **`η : Id ⇒ List`**, `η_X(x) = (x)` — o singleton, unidade da mônada lista.
- **`ρ : List ⇒ List`**, `ρ_X = reverse` — natural porque `map` comuta
  com `reverse`.
- **`λ : List ⇒ K_ℕ`**, `λ_X = comprimento` — natural porque o
  comprimento não muda ao aplicar `map`.
- **Contraexemplo**: a família constante `η_X(x) = (a)` **não** é
  natural — o quadrado falha em 33 morfismos da categoria de teste.

### 5. Lema de Yoneda: um objeto é as setas que chegam nele

> Para todo funtor `F : C^op → Set` e todo objeto `A`, há uma bijeção
> `Nat(Hom(-, A), F) ≅ F(A)`, que manda `η` em `η_A(id_A)`.

O agente verifica a bijeção por enumeração exaustiva na subcategoria
plena de **Set** com objetos `A = {1}` e `B = {x, y}`, com
`F = Hom(-, B)`:

- `F(A) = Hom(A, B)` tem **2** elementos.
- Há **8** famílias de componentes no total, e exatamente **2** são
  naturais — as `η^a` dadas pelo lema, uma para cada `a ∈ F(A)`.
- A aplicação `η ↦ η_A(id_A)` é uma bijeção entre as naturais e `F(A)`.

### 6. Adjunções: livre ⊣ esquecimento

A adjunção entre o funtor livre `F : Set → Mon` e o esquecimento
`U : Mon → Set` diz que dar um homomorfismo `F(X) → M` é o mesmo que
dar uma função `X → U(M)` — basta escolher para onde vai cada gerador:

```
Hom_Mon(F(X), M) ≅ Hom_Set(X, U(M))
```

Exemplo concreto: com `X = {a, b}` e `M = Z/2`, os dois lados têm
**4** elementos.

### 7. Mônadas: Maybe e Lista

Uma mônada é um endofuntor `T` com `return : Id ⇒ T` e
`join : T² ⇒ T` satisfazendo as três leis:

| Lei | Maybe | Lista |
|---|---|---|
| Identidade à esquerda: `return(x) >>= f = f(x)` | ✓ | ✓ |
| Identidade à direita: `m >>= return = m` | ✓ | ✓ |
| Associatividade: `(m >>= f) >>= g = m >>= (λx. f(x) >>= g)` | ✓ | ✓ |

E a composição de Kleisli é associativa nas duas mônadas, o que faz
das funções `A → T(B)` os morfismos de uma categoria — a **categoria de
Kleisli** da mônada. Exemplos:

```
(just 2) >>= (λx. just (x+1)) = (just 3)
(list 1 2) >>= (λx. (list x (+ x 1))) = (1 2 2 3)
```

## API web

Suba o servidor e acesse `http://127.0.0.1:3370/`:

```bash
./bin/ara337 serve --port 3370
```

| Rota | O que devolve |
|---|---|
| `GET /` | Página inicial com o diagrama comutativo |
| `GET /api/categoria?nome=set` | Axiomas de uma categoria (`set`, `mon`, `grp`, `pos`) |
| `GET /api/funtor?nome=lista` | Leis de um funtor (`esquecimento-grp`, `esquecimento-mon`, `lista`, `hom`) |
| `GET /api/yoneda` | O lema de Yoneda: contagens e a bijeção |
| `GET /api/grafico.svg` | O diagrama comutativo em SVG |

Contrato de erros: **400** sem parâmetro ou com parâmetro inválido,
**404** rota desconhecida, **405** método diferente de GET.

Exemplos com `curl`:

```bash
curl "http://127.0.0.1:3370/api/categoria?nome=grp"
curl "http://127.0.0.1:3370/api/funtor?nome=hom"
curl "http://127.0.0.1:3370/api/yoneda"
curl "http://127.0.0.1:3370/api/grafico.svg"
```

## Testes

```bash
make test
```

São **101 testes**, cobrindo axiomas de categoria, contagens de
hom-sets, leis de funtor, naturalidade, o lema de Yoneda, as leis de
mônada, o JSON, o despachante web, o SVG gerado e a CLI.

## Estrutura do projeto

```
ara337/
├── README.md
├── LICENSE
├── CHANGELOG.md
├── Makefile
├── .gitignore
├── .gitattributes
├── .github/workflows/ci.yml
├── src/
│   ├── main.rkt                  # CLI
│   └── ara337/
│       ├── categorias.rkt        # Set, Mon, Grp, Pos e axiomas
│       ├── funtores.rkt          # esquecimento, livre, produto, Hom, lista
│       ├── naturais.rkt          # transformações naturais
│       ├── yoneda.rkt            # lema de Yoneda
│       ├── monadas.rkt           # Maybe e Lista
│       ├── demo.rkt              # demonstração
│       ├── json.rkt              # JSON montado à mão
│       └── web.rkt               # despachante e servidor (racket/tcp)
├── tests/
│   └── test_ara337.rkt           # 101 testes
├── tools/
│   ├── make_gifs.py              # gera demo.gif e print.png (PIL)
│   └── gerar_svg.rkt             # gera assets/grafico.svg
├── bin/
│   └── ara337                    # lançador
└── assets/
    ├── logo.svg
    ├── grafico.svg               # diagrama comutativo (gerado pelo projeto)
    ├── demo.gif
    └── print.png
```

## Limitações conhecidas

- O funtor lista usa **listas curtas** (comprimento ≤ 2): o conjunto
  `List(X)` precisa ser finito para a enumeração, e `map` preserva o
  comprimento, então é um subfuntor legítimo do funtor lista usual.
- O monoide livre `F(X)` é **infinito**: o agente trabalha com a
  propriedade universal (um hom é determinado pelas imagens dos
  geradores) e exibe palavras de comprimento ≤ 2.
- Os hom-sets são enumerados por força bruta, então as categorias de
  demonstração usam objetos pequenos (até 3 elementos em Set, S₃ em Grp).
- O servidor web é sequencial e escuta apenas em `127.0.0.1`.
- `demo.gif` e `print.png` são terminais simulados com PIL, com o texto
  real da saída do demo.

## Licença

MIT — veja [LICENSE](LICENSE).
