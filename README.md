<p align="center">
  <img src="assets/logo.svg" alt="ARA 367" width="180">
</p>

<h1 align="center">ARA 367 — Combinatória extremal</h1>

<p align="center"><em>O maior conjunto sem confusão</em></p>

<p align="center">
  <img src="assets/demo.gif" alt="Demonstração do ARA 367" width="820">
</p>

Agente de **combinatória extremal** em **Standard ML** (compilado com
[MLton](http://mlton.org/)), da família ARA de
[allyxzs](https://github.com/allyxzs). A pergunta central da área é sempre a
mesma, com roupa diferente: *qual é o maior conjunto que ainda evita uma
configuração proibida?* Quantas arestas um grafo pode ter sem triângulo?
Quantos conjuntos de 3 elementos podem se encontrar dois a dois? Qual é a
maior anticadeia? O ARA 367 responde com os teoremas clássicos — Turán,
Mantel, Erdős–Ko–Rado, Sperner, Caro–Wei, Zarankiewicz e Kruskal–Katona — e,
sempre que o tamanho permite, **confere o teorema por força bruta** dentro do
próprio núcleo SML: enumera grafos, resolve clique máxima com poda por
coloração (algoritmo de Tomita) e varre famílias inteiras.

A identidade visual é a de uma **tabela de liga esportiva e chaveamento de
torneio desenhados em papel quadriculado**, verde-campo e giz: a página web
traz a "tabela de classificação dos teoremas", o chaveamento de quem limita
quem e a "súmula" da API.

<p align="center">
  <img src="assets/print.png" alt="Saída da demo do ARA 367" width="820">
</p>

## Resultados (calculados pelo núcleo, conferidos nos testes)

| Teorema | Pergunta | Resposta | Exemplo |
|---|---|---|---|
| Mantel | ex(n, K3) | piso(n²/4) | ex(10,K3) = 25; força bruta ex(6,K3) = 9 |
| Turán | ex(n, K_{r+1}) | arestas de T(n,r) | ex(10,K4) = 33 (partes 4,3,3); ex(12,K5) = 54 |
| Erdős–Ko–Rado | família intersectante de k-conjuntos | C(n−1, k−1) | n=7,k=3: 15 (força bruta confirma); n=10,k=3: 36 |
| Sperner | maior anticadeia em 2^[n] | C(n, piso(n/2)) | n=5: 10 (força bruta); n=10: 252; soma LYM = 1 |
| Caro–Wei | α(G) ≥ Σ 1/(d(v)+1) | cota por graus | Petersen: 2,5 ≤ α = 4; ciclo C7: 2,333333 ≤ 3 |
| Zarankiewicz | z(m,n;2,2), bipartido sem C4 | força bruta até 4×4 | z(3,3) = 6; z(4,4) = 9 (65.536 grafos enumerados) |
| Kruskal–Katona | \|sombra(F)\| mínima dado \|F\| | cota binomial em cascata | \|F\|=20, k=3: sombra ≥ 15; 0 violações em 1.024 famílias |

<p align="center">
  <img src="assets/grafico.svg" alt="Barras de ex(n,K3) = piso(n²/4)" width="820">
</p>

O gráfico acima é **gerado pelo próprio código SML** (`make grafico`) e
conferido byte a byte nos testes e no CI.

## Como rodar

Pré-requisito: MLton (Standard ML). No Ubuntu 24.04:

```sh
sudo apt-get install -y mlton
```

O lançador `bin/ara367` procura o MLton em `$SML`, em `~/sml-ara367` ou no
`PATH`, e compila `src/ara367.sml` para `build/ara367` na primeira execução
(ou quando o fonte muda). A compilação leva alguns segundos; depois o binário
é nativo e rápido.

```sh
./bin/ara367 demo          # demonstração determinística
./bin/ara367 test          # testes do núcleo (72 verificações)
make test                  # núcleo + integração
./bin/ara367 serve         # web em http://127.0.0.1:3670/
```

## Comandos

Saídas reais, conferidas:

```console
$ ./bin/ara367 turan 20 3
Turan: ex(20, K4) = 133 arestas
  grafo de Turan T(20,3), partes de tamanhos 7, 7, 6
  densidade 0,700000 de 190 pares; limite 1 - 1/3 = 0,666667

$ ./bin/ara367 ekr 6 3
Erdos-Ko-Rado: conjuntos de 3 elementos de [6]: 20 no total
  maior familia intersectante = C(5,2) = 10 (a estrela: todos contendo um elemento fixo)
  forca bruta (clique maxima) confirma: 10

$ ./bin/ara367 caro-wei grade3x3
Caro-Wei em grade3x3 (9 vertices, 12 arestas)
  graus: 2, 3, 2, 3, 4, 3, 2, 3, 2
  soma 1/(d(v)+1) = 2,533333  <=  alfa(G) = 5 (exato, por forca bruta)

$ ./bin/ara367 zarankiewicz 5 5
Zarankiewicz: z(5,5;2,2) <= 12,807764 (cota de Kovari-Sos-Turan; forca bruta so ate 4x4)

$ ./bin/ara367 kk 10 3
Kruskal-Katona: familia com 10 conjuntos de tamanho 3 tem sombra com pelo menos 10 conjuntos de tamanho 2

$ ./bin/ara367 sperner 100
Sperner: maior anticadeia em 2^[100] = C(100,50) = 100.891.344.545.564.193.334.812.497.256 conjuntos
```

| Comando | O que faz |
|---|---|
| `demo` | demonstração determinística de todos os teoremas |
| `turan <n> <r>` | ex(n, K_{r+1}), partes de T(n,r) e densidade |
| `mantel <n>` | ex(n, K3) = piso(n²/4) |
| `ekr <n> <k>` | Erdős–Ko–Rado; força bruta se n ≤ 7 e k ≤ 3 |
| `sperner <n>` | maior anticadeia e soma LYM; força bruta se n ≤ 5 |
| `caro-wei <grafo>` | `petersen`, `ciclo7`, `k5`, `caminho6`, `estrela6`, `grade3x3` |
| `zarankiewicz <m> <n>` | z(m,n;2,2); força bruta se m·n ≤ 16, senão cota KST |
| `kk <t> <k>` | cota de Kruskal–Katona para a sombra |
| `sombra` | exemplos de sombra e conferência de KK em famílias inteiras |
| `grafico` | emite o SVG das barras de Mantel |
| `pagina` | emite o HTML da página web |
| `serve [--port 3670]` | sobe a web só em 127.0.0.1 |
| `test` | testes do núcleo |
| `--version` | `ARA 367 1.0.0` |

## Web e API

`./bin/ara367 serve` sobe em **http://127.0.0.1:3670/** (só loopback). O
núcleo SML não usa sockets: um despachante Python mínimo (`src/web.py`) valida
os parâmetros e entrega as respostas — página, gráfico e JSON são calculados
pelo núcleo em Standard ML. Parâmetro fora do intervalo → `400`, rota
desconhecida → `404`, método diferente de GET → `405`.

| Rota | Exemplo de resposta |
|---|---|
| `/` | página (tabela de classificação, chaveamento, súmula) |
| `/api/grafico.svg` | SVG gerado pelo núcleo |
| `/api/turan?n=10&r=3` | `{"n":10,"r":3,"proibido":"K4","ex":33,"partes":[4,3,3],"densidade":0.733333,"limite":0.666667}` |
| `/api/ekr?n=7&k=3` | `{"n":7,"k":3,"total":35,"estrela":15,"bruto":15}` |
| `/api/sperner?n=10` | `{"n":10,"camada":5,"maximo":252,"bruto":null}` |
| `/api/caro-wei?grafo=0` | `{"grafo":"petersen","vertices":10,"arestas":15,"graus":[3,3,3,3,3,3,3,3,3,3],"caro_wei":2.500000,"alfa":4}` |
| `/api/zarankiewicz?m=4&n=4` | `{"m":4,"n":4,"z":9,"cota_kst":9.211103}` |
| `/api/kk?t=20&k=3` | `{"t":20,"k":3,"sombra_minima":15}` |

Em `/api/caro-wei`, `grafo` é o código 0–5 na ordem `petersen`, `ciclo7`,
`k5`, `caminho6`, `estrela6`, `grade3x3`. O campo `bruto`/`z` vem `null`
quando o tamanho passa do limite da força bruta.

## Testes

```console
$ make test
ARA 367 1.0.0
72/72 testes passaram
14/14 testes de integração passaram
```

Os 72 testes do núcleo (dentro do SML) cobrem binomiais exatos (IntInf),
Turán/Mantel com força bruta ex(5,K3)=6, ex(6,K3)=9, ex(5,K4)=8,
ex(6,K4)=12; EKR por clique máxima até (7,3)=15; Sperner por clique máxima
até n=5 e soma LYM = 1; Caro–Wei ≤ α nos seis grafos com α exato;
Zarankiewicz z(2,2)=3, z(2,3)=4, z(3,3)=6, z(3,4)=7, z(4,4)=9; e
Kruskal–Katona conferido em **todas** as 1.024 famílias de triplas de [5] e
todas as 32.768 famílias de pares de [6], sem violações. A integração confere
versão, JSON da API, gráfico byte a byte e determinismo da demo. O CI
(GitHub Actions, `ubuntu-24.04`) instala o pacote `mlton`, roda os testes, a
demo e o `git diff` do gráfico.

## Estrutura

```
ara367/
├── bin/ara367              lançador (acha o MLton e compila o núcleo)
├── src/
│   ├── ara367.sml          núcleo inteiro em Standard ML
│   └── web.py              despachante web mínimo (só 127.0.0.1)
├── tests/testes.sh         integração (versão, API, gráfico, demo)
├── tools/make_gifs.py      gera demo.gif/print.png da saída real
├── assets/                 logo.svg, grafico.svg, demo.gif, print.png
├── Makefile                build / test / demo / grafico / serve / clean
└── .github/workflows/ci.yml
```

## Ressalvas honestas

- A força bruta tem teto de propósito: EKR até n=7, k=3 (35 conjuntos);
  Sperner até n=5 (32 conjuntos); Zarankiewicz até 4×4 (65.536 grafos);
  ex(n,K_k) bruto só aparece nos testes/demo para n ≤ 6. Fora disso valem os
  teoremas e as cotas, e a API marca `bruto`/`z` como `null`.
- Para z(m,n;2,2) grande mostramos a cota de Kővári–Sós–Turán, que não é
  justa em geral (z(5,5) = 12 < 12,807764); não fingimos o valor exato.
- A cota de Caro–Wei é só uma garantia inferior: no Petersen ela dá 2,5
  contra α = 4. Ela é justa no K5 (1 = 1).
- A primeira execução compila o núcleo com o MLton e leva alguns segundos;
  as seguintes usam o binário em `build/`.
- A saída da CLI é em ASCII (sem acentos) por simplicidade do terminal; a
  página web e este README usam pt-BR completo.
- Python aparece só no despachante web e na geração do GIF/print — nenhuma
  conta matemática é delegada a ele.

## Licença

MIT — veja [LICENSE](LICENSE). Projeto de
[allyxzs](https://github.com/allyxzs), família ARA.
