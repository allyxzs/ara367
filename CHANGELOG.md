# Changelog

## 1.0.0 — 2026-12-13

- Lançamento inicial do ARA 367: combinatória extremal em Standard ML
  (compilado com MLton), slogan "O maior conjunto sem confusão".
- Núcleo em `src/ara367.sml`: Turán/Mantel com força bruta ex(n,K3) e
  ex(n,K4) para n pequeno, Erdős–Ko–Rado e Sperner conferidos por
  clique máxima (Tomita com poda por coloração), Caro–Wei com α(G)
  exato em seis grafos nomeados, Zarankiewicz z(m,n;2,2) por força
  bruta até 4×4 com cota de Kővári–Sós–Turán, e Kruskal–Katona com
  sombra conferida em todas as famílias de triplas de [5] e de pares
  de [6].
- CLI com comandos `demo`, `turan`, `mantel`, `ekr`, `sperner`,
  `caro-wei`, `zarankiewicz`, `kk`, `sombra`, `grafico`, `pagina`,
  `serve`, `test` e `--version`.
- Web só em 127.0.0.1:3670 (despachante Python em `src/web.py`;
  página, gráfico e API JSON calculados pelo núcleo SML), identidade
  de tabela de liga e chaveamento de torneio em papel quadriculado,
  verde-campo e giz.
- `assets/grafico.svg` gerado pelo próprio núcleo e conferido byte a
  byte nos testes e no CI; `demo.gif`/`print.png` a partir da saída
  real da demo.
