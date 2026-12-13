(* ARA 367 - Combinatoria extremal
   Linguagem principal: Standard ML.
   Compilado com MLton (o CI usa o pacote mlton do Ubuntu 24.04;
   localmente o lancador procura $SML, ~/sml-ara367 ou o PATH).
   O nucleo inteiro - Turan/Mantel, Erdos-Ko-Rado, Sperner,
   Caro-Wei, Zarankiewicz, Kruskal-Katona, forca bruta, grafico
   SVG e pagina HTML - vive neste arquivo. Python so despacha a
   web (src/web.py), porque nao usamos sockets aqui. *)

structure Ara367 =
struct

(* ---------- utilidades ---------- *)

fun sair codigo =
  (TextIO.flushOut TextIO.stdOut; OS.Process.exit codigo)

fun erro msg =
  (TextIO.output (TextIO.stdErr, "Erro: " ^ msg ^ "\n");
   TextIO.flushOut TextIO.stdErr;
   OS.Process.exit OS.Process.failure)

(* inteiro grande com separador de milhar pt-BR: 190569292 -> 190.569.292 *)
fun fmtIntInf (n : IntInf.int) : string =
  let
    val s = IntInf.toString n
    val (sinal, digitos) =
      if String.isPrefix "~" s
      then ("-", String.extract (s, 1, NONE))
      else ("", s)
    val len = String.size digitos
    fun grupos i =
      if i >= len then []
      else
        let val tam = if i = 0 then (len - 1) mod 3 + 1 else 3
        in String.substring (digitos, i, tam) :: grupos (i + tam) end
  in
    sinal ^ String.concatWith "." (grupos 0)
  end

fun fmtInt n = fmtIntInf (IntInf.fromInt n)

(* real com 6 casas, virgula decimal (pt-BR) *)
fun fmtReal x =
  let
    val s = Real.fmt (StringCvt.FIX (SOME 6)) x
    fun troca c = if c = #"." then #"," else if c = #"~" then #"-" else c
  in
    String.map troca s
  end

(* real com 6 casas e ponto decimal (JSON) *)
fun fmtJson x =
  let
    val s = Real.fmt (StringCvt.FIX (SOME 6)) x
    fun troca c = if c = #"~" then #"-" else c
  in
    String.map troca s
  end

fun repete (s, 0) = ""
  | repete (s, n) = s ^ repete (s, n - 1)

fun intervalo (a, b) =
  if a > b then [] else a :: intervalo (a + 1, b)

fun somaInt xs = foldl (op +) 0 xs
fun somaReal xs = foldl (op +) 0.0 xs

(* coeficiente binomial exato (IntInf) *)
fun binom (n, k) : IntInf.int =
  if k < 0 orelse k > n then 0
  else
    let
      val k = Int.min (k, n - k)
      fun passo (i, acc) =
        if i > k then acc
        else passo (i + 1,
                    IntInf.div (IntInf.* (acc, IntInf.fromInt (n - k + i)),
                                IntInf.fromInt i))
    in
      passo (1, 1)
    end

(* todas as k-sublistas de uma lista, em ordem lexicografica *)
fun combinacoes (_, 0) = [[]]
  | combinacoes ([], _) = []
  | combinacoes (x :: xs, k) =
      map (fn c => x :: c) (combinacoes (xs, k - 1)) @ combinacoes (xs, k)

fun subconjuntos [] = [[]]
  | subconjuntos (x :: xs) =
      let val resto = subconjuntos xs
      in resto @ map (fn c => x :: c) resto end

fun membro (x, xs) = List.exists (fn y => y = x) xs

fun disjuntos (a, b) = not (List.exists (fn x => membro (x, b)) a)

fun subconjunto (a, b) = List.all (fn x => membro (x, b)) a

(* ---------- clique maxima (Tomita, com poda por coloracao) ----------
   Serve para a forca bruta de EKR (familia intersectante = clique no
   grafo "os conjuntos se encontram") e de Sperner (anticadeia = clique
   no grafo "os conjuntos sao incomparaveis"). *)

fun cliqueMaxima (m : int, adj : int -> int -> bool) : int =
  let
    val melhor = ref 0
    (* coloracao gulosa: devolve (vertice, cor) com cores crescentes *)
    fun colorir vertices =
      let
        (* classes: lista de (vertices da classe, numero da cor) *)
        fun insere (v, []) = [([v], 1)]
          | insere (v, (classe, cor) :: resto) =
              if List.exists (fn u => adj v u) classe
              then (classe, cor) :: insere (v, resto)
              else (v :: classe, cor) :: resto
        fun renumera classes =
          let
            fun passo ([], _) = []
              | passo ((classe, _) :: resto, cor) =
                  (classe, cor) :: passo (resto, cor + 1)
          in
            passo (classes, 1)
          end
        val classes =
          renumera (foldl (fn (v, cs) => insere (v, cs)) [] vertices)
        val pares =
          List.concat (map (fn (classe, cor) =>
                              map (fn v => (v, cor)) classe) classes)
        (* ordena por cor decrescente (insertion sort; lista curta) *)
        fun inserePar (p, []) = [p]
          | inserePar (p as (_, c), q :: resto) =
              if c >= #2 q then p :: q :: resto
              else q :: inserePar (p, resto)
      in
        foldl (fn (p, acc) => inserePar (p, acc)) [] pares
      end
    fun expande (tamanho, []) =
          if tamanho > !melhor then melhor := tamanho else ()
      | expande (tamanho, (v, cor) :: resto) =
          if tamanho + cor <= !melhor then ()
          else
            let
              val vizinhos =
                List.filter (fn u => adj v u) (map #1 resto)
            in
              expande (tamanho + 1, colorir vizinhos);
              expande (tamanho, resto)
            end
  in
    expande (0, colorir (intervalo (0, m - 1)));
    !melhor
  end

(* ---------- Turan / Mantel ---------- *)

fun partesTuran (n, r) =
  let
    val q = n div r
    val resto = n mod r
  in
    List.tabulate (r, fn i => if i < resto then q + 1 else q)
  end

fun arestasTuran (n, r) =
  let val partes = partesTuran (n, r)
  in (n * n - somaInt (map (fn p => p * p) partes)) div 2 end

fun mantel n = (n * n) div 4

(* forca bruta: ex(n, K_k) enumerando todos os grafos (n pequeno) *)
fun exBruto (n, k) =
  let
    val arestas = combinacoes (intervalo (0, n - 1), 2)
    val m = length arestas
    val vetorArestas = Vector.fromList arestas
    val cliques = combinacoes (intervalo (0, n - 1), k)
    fun temAresta (mascara, a, b) =
      let
        fun procura i =
          if i >= m then false
          else
            case Vector.sub (vetorArestas, i) of
              [x, y] =>
                if (x = a andalso y = b) orelse (x = b andalso y = a)
                then IntInf.andb (mascara, IntInf.<< (1, Word.fromInt i)) <> 0
                else procura (i + 1)
            | _ => procura (i + 1)
      in
        procura 0
      end
    fun contemClique mascara =
      List.exists
        (fn c =>
           List.all (fn p =>
                       case p of [a, b] => temAresta (mascara, a, b)
                               | _ => true)
                    (combinacoes (c, 2)))
        cliques
    fun popcount (x : IntInf.int) =
      if x = 0 then 0
      else IntInf.toInt (IntInf.andb (x, 1)) + popcount (IntInf.~>> (x, 0w1))
    val total = IntInf.<< (1, Word.fromInt m)
    fun varre (mascara, melhor) =
      if mascara >= total then melhor
      else
        let val e = popcount mascara
        in
          if e <= melhor then varre (mascara + 1, melhor)
          else if contemClique mascara then varre (mascara + 1, melhor)
          else varre (mascara + 1, e)
        end
  in
    varre (0, 0)
  end

(* ---------- Erdos-Ko-Rado ---------- *)

fun ekrEstrela (n, k) = binom (n - 1, k - 1)

fun ekrBruto (n, k) =
  let
    val conjuntos =
      Vector.fromList (combinacoes (intervalo (0, n - 1), k))
    val m = Vector.length conjuntos
    fun adj i j =
      i <> j andalso
      not (disjuntos (Vector.sub (conjuntos, i),
                      Vector.sub (conjuntos, j)))
  in
    cliqueMaxima (m, adj)
  end

(* ---------- Sperner ---------- *)

fun spernerMaximo n = binom (n, n div 2)

fun spernerBruto n =
  let
    val conjuntos =
      Vector.fromList (subconjuntos (intervalo (0, n - 1)))
    val m = Vector.length conjuntos
    fun adj i j =
      i <> j andalso
      (let
         val a = Vector.sub (conjuntos, i)
         val b = Vector.sub (conjuntos, j)
       in
         not (subconjunto (a, b)) andalso not (subconjunto (b, a))
       end)
  in
    cliqueMaxima (m, adj)
  end

(* soma LYM de uma familia: sum 1 / C(n, |A|) *)
fun somaLYM (n, familia) =
  somaReal (map (fn a =>
                   1.0 / Real.fromLargeInt (binom (n, length a))) familia)

(* ---------- Caro-Wei ---------- *)

type grafo = { nome : string, n : int, arestas : (int * int) list }

val grafos : grafo list =
  [ { nome = "petersen", n = 10,
      arestas = [(0,1),(1,2),(2,3),(3,4),(4,0),
                 (5,7),(7,9),(9,6),(6,8),(8,5),
                 (0,5),(1,6),(2,7),(3,8),(4,9)] },
    { nome = "ciclo7", n = 7,
      arestas = [(0,1),(1,2),(2,3),(3,4),(4,5),(5,6),(6,0)] },
    { nome = "k5", n = 5,
      arestas = [(0,1),(0,2),(0,3),(0,4),(1,2),(1,3),(1,4),
                 (2,3),(2,4),(3,4)] },
    { nome = "caminho6", n = 6,
      arestas = [(0,1),(1,2),(2,3),(3,4),(4,5)] },
    { nome = "estrela6", n = 6,
      arestas = [(0,1),(0,2),(0,3),(0,4),(0,5)] },
    { nome = "grade3x3", n = 9,
      arestas = [(0,1),(1,2),(3,4),(4,5),(6,7),(7,8),
                 (0,3),(3,6),(1,4),(4,7),(2,5),(5,8)] } ]

fun achaGrafo nome =
  case List.find (fn g => #nome g = nome) grafos of
    SOME g => g
  | NONE => erro ("grafo desconhecido: " ^ nome ^
                  " (petersen, ciclo7, k5, caminho6, estrela6, grade3x3)")

fun graus (g : grafo) =
  List.tabulate (#n g, fn v =>
    length (List.filter (fn (a, b) => a = v orelse b = v) (#arestas g)))

fun caroWei (g : grafo) =
  somaReal (map (fn d => 1.0 / Real.fromInt (d + 1)) (graus g))

(* alfa(G) exato por forca bruta (n <= 10 aqui) *)
fun alfaBruto (g : grafo) =
  let
    fun independente vs =
      List.all (fn (a, b) => not (membro (a, vs) andalso membro (b, vs)))
               (#arestas g)
  in
    foldl (fn (vs, melhor) =>
             if independente vs andalso length vs > melhor
             then length vs else melhor)
          0
          (subconjuntos (intervalo (0, #n g - 1)))
  end

(* ---------- Zarankiewicz z(m,n;2,2): bipartido sem C4 ---------- *)

fun zarankiewiczBruto (m, n) =
  let
    val celulas = m * n
    val total = IntInf.<< (1, Word.fromInt celulas)
    fun linhas mascara =
      List.tabulate (m, fn i =>
        List.filter
          (fn j =>
             IntInf.andb (mascara,
                          IntInf.<< (1, Word.fromInt (i * n + j))) <> 0)
          (intervalo (0, n - 1)))
    fun semC4 mascara =
      let val ls = linhas mascara
      in
        List.all
          (fn par =>
             case par of
               [i, j] =>
                 length (List.filter
                           (fn c => membro (c, List.nth (ls, j)))
                           (List.nth (ls, i))) <= 1
             | _ => true)
          (combinacoes (intervalo (0, m - 1), 2))
      end
    fun popcount (x : IntInf.int) =
      if x = 0 then 0
      else IntInf.toInt (IntInf.andb (x, 1)) + popcount (IntInf.~>> (x, 0w1))
    fun varre (mascara, melhor) =
      if mascara >= total then melhor
      else
        let val e = popcount mascara
        in
          if e <= melhor then varre (mascara + 1, melhor)
          else if semC4 mascara then varre (mascara + 1, e)
          else varre (mascara + 1, melhor)
        end
  in
    varre (0, 0)
  end

(* cota de Kovari-Sos-Turan para z(n,n;2,2) *)
fun cotaKST n =
  Real.fromInt n / 2.0 *
  (1.0 + Math.sqrt (4.0 * Real.fromInt n - 3.0))

(* cota geral: z(m,n;2,2) <=
   min( n/2 (1+sqrt(1+4m(m-1)/n)), m/2 (1+sqrt(1+4n(n-1)/m)) ) *)
fun cotaKST2 (m, n) =
  let
    fun um (a, b) =
      Real.fromInt b / 2.0 *
      (1.0 + Math.sqrt (1.0 + 4.0 * Real.fromInt a *
                              Real.fromInt (a - 1) / Real.fromInt b))
  in
    Real.min (um (m, n), um (n, m))
  end

(* ---------- Kruskal-Katona: sombra de uma familia ---------- *)

fun sombra familia =
  let
    fun remove (x, xs) = List.filter (fn y => y <> x) xs
    fun insere (s, acc) = if membro (s, acc) then acc else s :: acc
    val todas =
      List.concat (map (fn a => map (fn x => remove (x, a)) a) familia)
  in
    foldl (fn (s, acc) => insere (s, acc)) [] todas
  end

(* cota de Kruskal-Katona para |sombra| dado |F| = t, conjuntos de tamanho k,
   via representacao binomial em cascata de t *)
fun cotaKK (t, k) : IntInf.int =
  if t <= 0 then 0
  else if k <= 1 then 1
  else
    let
      fun achaA a =
        if binom (a + 1, k) <= IntInf.fromInt t then achaA (a + 1)
        else if binom (a, k) > IntInf.fromInt t then achaA (a - 1)
        else a
      val a = achaA k
      val resto = t - IntInf.toInt (binom (a, k))
    in
      binom (a, k - 1) + cotaKK (resto, k - 1)
    end

(* confere KK em TODAS as familias de k-subconjuntos de [n] (n pequeno) *)
fun confereKK (n, k) =
  let
    val conjuntos = combinacoes (intervalo (0, n - 1), k)
    val familias = subconjuntos conjuntos
    val violacoes =
      List.filter
        (fn f =>
           IntInf.fromInt (length (sombra f)) < cotaKK (length f, k))
        familias
  in
    (length familias, length violacoes)
  end

(* ---------- comandos ---------- *)

fun juntaInts xs = String.concatWith ", " (map Int.toString xs)

fun cmdTuran (n, r) =
  let
    val e = arestasTuran (n, r)
    val total = binom (n, 2)
    val densidade =
      Real.fromInt e / Real.fromLargeInt total
  in
    print ("Turan: ex(" ^ Int.toString n ^ ", K" ^ Int.toString (r + 1) ^
           ") = " ^ fmtInt e ^ " arestas\n");
    print ("  grafo de Turan T(" ^ Int.toString n ^ "," ^ Int.toString r ^
           "), partes de tamanhos " ^ juntaInts (partesTuran (n, r)) ^ "\n");
    print ("  densidade " ^ fmtReal densidade ^
           " de " ^ fmtIntInf total ^ " pares; limite 1 - 1/" ^
           Int.toString r ^ " = " ^
           fmtReal (1.0 - 1.0 / Real.fromInt r) ^ "\n")
  end

fun cmdMantel n =
  print ("Mantel: ex(" ^ Int.toString n ^ ", K3) = piso(" ^
         Int.toString n ^ "^2/4) = " ^ fmtInt (mantel n) ^
         " arestas (bipartido completo equilibrado)\n")

fun cmdEkr (n, k) =
  let
    val total = binom (n, k)
    val estrela = ekrEstrela (n, k)
  in
    print ("Erdos-Ko-Rado: conjuntos de " ^ Int.toString k ^
           " elementos de [" ^ Int.toString n ^ "]: " ^
           fmtIntInf total ^ " no total\n");
    if n >= 2 * k then
      print ("  maior familia intersectante = C(" ^ Int.toString (n - 1) ^
             "," ^ Int.toString (k - 1) ^ ") = " ^ fmtIntInf estrela ^
             " (a estrela: todos contendo um elemento fixo)\n")
    else
      print ("  n < 2k: da para pegar todos os " ^ fmtIntInf total ^
             " conjuntos, eles ja se encontram dois a dois\n");
    if n <= 7 andalso k <= 3 then
      print ("  forca bruta (clique maxima) confirma: " ^
             fmtInt (ekrBruto (n, k)) ^ "\n")
    else ()
  end

fun cmdSperner n =
  let
    val maximo = spernerMaximo n
    val camada = combinacoes (intervalo (0, n - 1), n div 2)
  in
    print ("Sperner: maior anticadeia em 2^[" ^ Int.toString n ^
           "] = C(" ^ Int.toString n ^ "," ^ Int.toString (n div 2) ^
           ") = " ^ fmtIntInf maximo ^ " conjuntos\n");
    print ("  soma LYM da camada do meio = " ^
           fmtReal (somaLYM (n, camada)) ^ " (a cota e 1)\n");
    if n <= 5 then
      print ("  forca bruta (clique maxima) confirma: " ^
             fmtInt (spernerBruto n) ^ "\n")
    else ()
  end

fun cmdCaroWei nome =
  let
    val g = achaGrafo nome
    val cw = caroWei g
    val alfa = alfaBruto g
  in
    print ("Caro-Wei em " ^ nome ^ " (" ^ Int.toString (#n g) ^
           " vertices, " ^ fmtInt (length (#arestas g)) ^ " arestas)\n");
    print ("  graus: " ^ juntaInts (graus g) ^ "\n");
    print ("  soma 1/(d(v)+1) = " ^ fmtReal cw ^
           "  <=  alfa(G) = " ^ Int.toString alfa ^
           " (exato, por forca bruta)\n")
  end

fun cmdZarankiewicz (m, n) =
  let
    val cota = cotaKST2 (m, n)
  in
    if m * n <= 16 then
      print ("Zarankiewicz: z(" ^ Int.toString m ^ "," ^ Int.toString n ^
             ";2,2) = " ^ fmtInt (zarankiewiczBruto (m, n)) ^
             " arestas sem C4 (forca bruta em " ^
             fmtIntInf (IntInf.<< (1, Word.fromInt (m * n))) ^
             " grafos bipartidos)\n")
    else
      print ("Zarankiewicz: z(" ^ Int.toString m ^ "," ^ Int.toString n ^
             ";2,2) <= " ^ fmtReal cota ^
             " (cota de Kovari-Sos-Turan; forca bruta so ate 4x4)\n")
  end

fun cmdKK (t, k) =
  print ("Kruskal-Katona: familia com " ^ fmtInt t ^
         " conjuntos de tamanho " ^ Int.toString k ^
         " tem sombra com pelo menos " ^ fmtIntInf (cotaKK (t, k)) ^
         " conjuntos de tamanho " ^ Int.toString (k - 1) ^ "\n")

fun cmdSombra () =
  let
    val estrela =
      List.filter (fn c => membro (0, c))
                  (combinacoes (intervalo (0, 4), 3))
    val dois = [[0,1,2],[0,3,4]]
    val (familias, violacoes) = confereKK (5, 3)
  in
    print "Sombra de familias de triplas em [5]:\n";
