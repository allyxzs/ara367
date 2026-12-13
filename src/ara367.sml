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
    print ("  estrela (triplas com o elemento 1): " ^
           fmtInt (length estrela) ^ " triplas, sombra com " ^
           fmtInt (length (sombra estrela)) ^ " pares (todos os C(5,2))\n");
    print ("  familia {123, 145}: sombra com " ^
           fmtInt (length (sombra dois)) ^ " pares; cota KK = " ^
           fmtIntInf (cotaKK (2, 3)) ^ "\n");
    print ("  KK conferido em todas as " ^ fmtInt familias ^
           " familias de triplas de [5]: " ^ fmtInt violacoes ^
           " violacoes\n")
  end

(* ---------- demo ---------- *)

fun demo () =
  (print "ARA 367 - Combinatoria extremal em Standard ML\n";
   print "O maior conjunto sem confusao\n";
   print "\n== Turan e Mantel: quantas arestas sem clique proibido ==\n";
   cmdMantel 10;
   cmdTuran (10, 3);
   cmdTuran (12, 4);
   print ("  forca bruta: ex(6,K3) = " ^ fmtInt (exBruto (6, 3)) ^
          ", ex(6,K4) = " ^ fmtInt (exBruto (6, 4)) ^
          " (32768 grafos enumerados)\n");
   print "\n== Erdos-Ko-Rado: familias que se encontram ==\n";
   cmdEkr (7, 3);
   cmdEkr (10, 3);
   print "\n== Sperner: anticadeias ==\n";
   cmdSperner 5;
   cmdSperner 10;
   print "\n== Caro-Wei: conjunto independente garantido ==\n";
   cmdCaroWei "petersen";
   cmdCaroWei "ciclo7";
   print "\n== Zarankiewicz: bipartido sem C4 ==\n";
   cmdZarankiewicz (3, 3);
   cmdZarankiewicz (4, 4);
   print "\n== Kruskal-Katona: a sombra nao encolhe demais ==\n";
   cmdSombra ();
   cmdKK (20, 3))

(* ---------- testes ---------- *)

fun testes () =
  let
    val total = ref 0
    val falhas = ref 0
    fun confere (nome, obtido, esperado) =
      (total := !total + 1;
       if obtido <> esperado then
         (falhas := !falhas + 1;
          print ("FALHOU: " ^ nome ^ " (obtido " ^ obtido ^
                 ", esperado " ^ esperado ^ ")\n"))
       else ())
    fun confereInt (nome, obtido, esperado) =
      confere (nome, Int.toString obtido, Int.toString esperado)
    fun confereInf (nome, obtido, esperado) =
      confere (nome, IntInf.toString obtido, IntInf.toString esperado)
    fun confereReal (nome, obtido, esperado) =
      confere (nome, fmtJson obtido, fmtJson esperado)
  in
    (* binomios *)
    confereInf ("C(10,3)", binom (10, 3), 120);
    confereInf ("C(52,5)", binom (52, 5), 2598960);
    confereInf ("C(60,30)", binom (60, 30), 118264581564861424);
    confereInf ("C(7,0)", binom (7, 0), 1);
    confereInf ("C(7,9)", binom (7, 9), 0);
    (* Turan / Mantel *)
    confereInt ("mantel 10", mantel 10, 25);
    confereInt ("mantel 7", mantel 7, 12);
    confereInt ("mantel 6", mantel 6, 9);
    confereInt ("turan 10,3", arestasTuran (10, 3), 33);
    confereInt ("turan 9,3", arestasTuran (9, 3), 27);
    confereInt ("turan 12,4", arestasTuran (12, 4), 54);
    confereInt ("turan 6,3", arestasTuran (6, 3), 12);
    confereInt ("turan 20,2 = mantel", arestasTuran (20, 2), mantel 20);
    confere ("partes 10,3", juntaInts (partesTuran (10, 3)), "4, 3, 3");
    confere ("partes 12,4", juntaInts (partesTuran (12, 4)), "3, 3, 3, 3");
    confereInt ("ex bruto (5,K3)", exBruto (5, 3), 6);
    confereInt ("ex bruto (6,K3)", exBruto (6, 3), 9);
    confereInt ("ex bruto (5,K4)", exBruto (5, 4), 8);
    confereInt ("ex bruto (6,K4)", exBruto (6, 4), 12);
    (* EKR *)
    confereInf ("ekr estrela 7,3", ekrEstrela (7, 3), 15);
    confereInf ("ekr estrela 10,3", ekrEstrela (10, 3), 36);
    confereInf ("ekr estrela 6,2", ekrEstrela (6, 2), 5);
    confereInt ("ekr bruto 5,2", ekrBruto (5, 2), 4);
    confereInt ("ekr bruto 6,2", ekrBruto (6, 2), 5);
    confereInt ("ekr bruto 6,3", ekrBruto (6, 3), 10);
    confereInt ("ekr bruto 7,3", ekrBruto (7, 3), 15);
    confereInt ("ekr bruto 7,2", ekrBruto (7, 2), 6);
    (* Sperner *)
    confereInf ("sperner 4", spernerMaximo 4, 6);
    confereInf ("sperner 5", spernerMaximo 5, 10);
    confereInf ("sperner 10", spernerMaximo 10, 252);
    confereInt ("sperner bruto 3", spernerBruto 3, 3);
    confereInt ("sperner bruto 4", spernerBruto 4, 6);
    confereInt ("sperner bruto 5", spernerBruto 5, 10);
    confereReal ("LYM camada do meio n=5",
                 somaLYM (5, combinacoes (intervalo (0, 4), 2)), 1.0);
    confereReal ("LYM camada do meio n=6",
                 somaLYM (6, combinacoes (intervalo (0, 5), 3)), 1.0);
    (* Caro-Wei *)
    confereInt ("alfa petersen", alfaBruto (achaGrafo "petersen"), 4);
    confereReal ("cw petersen", caroWei (achaGrafo "petersen"), 2.5);
    confereInt ("alfa ciclo7", alfaBruto (achaGrafo "ciclo7"), 3);
    confereReal ("cw ciclo7", caroWei (achaGrafo "ciclo7"), 7.0 / 3.0);
    confereInt ("alfa k5", alfaBruto (achaGrafo "k5"), 1);
    confereReal ("cw k5 (justa)", caroWei (achaGrafo "k5"), 1.0);
    confereInt ("alfa caminho6", alfaBruto (achaGrafo "caminho6"), 3);
    confereInt ("alfa estrela6", alfaBruto (achaGrafo "estrela6"), 5);
    confereInt ("alfa grade3x3", alfaBruto (achaGrafo "grade3x3"), 5);
    List.app
      (fn g =>
         confere ("cw <= alfa em " ^ #nome g,
                  if caroWei g <= Real.fromInt (alfaBruto g) + 1e~9
                  then "sim" else "nao", "sim"))
      grafos;
    (* Zarankiewicz *)
    confereInt ("z(2,2)", zarankiewiczBruto (2, 2), 3);
    confereInt ("z(2,3)", zarankiewiczBruto (2, 3), 4);
    confereInt ("z(3,3)", zarankiewiczBruto (3, 3), 6);
    confereInt ("z(3,4)", zarankiewiczBruto (3, 4), 7);
    confereInt ("z(4,4)", zarankiewiczBruto (4, 4), 9);
    confereReal ("cota KST n=4", cotaKST 4, 2.0 * (1.0 + Math.sqrt 13.0));
    confere ("z(4,4) <= cota KST",
             if 9.0 <= cotaKST 4 then "sim" else "nao", "sim");
    (* Kruskal-Katona *)
    confereInf ("kk t=4,k=3", cotaKK (4, 3), 6);
    confereInf ("kk t=2,k=3", cotaKK (2, 3), 5);
    confereInf ("kk t=10,k=3", cotaKK (10, 3), 10);
    confereInf ("kk t=20,k=3", cotaKK (20, 3), 15);
    confereInf ("kk t=5,k=2", cotaKK (5, 2), 4);
    confereInf ("kk t=1,k=3", cotaKK (1, 3), 3);
    confereInt ("sombra {123,145}",
                length (sombra [[0,1,2],[0,3,4]]), 6);
    confereInt ("sombra estrela triplas [5]",
                length (sombra (List.filter (fn c => membro (0, c))
                                  (combinacoes (intervalo (0, 4), 3)))),
                10);
    let val (familias, violacoes) = confereKK (5, 3)
    in
      confereInt ("kk familias triplas [5]", familias, 1024);
      confereInt ("kk violacoes triplas [5]", violacoes, 0)
    end;
    let val (familias, violacoes) = confereKK (6, 2)
    in
      confereInt ("kk familias pares [6]", familias, 32768);
      confereInt ("kk violacoes pares [6]", violacoes, 0)
    end;
    (* formatacao *)
    confere ("fmtIntInf milhar", fmtIntInf 190569292, "190.569.292");
    confere ("fmtReal virgula", fmtReal 2.5, "2,500000");
    confere ("fmtJson ponto", fmtJson 2.5, "2.500000");
    print (Int.toString (!total - !falhas) ^ "/" ^
           Int.toString (!total) ^ " testes passaram\n");
    if !falhas = 0 then sair OS.Process.success
    else sair OS.Process.failure
  end

(* ---------- grafico SVG (gerado pelo nucleo) ---------- *)

fun grafico () =
  let
    val largura = 820
    val altura = 460
    val base = 400
    val topo = 90
    val ns = intervalo (2, 13)
    val maximo = mantel 13
    fun alturaBarra n =
      (mantel n * (base - topo)) div maximo
    fun barra (i, n) =
      let
        val x = 70 + i * 60
        val h = alturaBarra n
        val y = base - h
      in
        "  <rect x=\"" ^ Int.toString x ^ "\" y=\"" ^ Int.toString y ^
        "\" width=\"38\" height=\"" ^ Int.toString h ^
        "\" fill=\"#2e7d32\" stroke=\"#1d4d2b\" stroke-width=\"2\"/>\n" ^
        "  <text x=\"" ^ Int.toString (x + 19) ^ "\" y=\"" ^
        Int.toString (y - 8) ^
        "\" text-anchor=\"middle\" font-size=\"15\" fill=\"#1d4d2b\">" ^
        Int.toString (mantel n) ^ "</text>\n" ^
        "  <text x=\"" ^ Int.toString (x + 19) ^ "\" y=\"" ^
        Int.toString (base + 22) ^
        "\" text-anchor=\"middle\" font-size=\"15\" fill=\"#333333\">" ^
        Int.toString n ^ "</text>\n"
      end
    val barras =
      String.concat (ListPair.map barra (intervalo (0, 11), ns))
    (* curva n^2/4 (a cota de Mantel sem o piso) *)
    fun ponto (i, n) =
      let
        val x = 70 + i * 60 + 19
        val y = base - (n * n * (base - topo)) div (4 * maximo)
      in
        Int.toString x ^ "," ^ Int.toString y
      end
    val curva = String.concatWith " " (ListPair.map ponto (intervalo (0, 11), ns))
  in
    print ("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" ^
           Int.toString largura ^ "\" height=\"" ^ Int.toString altura ^
           "\" viewBox=\"0 0 " ^ Int.toString largura ^ " " ^
           Int.toString altura ^ "\">\n");
    print "  <defs>\n";
    print ("    <pattern id=\"quadriculado\" width=\"20\" height=\"20\" " ^
           "patternUnits=\"userSpaceOnUse\">\n");
    print ("      <rect width=\"20\" height=\"20\" fill=\"#f4f7ec\"/>\n");
    print ("      <path d=\"M20 0H0V20\" fill=\"none\" stroke=\"#d7e3c3\" " ^
           "stroke-width=\"1\"/>\n");
    print "    </pattern>\n  </defs>\n";
    print ("  <rect width=\"" ^ Int.toString largura ^ "\" height=\"" ^
           Int.toString altura ^ "\" fill=\"url(#quadriculado)\"/>\n");
    print ("  <rect width=\"" ^ Int.toString largura ^
           "\" height=\"58\" fill=\"#1d4d2b\"/>\n");
    print ("  <text x=\"24\" y=\"37\" font-family=\"monospace\" " ^
           "font-size=\"21\" fill=\"#ffffff\">" ^
           "ARA 367 - Mantel: ex(n,K3) = piso(n^2/4)</text>\n");
    print ("  <text x=\"796\" y=\"37\" text-anchor=\"end\" " ^
           "font-family=\"monospace\" font-size=\"15\" fill=\"#cfe3c8\">" ^
           "tabela de arestas</text>\n");
    print barras;
    print ("  <polyline points=\"" ^ curva ^
           "\" fill=\"none\" stroke=\"#b3541e\" stroke-width=\"2\" " ^
           "stroke-dasharray=\"6 4\"/>\n");
    print ("  <line x1=\"56\" y1=\"" ^ Int.toString base ^
           "\" x2=\"796\" y2=\"" ^ Int.toString base ^
           "\" stroke=\"#1d4d2b\" stroke-width=\"3\"/>\n");
    print ("  <text x=\"796\" y=\"445\" text-anchor=\"end\" " ^
           "font-size=\"14\" fill=\"#555555\">" ^
           "n vertices; tracejado: n^2/4 (sem o piso)</text>\n");
    print "</svg>\n"
  end

(* ---------- pagina HTML (gerada pelo nucleo) ---------- *)

fun pagina () =
  let
    fun linhaTabela (pos, teorema, resultado, exemplo) =
      "<tr><td>" ^ pos ^ "</td><td>" ^ teorema ^ "</td><td>" ^
      resultado ^ "</td><td>" ^ exemplo ^ "</td></tr>\n"
    val tabela =
      linhaTabela ("1", "Turán", "ex(n,K<sub>r+1</sub>) = arestas de T(n,r)",
                   "ex(10,K4) = " ^ fmtInt (arestasTuran (10, 3))) ^
      linhaTabela ("2", "Mantel", "ex(n,K3) = piso(n²/4)",
                   "ex(10,K3) = " ^ fmtInt (mantel 10)) ^
      linhaTabela ("3", "Erdős–Ko–Rado", "família intersectante ≤ C(n−1,k−1)",
                   "n=7,k=3: " ^ fmtIntInf (ekrEstrela (7, 3))) ^
      linhaTabela ("4", "Sperner", "anticadeia ≤ C(n,piso(n/2))",
                   "n=10: " ^ fmtIntInf (spernerMaximo 10)) ^
      linhaTabela ("5", "Caro–Wei", "α(G) ≥ soma 1/(d(v)+1)",
                   "Petersen: " ^ fmtReal (caroWei (achaGrafo "petersen")) ^
                   " ≤ " ^ Int.toString (alfaBruto (achaGrafo "petersen"))) ^
      linhaTabela ("6", "Zarankiewicz", "z(m,n;2,2), bipartido sem C4",
                   "z(4,4) = " ^ fmtInt (zarankiewiczBruto (4, 4))) ^
      linhaTabela ("7", "Kruskal–Katona", "|sombra(F)| ≥ cota binomial",
                   "|F|=20,k=3: ≥ " ^ fmtIntInf (cotaKK (20, 3)))
  in
    print "<!DOCTYPE html>\n<html lang=\"pt-BR\">\n<head>\n";
    print "<meta charset=\"utf-8\">\n";
    print "<title>ARA 367 — Combinatória extremal</title>\n";
    print "<style>\n";
    print "body{font-family:Georgia,serif;margin:0;color:#26301f;";
    print "background-color:#f4f7ec;";
    print "background-image:url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='20' height='20'%3E%3Cpath d='M20 0H0V20' fill='none' stroke='%23d7e3c3'/%3E%3C/svg%3E\");}\n";
    print "header{background:#1d4d2b;color:#fff;padding:22px 28px;";
    print "border-bottom:4px solid #b3541e;}\n";
    print "header h1{margin:0;font-family:'Courier New',monospace;";
    print "font-size:30px;letter-spacing:1px;}\n";
    print "header p{margin:6px 0 0;color:#cfe3c8;font-style:italic;}\n";
    print "main{max-width:880px;margin:24px auto;padding:0 18px 40px;}\n";
    print "h2{font-family:'Courier New',monospace;color:#1d4d2b;";
    print "border-bottom:2px solid #1d4d2b;padding-bottom:4px;}\n";
    print "table{border-collapse:collapse;width:100%;background:#fffdf4;}\n";
    print "th{background:#1d4d2b;color:#fff;text-align:left;";
    print "padding:8px 10px;font-family:'Courier New',monospace;}\n";
    print "td{border-bottom:1px solid #d7e3c3;padding:7px 10px;}\n";
    print "tr:nth-child(even) td{background:#eef4e0;}\n";
    print ".chave{display:flex;gap:0;align-items:stretch;margin:16px 0;}\n";
    print ".rodada{flex:1;display:flex;flex-direction:column;";
    print "justify-content:space-around;gap:10px;padding:0 14px;}\n";
    print ".jogo{background:#fffdf4;border:2px solid #1d4d2b;";
    print "padding:8px 10px;font-size:14px;}\n";
    print ".jogo b{display:block;font-family:'Courier New',monospace;";
    print "color:#1d4d2b;}\n";
    print ".final{background:#1d4d2b;color:#fff;text-align:center;}\n";
    print ".final b{color:#ffd98a;font-size:17px;}\n";
    print "form{background:#fffdf4;border:1px solid #b9cba3;";
    print "padding:12px 14px;margin:12px 0;}\n";
    print "label{font-family:'Courier New',monospace;font-size:14px;}\n";
    print "input,select{width:70px;padding:4px;margin:0 8px 0 4px;}\n";
    print "button{background:#2e7d32;color:#fff;border:0;";
    print "padding:6px 14px;cursor:pointer;font-family:inherit;}\n";
    print "pre{background:#26301f;color:#e8f3da;padding:14px;";
    print "overflow-x:auto;min-height:44px;}\n";
    print "footer{color:#5a6b4c;font-size:13px;margin-top:28px;}\n";
    print "</style>\n</head>\n<body>\n";
    print "<header><h1>ARA 367 — Combinatória extremal</h1>";
    print "<p>O maior conjunto sem confusão · Standard ML · porta 3670</p>";
    print "</header>\n<main>\n";
    print "<h2>Tabela de classificação dos teoremas</h2>\n";
    print "<table>\n<tr><th>Pos</th><th>Teorema</th><th>Resultado</th>";
    print "<th>Exemplo calculado</th></tr>\n";
    print tabela;
    print "</table>\n";
    print "<h2>Chaveamento: quem limita quem</h2>\n";
    print "<div class=\"chave\">\n<div class=\"rodada\">\n";
    print "<div class=\"jogo\"><b>Mantel</b>piso(n²/4) arestas sem triângulo</div>\n";
    print "<div class=\"jogo\"><b>Turán</b>T(n,r) sem K<sub>r+1</sub></div>\n";
    print "<div class=\"jogo\"><b>Erdős–Ko–Rado</b>estrela C(n−1,k−1)</div>\n";
    print "<div class=\"jogo\"><b>Sperner</b>camada do meio</div>\n";
    print "</div>\n<div class=\"rodada\">\n";
    print "<div class=\"jogo\"><b>Grafos</b>o extremal é o equilibrado</div>\n";
    print "<div class=\"jogo\"><b>Famílias</b>o extremal é o simétrico</div>\n";
    print "</div>\n<div class=\"rodada\">\n";
    print "<div class=\"jogo final\"><b>FINAL</b>o maior conjunto sem confusão</div>\n";
    print "</div>\n</div>\n";
    print "<h2>Súmula: consulte a API</h2>\n";
    print "<form id=\"f-turan\"><label>Turán n <input name=\"n\" type=\"number\" value=\"10\" min=\"2\" max=\"2000\"></label>";
    print "<label>r <input name=\"r\" type=\"number\" value=\"3\" min=\"1\" max=\"100\"></label>";
    print "<button>calcular</button></form>\n";
    print "<form id=\"f-ekr\"><label>EKR n <input name=\"n\" type=\"number\" value=\"7\" min=\"1\" max=\"1000\"></label>";
    print "<label>k <input name=\"k\" type=\"number\" value=\"3\" min=\"1\" max=\"1000\"></label>";
    print "<button>calcular</button></form>\n";
    print "<form id=\"f-sperner\"><label>Sperner n <input name=\"n\" type=\"number\" value=\"10\" min=\"1\" max=\"1000\"></label>";
    print "<button>calcular</button></form>\n";
    print "<form id=\"f-cw\"><label>Caro–Wei grafo <select name=\"grafo\">";
    print "<option value=\"0\">petersen</option><option value=\"1\">ciclo7</option>";
    print "<option value=\"2\">k5</option><option value=\"3\">caminho6</option>";
    print "<option value=\"4\">estrela6</option><option value=\"5\">grade3x3</option>";
    print "</select></label><button>calcular</button></form>\n";
    print "<form id=\"f-zar\"><label>Zarankiewicz m <input name=\"m\" type=\"number\" value=\"4\" min=\"1\" max=\"100\"></label>";
    print "<label>n <input name=\"n\" type=\"number\" value=\"4\" min=\"1\" max=\"100\"></label>";
    print "<button>calcular</button></form>\n";
    print "<pre id=\"sumula\">(o resultado aparece aqui)</pre>\n";
    print "<h2>Gráfico</h2>\n";
    print "<p><img src=\"/api/grafico.svg\" alt=\"Barras de ex(n,K3)\" width=\"820\"></p>\n";
    print "<footer>ARA 367 · allyxzs · núcleo em Standard ML (MLton); ";
    print "esta página é gerada pelo próprio núcleo.</footer>\n";
    print "</main>\n<script>\n";
    print "async function consulta(rota, dados){\n";
    print "  const q = new URLSearchParams(dados).toString();\n";
    print "  const r = await fetch(rota + '?' + q);\n";
    print "  document.getElementById('sumula').textContent =\n";
    print "    JSON.stringify(await r.json(), null, 2);\n}\n";
    print "function liga(id, rota){\n";
    print "  document.getElementById(id).addEventListener('submit', e => {\n";
    print "    e.preventDefault();\n";
    print "    consulta(rota, Object.fromEntries(new FormData(e.target)));\n";
    print "  });\n}\n";
    print "liga('f-turan','/api/turan'); liga('f-ekr','/api/ekr');\n";
    print "liga('f-sperner','/api/sperner'); liga('f-cw','/api/caro-wei');\n";
    print "liga('f-zar','/api/zarankiewicz');\n";
    print "</script>\n</body>\n</html>\n"
  end

(* ---------- API JSON ---------- *)

fun jsonInts xs = "[" ^ String.concatWith "," (map Int.toString xs) ^ "]"

fun apiTuran (n, r) =
  let val e = arestasTuran (n, r)
  in
    print ("{\"n\":" ^ Int.toString n ^ ",\"r\":" ^ Int.toString r ^
           ",\"proibido\":\"K" ^ Int.toString (r + 1) ^
           "\",\"ex\":" ^ Int.toString e ^
           ",\"partes\":" ^ jsonInts (partesTuran (n, r)) ^
           ",\"densidade\":" ^
           fmtJson (Real.fromInt e / Real.fromLargeInt (binom (n, 2))) ^
           ",\"limite\":" ^ fmtJson (1.0 - 1.0 / Real.fromInt r) ^ "}\n")
  end

fun apiEkr (n, k) =
  print ("{\"n\":" ^ Int.toString n ^ ",\"k\":" ^ Int.toString k ^
         ",\"total\":" ^ IntInf.toString (binom (n, k)) ^
         ",\"estrela\":" ^ IntInf.toString (ekrEstrela (n, k)) ^
         ",\"bruto\":" ^
         (if n <= 7 andalso k <= 3
          then Int.toString (ekrBruto (n, k)) else "null") ^ "}\n")

fun apiSperner n =
  print ("{\"n\":" ^ Int.toString n ^
         ",\"camada\":" ^ Int.toString (n div 2) ^
         ",\"maximo\":" ^ IntInf.toString (spernerMaximo n) ^
         ",\"bruto\":" ^
         (if n <= 5 then Int.toString (spernerBruto n) else "null") ^
         "}\n")

fun apiCaroWei codigo =
  let val g = List.nth (grafos, codigo)
  in
    print ("{\"grafo\":\"" ^ #nome g ^
           "\",\"vertices\":" ^ Int.toString (#n g) ^
           ",\"arestas\":" ^ Int.toString (length (#arestas g)) ^
           ",\"graus\":" ^ jsonInts (graus g) ^
           ",\"caro_wei\":" ^ fmtJson (caroWei g) ^
           ",\"alfa\":" ^ Int.toString (alfaBruto g) ^ "}\n")
  end

fun apiZarankiewicz (m, n) =
  print ("{\"m\":" ^ Int.toString m ^ ",\"n\":" ^ Int.toString n ^
         ",\"z\":" ^
         (if m * n <= 16
          then Int.toString (zarankiewiczBruto (m, n)) else "null") ^
         ",\"cota_kst\":" ^ fmtJson (cotaKST2 (m, n)) ^ "}\n")

fun apiKK (t, k) =
  print ("{\"t\":" ^ Int.toString t ^ ",\"k\":" ^ Int.toString k ^
         ",\"sombra_minima\":" ^ IntInf.toString (cotaKK (t, k)) ^ "}\n")

(* ---------- entrada ---------- *)

fun ajuda () =
  (print "ARA 367 - Combinatoria extremal em Standard ML\n";
   print "O maior conjunto sem confusao\n\n";
   print "Uso: ./bin/ara367 <comando> [argumentos]\n\n";
   print "  demo                     demonstracao deterministica\n";
   print "  turan <n> <r>            ex(n, K_{r+1}) e o grafo de Turan\n";
   print "  mantel <n>               ex(n, K3) = piso(n^2/4)\n";
   print "  ekr <n> <k>              Erdos-Ko-Rado (bruto se n<=7, k<=3)\n";
   print "  sperner <n>              maior anticadeia (bruto se n<=5)\n";
   print "  caro-wei <grafo>         petersen, ciclo7, k5, caminho6,\n";
   print "                           estrela6, grade3x3\n";
   print "  zarankiewicz <m> <n>     z(m,n;2,2) (bruto se m*n<=16)\n";
   print "  kk <t> <k>               cota de Kruskal-Katona p/ a sombra\n";
   print "  sombra                   exemplos de sombra e conferencia KK\n";
   print "  grafico                  SVG das barras de Mantel\n";
   print "  pagina                   HTML da pagina web\n";
   print "  serve [--port 3670]      web em http://127.0.0.1:3670/\n";
   print "  test                     testes do nucleo\n";
   print "  --version                ARA 367 1.0.0\n")

fun inteiro (s, nome) =
  case Int.fromString s of
    SOME v => v
  | NONE => erro ("argumento " ^ nome ^ " nao e inteiro: " ^ s)

fun faixa (v, minimo, maximo, nome) =
  if v < minimo orelse v > maximo
  then erro (nome ^ " fora do intervalo [" ^ Int.toString minimo ^
             ", " ^ Int.toString maximo ^ "]: " ^ Int.toString v)
  else v

fun main args =
  case args of
    ["--version"] => print "ARA 367 1.0.0\n"
  | ["demo"] => demo ()
  | ["test"] => testes ()
  | ["grafico"] => grafico ()
  | ["pagina"] => pagina ()
  | ["ajuda"] => ajuda ()
  | ["--help"] => ajuda ()
  | ["sombra"] => cmdSombra ()
  | ["turan", ns, rs] =>
      cmdTuran (faixa (inteiro (ns, "n"), 2, 2000, "n"),
                faixa (inteiro (rs, "r"), 1, 100, "r"))
  | ["mantel", ns] =>
      cmdMantel (faixa (inteiro (ns, "n"), 1, 2000, "n"))
  | ["ekr", ns, ks] =>
      let
        val n = faixa (inteiro (ns, "n"), 1, 1000, "n")
        val k = faixa (inteiro (ks, "k"), 1, 1000, "k")
      in
        if k > n then erro "k nao pode passar de n" else cmdEkr (n, k)
      end
  | ["sperner", ns] =>
      let val n = faixa (inteiro (ns, "n"), 1, 1000, "n")
      in
        (* camada do meio so e listada para n pequeno (soma LYM) *)
        if n <= 12 then cmdSperner n
        else
          print ("Sperner: maior anticadeia em 2^[" ^ Int.toString n ^
                 "] = C(" ^ Int.toString n ^ "," ^
                 Int.toString (n div 2) ^ ") = " ^
                 fmtIntInf (spernerMaximo n) ^ " conjuntos\n")
      end
  | ["caro-wei", nome] => cmdCaroWei nome
  | ["zarankiewicz", ms, ns] =>
      cmdZarankiewicz (faixa (inteiro (ms, "m"), 1, 100, "m"),
                       faixa (inteiro (ns, "n"), 1, 100, "n"))
  | ["kk", ts, ks] =>
      cmdKK (faixa (inteiro (ts, "t"), 0, 100000, "t"),
             faixa (inteiro (ks, "k"), 1, 30, "k"))
  | ["api-turan", ns, rs] =>
      apiTuran (faixa (inteiro (ns, "n"), 2, 2000, "n"),
                faixa (inteiro (rs, "r"), 1, 100, "r"))
  | ["api-ekr", ns, ks] =>
      let
        val n = faixa (inteiro (ns, "n"), 1, 1000, "n")
        val k = faixa (inteiro (ks, "k"), 1, 1000, "k")
      in
        if k > n then erro "k nao pode passar de n" else apiEkr (n, k)
      end
  | ["api-sperner", ns] =>
      apiSperner (faixa (inteiro (ns, "n"), 1, 1000, "n"))
  | ["api-caro-wei", cs] =>
      apiCaroWei (faixa (inteiro (cs, "grafo"), 0, 5, "grafo"))
  | ["api-zarankiewicz", ms, ns] =>
      apiZarankiewicz (faixa (inteiro (ms, "m"), 1, 100, "m"),
                       faixa (inteiro (ns, "n"), 1, 100, "n"))
  | ["api-kk", ts, ks] =>
      apiKK (faixa (inteiro (ts, "t"), 0, 100000, "t"),
             faixa (inteiro (ks, "k"), 1, 30, "k"))
  | _ => (ajuda (); sair OS.Process.failure)

end

val () = Ara367.main (CommandLine.arguments ())
