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
