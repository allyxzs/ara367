#!/usr/bin/env python3
"""Despachante web do ARA 367 (só 127.0.0.1): o núcleo em Standard ML
não usa sockets; página, gráfico e API são calculados pelo núcleo
(bin/ara367), aqui só validamos parâmetros e entregamos respostas."""
import os, subprocess, sys
from http.server import BaseHTTPRequestHandler, HTTPServer
from urllib.parse import urlparse, parse_qs

RAIZ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# rota -> (comando, [(parâmetro, padrão, mínimo, máximo)], tipo)
ROTAS = {
    "/": ("pagina", [], "text/html; charset=utf-8"),
    "/api/grafico.svg": ("grafico", [], "image/svg+xml; charset=utf-8"),
    "/api/turan": ("api-turan",
                   [("n", 10, 2, 2000), ("r", 3, 1, 100)],
                   "application/json; charset=utf-8"),
    "/api/ekr": ("api-ekr",
                 [("n", 7, 1, 1000), ("k", 3, 1, 1000)],
                 "application/json; charset=utf-8"),
    "/api/sperner": ("api-sperner",
                     [("n", 10, 1, 1000)],
                     "application/json; charset=utf-8"),
    "/api/caro-wei": ("api-caro-wei",
                      [("grafo", 0, 0, 5)],
                      "application/json; charset=utf-8"),
    "/api/zarankiewicz": ("api-zarankiewicz",
                          [("m", 4, 1, 100), ("n", 4, 1, 100)],
                          "application/json; charset=utf-8"),
    "/api/kk": ("api-kk",
                [("t", 20, 0, 100000), ("k", 3, 1, 30)],
                "application/json; charset=utf-8"),
}


def nucleo(*args):
    r = subprocess.run([os.path.join(RAIZ, "bin", "ara367"), *args],
                       capture_output=True, text=True, encoding="utf-8")
    return r.stdout


class Tabela(BaseHTTPRequestHandler):
    def responder(self, codigo, tipo, corpo):
        dados = corpo.encode("utf-8")
        self.send_response(codigo)
        self.send_header("Content-Type", tipo)
        self.send_header("Content-Length", str(len(dados)))
        self.end_headers()
        self.wfile.write(dados)

    def erro(self, codigo, mensagem):
        self.responder(codigo, "application/json; charset=utf-8",
                       '{"erro":"%s"}\n' % mensagem)

    def do_GET(self):
        url = urlparse(self.path)
        if url.path not in ROTAS:
            return self.erro(404, "rota não encontrada: " + url.path)
        comando, params, tipo = ROTAS[url.path]
        qs = parse_qs(url.query)
        args = []
        valores = {}
        for nome, padrao, minimo, maximo in params:
            bruto = qs.get(nome, [None])[0]
            try:
                valor = padrao if bruto is None else int(bruto)
            except ValueError:
                valor = None
            if valor is None or not (minimo <= valor <= maximo):
                return self.erro(
                    400, "parâmetro %s fora do intervalo [%s, %s]"
                    % (nome, minimo, maximo))
            valores[nome] = valor
            args.append(str(valor))
        # regra cruzada: em EKR, k não pode passar de n
        if url.path == "/api/ekr" and valores["k"] > valores["n"]:
            return self.erro(400, "parâmetro k não pode passar de n")
        self.responder(200, tipo, nucleo(comando, *args))

    def nao_get(self):
        self.erro(405, "método não permitido")

    do_POST = do_PUT = do_DELETE = do_PATCH = nao_get

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    porta = int(sys.argv[1]) if len(sys.argv) > 1 else 3670
    print("ARA 367 ouvindo em http://127.0.0.1:%d/ (Ctrl+C para parar)" % porta,
          flush=True)
    HTTPServer(("127.0.0.1", porta), Tabela).serve_forever()
