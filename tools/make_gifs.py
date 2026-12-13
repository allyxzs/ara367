#!/usr/bin/env python3
"""Gera assets/demo.gif e assets/print.png do ARA 367.

O texto exibido é a saída REAL de `./bin/ara367 demo`, capturada na hora;
o terminal é simulado com PIL (padrão da família ARA: 820x460).
Requer MLton (Standard ML) via $SML, ~/sml-ara367 ou PATH, e Pillow.
"""

import os
import subprocess
import sys

from PIL import Image, ImageDraw, ImageFont

RAIZ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LARGURA, ALTURA = 820, 460
CABECALHO = 38
MARGEM = 20
FONTE = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
FONTE_NEGRITO = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono-Bold.ttf"

# papel quadriculado, verde-campo e giz (identidade do ARA 367)
FUNDO = (244, 247, 236)
LINHA_GRADE = (215, 227, 195)
FUNDO_CABECALHO = (29, 77, 43)
TEXTO = (38, 48, 31)
VERDE = (29, 77, 43)
TERRA = (179, 84, 30)
GIZ = (255, 255, 255)


def capturar_demo():
    resultado = subprocess.run(
        [os.path.join(RAIZ, "bin", "ara367"), "demo"],
        cwd=RAIZ,
        env=os.environ.copy(),
        capture_output=True,
        text=True,
        encoding="utf-8",
    )
    if resultado.returncode != 0:
        sys.stderr.write(resultado.stderr)
        raise SystemExit("Erro ao executar ./bin/ara367 demo")
    return resultado.stdout.rstrip("\n").split("\n")


def desenhar(linhas, fonte, fonte_negrito, altura_linha, visiveis):
    imagem = Image.new("RGB", (LARGURA, ALTURA), FUNDO)
    desenho = ImageDraw.Draw(imagem)
    for x in range(0, LARGURA, 20):
        desenho.line([(x, CABECALHO), (x, ALTURA)], fill=LINHA_GRADE)
    for y in range(CABECALHO, ALTURA, 20):
        desenho.line([(0, y), (LARGURA, y)], fill=LINHA_GRADE)
    desenho.rectangle([0, 0, LARGURA, CABECALHO], fill=FUNDO_CABECALHO)
    desenho.rectangle([0, CABECALHO, LARGURA, CABECALHO + 3], fill=TERRA)
    desenho.text(
        (MARGEM, CABECALHO // 2),
        "ara367 — combinatória extremal",
        font=fonte_negrito,
        fill=GIZ,
        anchor="lm",
    )
    desenho.text(
        (LARGURA - MARGEM, CABECALHO // 2),
        "tabela de liga",
        font=fonte,
        fill=(207, 227, 200),
        anchor="rm",
    )
    y = CABECALHO + 14
    for linha in linhas[:visiveis]:
        if linha.startswith("$"):
            cor, usada = VERDE, fonte_negrito
        elif linha.startswith("=="):
            cor, usada = TERRA, fonte_negrito
        elif linha.startswith("ARA 367"):
            cor, usada = VERDE, fonte_negrito
        else:
            cor, usada = TEXTO, fonte
        desenho.text((MARGEM, y), linha, font=usada, fill=cor)
        y += altura_linha
    return imagem


def main():
    linhas_demo = capturar_demo()
    todas = ["$ ./bin/ara367 demo"] + linhas_demo

    tamanho = 14
    fonte = ImageFont.truetype(FONTE, tamanho)
    while tamanho > 10 and max(
        fonte.getlength(linha) for linha in todas
    ) > LARGURA - 2 * MARGEM:
        tamanho -= 1
        fonte = ImageFont.truetype(FONTE, tamanho)
    fonte_negrito = ImageFont.truetype(FONTE_NEGRITO, tamanho)
    altura_linha = tamanho + 5
    visiveis = (ALTURA - CABECALHO - 20) // altura_linha

    print_png = desenhar(todas, fonte, fonte_negrito, altura_linha, visiveis)
    caminho_print = os.path.join(RAIZ, "assets", "print.png")
    print_png.save(caminho_print)

    quadros = []
    total = len(todas)
    passo = 1
    for fim in range(min(visiveis, 10), total + passo, passo):
        fim = min(fim, total)
        inicio = max(0, fim - visiveis)
        quadros.append(
            desenhar(
                todas[inicio:fim], fonte, fonte_negrito, altura_linha, visiveis
            )
        )
        if fim == total:
            break
    caminho_gif = os.path.join(RAIZ, "assets", "demo.gif")
    duracoes = [320] * len(quadros)
    duracoes[-1] = 2000
    quadros = [
        quadro.quantize(colors=8, method=Image.MEDIANCUT, dither=Image.NONE)
        for quadro in quadros
    ]
    quadros[0].save(
        caminho_gif,
        save_all=True,
        append_images=quadros[1:],
        duration=duracoes,
        loop=0,
        optimize=True,
    )
    print(f"assets/print.png e assets/demo.gif gerados ({len(quadros)} quadros, "
          f"{sum(duracoes) / 1000:.1f}s).")


if __name__ == "__main__":
    main()
