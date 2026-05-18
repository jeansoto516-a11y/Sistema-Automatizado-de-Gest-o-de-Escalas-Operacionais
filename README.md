# 📂 Busca e Remoção Automática em Escalas (R)

Script em **R** desenvolvido para localizar e remover automaticamente operadores em arquivos de escala (`.xlsx`, `.xls` e `.csv`) dentro de diretórios organizados por **ano/mês**.

Ideal para operações que trabalham com grandes volumes de escalas e precisam agilizar exclusões manuais.

---

## 🚀 Funcionalidades

* Busca automática por termo (NC do operador)
* Varredura recursiva em subpastas
* Compatível com:

  * `.xlsx`
  * `.xls`
  * `.csv`
* Identifica:

  * arquivo
  * aba
  * linha encontrada
* Permite exclusão múltipla de registros
* Evita sobrescrita incorreta agrupando alterações por arquivo
* Processo interativo via terminal

---


# ⚙️ Configuração Inicial

Altere sempre:

```r
ano <- "2026"
mes <- "01"
```

E informe o termo de busca:

```r
termo_busca <- "123456"
```

> Recomenda-se utilizar o NC do operador.

---

# 📦 Pacotes Utilizados

O script instala automaticamente caso não existam:

```r
readxl
tools
writexl
```

---

# ▶️ Como Executar

1. Abra o RStudio
2. Cole o script
3. Ajuste:

   * Ano
   * Mês
   * Termo de busca
4. Execute

---

# 🔎 Exemplo de Retorno

```txt
TERMO ENCONTRADO:

1 - Arquivo: escala_01.xlsx | Aba: OPERADORES | Linha: 15
2 - Arquivo: escala_02.xlsx | Aba: ATIVOS | Linha: 42
```

---

# ❌ Exclusão de Linhas

Para remover registros:

```txt
Digite os números para excluir:
1;2;5
```

Para sair:

```txt
sair
```

---

# 🧠 Regras Importantes

## Sempre selecionar:

* O primeiro número exibido na busca

## Para múltiplas exclusões:

* Separar utilizando `;`

Exemplo:

```txt
1;3;7
```

---

# 🛡️ Tratamento de Erros

O script possui tratamento para:

* arquivos corrompidos
* erros de leitura
* formatos inválidos

Exemplo:

```txt
Erro ao ler: arquivo.xlsx
```

---

# 📌 Observações

* O script sobrescreve os arquivos após remover as linhas.
* Recomenda-se manter backup das bases antes da execução.
* O filtro atual busca apenas arquivos iniciados por:

```txt
ESCALA
```

Trecho responsável:

```r
grepl("^ESCALA", basename(arquivos), ignore.case = TRUE)
```

---

# 👨‍💻 Autor

Desenvolvido por:

**Jean Soto**
📧 jeansoto516@gmail.com

---

# 📄 Licença

Uso interno / corporativo.
