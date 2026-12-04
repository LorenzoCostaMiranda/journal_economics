# Manual da Atualização de Dados e Automação — Jornal Econômico do Tocantins (JET)

> **Documento Operacional Oficial da Equipe de Dados**
> **Diretório Raiz do Projeto:** `D:\Journal` (vinculado à pasta de trabalho do projeto)
> **Orquestrador Mestre:** `scripts/atualizar_sistema_completo.R` e `scripts/render_site.ps1`

---

## 1. Visão Geral da Arquitetura de Dados do JET

O ecossistema de dados do **Jornal Econômico do Tocantins (JET)** foi desenhado para operar com **máxima automação, reprodutibilidade e tolerância a falhas**. Todo o fluxo de dados alimenta simultaneamente quatro módulos do portal:

1. **Painel Agropecuário (`agro.qmd` $\rightarrow$ `agro.html`)**: 9 abas temáticas consolidadas em `dados/painel_agro_dados.rds` e `dados/mercados_agro.json`.
2. **Banco de Dados Agropecuários (`index.qmd#banco-de-dados`)**: 9 pesquisas históricas completas desde o primeiro período disponível, com download individual em **Excel (`.xlsx`)**, **Relatório Estatístico Descritivo (`.pdf`)** e **Base R (`.rds`)** em `banco_dados/`.
3. **Painel Tocantins (`index.qmd#painel` $\rightarrow$ `index.html`)**: 8 abas macroeconômicas estaduais (Visão Geral, PIB, Mercado de Trabalho, Comércio Exterior, Arrecadação Estadual, Dinâmica Empresarial, Finanças Nacionais e IPER-TO).
4. **Série de Boletins Analíticos (`boletins.qmd` $\rightarrow$ `boletins.html`)**: geração automática dos gráficos e compilação dos PDFs widescreen `16:9` (**`FLASH`**, **`ZOOM`** e **`FORECAST`**) em `boletins/publicados/`.
5. **Feed Editorial em Formato Revista (`news.qmd` $\rightarrow$ `news.html`)**: compilação automática das matérias de `feed/postagens/*.txt` nos **10 layouts modulares** com fotos de `feed/imagens/`.

---

## 2. Como Atualizar Todo o Sistema com Um Único Comando

Para atualizar todas as bases automatizadas, regerar os arquivos Excel e PDF do Banco de Dados, recalcular o registro de sinalizadores de 7 dias, recompilar os 3 boletins (`FLASH`, `ZOOM`, `FORECAST`) e renderizar o site HTML completo:

### Opção A — Via PowerShell (Atualiza Dados + Renderiza HTMLs)
Abra o PowerShell na pasta `D:\Journal` e execute:

```powershell
.\scripts\render_site.ps1
```

### Opção B — Via R / RStudio (Apenas Pipeline de Dados e PDFs)
No console do R ou terminal:

```powershell
& "C:\Program Files\R\R-4.4.1\bin\Rscript.exe" scripts/atualizar_sistema_completo.R
```

Em seguida, renderize os painéis alterados:

```powershell
& "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render agro.qmd
& "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render news.qmd
& "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render boletins.qmd
& "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render index.qmd
```

---

## 3. Mapa Completo das Bases de Dados: O que é 100% Automático vs. O que Exige Arquivo Manual

Para que a equipe tenha total segurança sobre o que o código busca sozinho na internet e o que depende de intervenção humana prévia (baixar arquivo de órgão estadual/federal e salvar na pasta `dados/brutos/`), consulte a classificação abaixo.

### 3.1. GRUPO A — Bases 100% Automatizadas por Código (Zero Intervenção Humana)

Todas as bases abaixo são consultadas, baixadas e incrementadas **automaticamente** pelos scripts `scripts/extrair_banco_pesquisas_agro.R` e `scripts/extrair_painel_agro_dados.R`. **Regra Incremental:** o script verifica qual é o último ano/trimestre/mês salvo no `.rds` local e baixa da API apenas os períodos novos. Se a API do governo estiver temporariamente fora do ar, o sistema preserva o cache `.rds` anterior sem quebrar a atualização.

| Sigla / Base | Fonte / API Oficial |Tabela / Endpoint | Periodicidade | Arquivo Local Gerado |
| :--- | :--- | :--- | :--- | :--- |
| **1. PAM** | IBGE — API SIDRA | Tabela `5457` (UF `17` e 139 Municípios) | Anual (1989–atual) | `banco_dados/rds/pam_tocantins.rds` |
| **2. PPM** | IBGE — API SIDRA | Tabelas `3939` (Rebanhos), `74` (Leite/Ordenha), `94` (Ovos/Mel) e `3940` (Aquicultura) | Anual (1989–atual) | `banco_dados/rds/ppm_tocantins.rds` |
| **3. LSPA** | IBGE — API SIDRA | Tabela `6588` (Acompanhamento Mensal da Safra UF `17`) | Mensal (2006–atual) | `banco_dados/rds/lspa_tocantins.rds` |
| **4. CONAB** | Portal de Informações Agropecuárias CONAB | `SerieHistoricaGraos.txt` filtrado para `UF == "TO"` | Por Ano-Safra (1987/88–atual) | `banco_dados/rds/conab_tocantins.rds` |
| **5. PTL** | IBGE — API SIDRA | Tabela `1086` (Pesquisa Trimestral do Leite UF `17`) | Trimestral (1997–atual) | `banco_dados/rds/ptl_tocantins.rds` |
| **6. ABATE** | IBGE — API SIDRA | Tabelas `1092` (Bovinos), `1093` (Suínos) e `1094` (Frangos) | Trimestral (1997–atual) | `banco_dados/rds/abate_tocantins.rds` |
| **7. POG** | IBGE — API SIDRA | Tabela `915` (Produção Trimestral de Ovos de Galinha UF `17`) | Trimestral | `banco_dados/rds/pog_tocantins.rds` |
| **8. PEVS** | IBGE — API SIDRA | Tabelas `289` (Extração Vegetal), `291` (Silvicultura) e `5930` (Área Florestal) | Anual (1989–atual) | `banco_dados/rds/pevs_tocantins.rds` |
| **9. Comex Stat** | MDIC / SECEX — API Comex Stat | `api-comexstat.mdic.gov.br` (SH4 $\times$ País $\times$ Município) | Mensal (1997–atual) | `banco_dados/rds/comex_agro_tocantins.rds` e `dados/comex_stat_cache.rds` |
| **10. Queimadas** | INPE — Portal BDQueimadas | `data.inpe.br` (Histórico Mensal TO, Diário, Estados e Municípios) | Diária / Mensal (1998–atual) | `dados/brutos/queimadas_clima_to_cache.rds` |
| **11. Clima Agro** | Open-Meteo ERA5 & Forecast | Histórico e previsão 7 dias nos 8 polos agrícolas do TO | Diária | `dados/brutos/queimadas_clima_to_cache.rds` |
| **12. Mercados Agro** | Yahoo Finance (CBOT/CME/ICE) + AwesomeAPI | Futuros em USD convertidos para R$ nas unidades locais (`sc 60kg`, `@ 15kg`, `tonelada`) + `USD/BRL` e `CNY/BRL` | Tempo Real (30s no navegador + snapshot no build) | `dados/mercados_agro.json` |
| **13. Malha IBGE** | IBGE — API de Malhas v3 | GeoJSON oficial dos 139 municípios do Tocantins (`codarea` 7 dígitos) | Anual | `dados/brutos/tocantins_municipios.geojson` |

---

### 3.2. GRUPO B — Bases Semi-Automatizadas (Exigem Download Humano e Colocação em Pasta)

Alguns órgãos estaduais (como a **SEPLAN-TO** e a **SEFAZ-TO**) ou bases de microdados brutos de grande porte não possuem API REST direta ou exigem download manual de planilha/arquivo compactado quando sai uma nova divulgação. Veja abaixo **exatamente onde baixar, qual nome dar ao arquivo e em qual pasta colar**:

#### 1. PIB Trimestral do Tocantins (SEPLAN-TO) — *Painel Tocantins*
* **Por que não é 100% via API?** A Secretaria do Planejamento e Orçamento do Tocantins (SEPLAN-TO) divulga o PIB Trimestral Estadual em boletim PDF/planilha própria no portal institucional, sem endpoint no SIDRA/IBGE.
* **Passo a passo humano:**
  1. Acesse o portal da SEPLAN-TO ([seplan.to.gov.br](https://www.to.gov.br/seplan)) na seção de *Contas Regionais / PIB Trimestral*.
  2. Baixe a planilha da série trimestral ou atualize os valores do último trimestre na planilha local:
     `D:\Journal\dados\brutos\pib_trimestral_seplan.xlsx` (ou diretamente no cache `D:\Journal\dados\pib_to_seplan.rds`).
  3. Atualize a data de referência `"pib_tri"` em `dados/registro_atualizacoes.json` (formato `"DD/MM/AAAA"`) para acionar o selo `"!"` de informação nova por 7 dias no Painel Tocantins.

#### 2. Arrecadação Estadual Mensal (SEFAZ-TO / CONFAZ / SICONFI) — *Painel Tocantins*
* **Como funciona:** O sistema consulta o SICONFI/Tesouro Nacional (RREO Bimestral) e o CONFAZ. Caso a SEFAZ-TO publique um boletim mensal de arrecadação de ICMS/IPVA/ITCD antes da consolidação no SICONFI:
* **Passo a passo humano:**
  1. Salve a planilha atualizada da SEFAZ-TO na pasta:
     `D:\Journal\dados\brutos\sefaz_arrecadacao_to.xlsx`
  2. Atualize a data `"sefaz"` em `dados/registro_atualizacoes.json`.

#### 3. Microdados do Novo CAGED e da RAIS (MTE — Ministério do Trabalho e Emprego)
* **Como funciona:** O script `scripts/extrair_painel_agro_dados.R` processa a base `dados/novo_caged_to_base.rds` e `dados/rais_to_base.rds` filtrando a **Seção A da CNAE 2.0** (`Divisões 01, 02 e 03`) para o Painel Agropecuário e todas as seções para o Painel Tocantins.
* **Quando sai um novo mês do Novo CAGED ou novo ano da RAIS:**
  1. O script do CAGED tenta baixar o arquivo `.7z` da competência nova no FTP do MTE (`ftp://ftp.mtps.gov.br/pdet/microdados/NOVO%20CAGED/`).
  2. Caso o FTP governamental bloqueie conexões automatizadas na rede local, baixe manualmente o arquivo `CAGEDMOVAAAAMM.7z` do portal do MTE, coloque na pasta:
     `D:\Journal\dados\tmp_microdados\`
  3. Execute o atualizador para incorporar a nova competência em `dados/novo_caged_to_base.rds` e atualizar `"caged"` em `dados/registro_atualizacoes.json`.

#### 4. Base de Empresas Ativas e Aberturas/Baixas (Receita Federal / Mapa de Empresas SERPRO)
* **Como funciona:** O módulo empresarial lê `dados/cnpj_agro_secao_a.rds` (Painel Agropecuário — CNAE Seção A) e `dados/cnpj_to_resumo.rds` (Painel Tocantins).
* **Caso deseje atualizar a partir de nova extração de Dados Abertos da Receita Federal:**
  1. Coloque os arquivos CSV/ZIP de estabelecimentos filtrados para `UF == "TO"` em:
     `D:\Journal\dados\brutos\receita_cnpj\`
  2. Execute `Rscript scripts/extrair_painel_agro_dados.R` e atualize as chaves `"cnpj"` e `"mapa_empr"` em `dados/registro_atualizacoes.json`.

---

## 4. Como Funciona o Sinalizador de "Informação Nova" (7 Dias) e a Data Tímida nas ValueBoxes

Ambos os painéis (**Painel Agropecuário** e **Painel Tocantins**) utilizam o mesmo sistema visual unificado controlado pelo arquivo **`D:\Journal\dados\registro_atualizacoes.rds`** (e seu espelho editável em texto **`D:\Journal\dados\registro_atualizacoes.json`**):

1. **Data Tímida Permanente nas Caixas (`.vb-data-atualizado`)**:
   - **Todas as ValueBoxes** de ambos os painéis exibem permanentemente no rodapé interno a data da última atualização daquela base (ex.: `Atualizado: 25/11/2026`), em fonte discreta (`8.2px`, opacidade `44%`), garantindo transparência metodológica sem competir visualmente com o número principal da caixa.
2. **Sinalizador Vermelho-Coral `"!"` de Informação Nova (`.atualizado`)**:
   - Sempre que a diferença entre a data atual (`Sys.Date()`) e a data registrada para aquela pesquisa em `dados/registro_atualizacoes.rds` for **menor ou igual a 7 dias** (`0 a 7 dias`), a ValueBox e o Card do gráfico recebem automaticamente a classe `.atualizado`, exibindo o selo circular `"!"` (`#d85c5c`) no canto superior direito.
   - **Desaparecimento Automático:** Passados **7 dias** da data de atualização, o selo `"!"` desaparece sozinho sem necessidade de editar código, permanecendo apenas a data tímida no rodapé da ValueBox.

### Como alterar manualmente a data de atualização de qualquer pesquisa
Basta abrir o arquivo `D:\Journal\dados\registro_atualizacoes.json` em qualquer editor de texto (Bloco de Notas, VS Code ou RStudio), alterar a data da pesquisa desejada para o dia em que o dado foi atualizado (`"DD/MM/AAAA"`) e rodar `.\scripts\render_site.ps1`:

```json
{
  "conab": "25/11/2026",
  "lspa": "25/11/2026",
  "pam": "18/09/2026",
  "pevs": "25/09/2026",
  "ppm": "25/09/2026",
  "abate": "25/11/2026",
  "ptl": "25/11/2026",
  "pog": "25/11/2026",
  "comex": "25/11/2026",
  "caged": "05/11/2026",
  "rais": "15/09/2026",
  "cnpj": "21/10/2026",
  "mapa_empr": "12/11/2026",
  "queimadas": "25/11/2026",
  "clima": "25/11/2026",
  "mercados": "25/11/2026",
  "icex_agro": "25/11/2026",
  "pib_tri": "18/03/2026",
  "pib_br": "03/09/2026",
  "pnad": "15/11/2026",
  "sefaz": "12/04/2026",
  "iper": "18/11/2026"
}
```

---

## 5. Estrutura de Pastas de Dados e Scripts

```text
D:\Journal\
├── banco_dados\
│   ├── rds\                 # 9 bases históricas completas em R (.rds): PAM, PPM, LSPA, CONAB, PTL, ABATE, POG, PEVS, Comex
│   ├── excel\               # 9 planilhas Excel (.xlsx) padronizadas com Guia, Descritiva, Série UF e Municípios
│   ├── pdf\                 # 9 relatórios de Estatística Descritiva (.pdf) compilados via LaTeX
│   └── catalogo_banco_agro.json
├── dados\
│   ├── brutos\              # Pasta para colocar arquivos baixados manualmente (SEPLAN, SEFAZ, GeoJSON, caches)
│   ├── painel_agro_dados.rds
│   ├── mercados_agro.json
│   ├── registro_atualizacoes.rds
│   └── registro_atualizacoes.json
└── scripts\
    ├── atualizar_sistema_completo.R   # Orquestrador mestre (roda todas as etapas em sequência segura)
    ├── extrair_banco_pesquisas_agro.R # Extrator incremental das 9 pesquisas (SIDRA, CONAB, MDIC)
    ├── gerar_publicacoes_banco_agro.R # Gerador dos 9 arquivos Excel e 9 PDFs descritivos do Banco de Dados
    ├── extrair_painel_agro_dados.R    # Consolidador das 9 abas do Painel Agropecuário + registro de 7 dias
    ├── gerar_painel_agro_qmd.R        # Construtor do código-fonte de agro.qmd
    ├── compilar_boletins_jet.R        # Compilador dos boletins 16:9 FLASH, ZOOM e FORECAST
    └── render_site.ps1                # Script PowerShell de atualização + renderização Quarto
```
