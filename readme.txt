Pesquisa financiada pela FAPESP, processo nº 2026/01370-6.

Os caminhos de pastas estão definidos no início de cada script e devem ser
ajustados ao computador de quem for rodar. Os dados do Comex Stat são
baixados por "1. Dados.R". As expectativas do Boletim Focus (exp-focus.xlsx,
imp-focus.xlsx e saldo_focus.xlsx) vêm do Sistema de Expectativas de
Mercado do Banco Central e devem ficar em Dados/Focus/.

Ordem de execução:
1.  1. Dados.R
2.  Comex/01-COMEX-FORECAST-24.ox
3.  Comex/02-COMEX_VAR_NIVEL_TOTAL_FORECAST_24.ox
4.  Comex/03-COMEX_VECM_TOTAL_FORECAST_24.ox
5.  Comex/04-COMEX_STATE_SPACE_TOTAL_FORECAST_24.ox
6.  2. NCM4.R
7.  3. Desempenho.R
8.  4. Dados_Regioes.R
9.  Comex/05-COMEX-FORECAST-24-REGIOES.ox
10. 5. NCM4_Regioes.R
11. 7. Diagnostico.R
12. 6. Desempenho_Regioes.R
13. 8. NCM4_Shrinkage.R
14. 9. Desempenho_Shrinkage.R
15. 10. NCM4_Shrinkage_Regioes.R
16. 11. Desempenho_Shrinkage_Regioes.R
17. 12. NCM4_Shrinkage_Conjunto.R
18. 13. Desempenho_Shrinkage_Conjunto.R
19. 14. Preparar_MCS_SPA.R
20. Comex/06-MCS_SPA.ox
21. Descritivas.R
