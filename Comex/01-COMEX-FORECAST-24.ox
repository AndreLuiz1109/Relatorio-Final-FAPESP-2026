#include <oxstd.oxh>
#import <packages/PcGive/pcgive>

// ==============================================================================
// FUNCAO PRINCIPAL: Roda a Janela Expansiva
// ==============================================================================
EstimarNivel(const sArquivoDat, const sPastaBaseSaida, const sNivel)
{
    println("\n========================================================");
    println(" INICIANDO NÍVEL: ", sNivel);
    println(" Preparando dados na memoria...");
    
    // 1. CARREGAMENTO DOS DADOS
    decl dbMaster = new PcGive();
    if (dbMaster.Load(sArquivoDat) == <>) {
        println("ERRO: Nao foi possivel carregar ", sArquivoDat);
        return;
    }
    
    decl asNomes = dbMaster.GetAllNames();
    decl iNumVars = sizerc(asNomes);
   // Pega a primeira variavel e conta quantas linhas (meses) ela tem
    decl mTemp = dbMaster.GetVar(asNomes[0]);
    decl iObs = rows(mTemp);

    //  RECONSTRUCAO DA BASE COM CALENDARIO FORCADO
    decl dbDated = new PcGive();
    decl iAnoFim = 1997 + floor((iObs - 1) / 12);
    decl iMesFim = (iObs - 1) - 12 * floor((iObs - 1) / 12) + 1;
    
    // Base mensal datada de 1997m1 a 2025m12
    dbDated.Create(12, 1997, 1, iAnoFim, iMesFim);
    
    decl v, m, h;

    // Copia as colunas para a base datada e aplica o DLog
    for (v = 0; v < iNumVars; v++) {
        decl sVarOriginal = asNomes[v];
        decl mY = dbMaster.GetVar(sVarOriginal);
        
        // Salva a variavel na nova base com calendario
        dbDated.Append(mY, sVarOriginal);

        // Transformacao DLog
        mY = (mY .<= 0) .* 0.00000001 + (mY .> 0) .* mY; 
        dbDated.Append(diff0(log(mY), 1), "DLog_" + sVarOriginal);
    }

    // Salva a copia binaria DATADA
    decl sArquivoTemp = "C:\\Windows\\Temp\\BaseOtimizada_" + sNivel + ".in7";
    dbDated.SaveIn7(sArquivoTemp);
    
    delete dbDated;
    delete dbMaster; // Libera a memoria

    println(" Dados cronologicos ajustados. Iniciando previsoes em paralelo...");
    println("========================================================");

    // 2. Configuracao dos Modelos Concorrentes
    // {nome, Autometrics on/off, p-valor alvo, saturacao (none = sem IIS)}
    decl asModelos = {
        {"AR12_Puro", "off", 0.01, "none"},
        {"Autometrics_No_IIS", "on", 0.01, "none"}
    };

    // 3. Configuracao do Tempo (Janela Expansiva)
    decl iAnoTreinoFim = 2000, iMesTreinoFim = 12; // Primeira janela termina em 2000m12
    decl iAnoMax = 2025, iMesMax = 12;             // Vai avancando ate 2025m12
    decl iH = 24;                                  // Horizonte de previsao: 24 meses

    // Silencia o console durante o loop
    oxprintlevel(-1); 

    // Loop do Tempo: Avanca mes a mes
    while (iAnoTreinoFim < iAnoMax || (iAnoTreinoFim == iAnoMax && iMesTreinoFim <= iMesMax)) 
    {
        // Loop dos Modelos (AR12 e Autometrics)
        for (m = 0; m < 2; m++) 
        {
            decl sNomeModelo = asModelos[m][0];
            decl sAutoStatus = asModelos[m][1];
            decl dPValor     = asModelos[m][2];
            decl sInd        = asModelos[m][3];
            
            decl mPrevisaoPasso = nans(iH, iNumVars);

            // Loop paralelo: cada variavel (no da arvore) em um nucleo
            parallel for (v = 0; v < iNumVars; v++) 
            {
                decl sVarOriginal = asNomes[v];
                decl sVarDLog = "DLog_" + sVarOriginal;

                decl model = new PcGive();
                // Carrega a base binaria gravada acima
                model.Load(sArquivoTemp);

                // GUM: DLog com 12 defasagens, constante e dummies sazonais
                model.Deterministic(3); 
                model.DeSelect();
                
                model.Select("Y", {sVarDLog, 0, 0});
                model.Select("U", {"Constant", 0, 0});
                model.Select("X", {sVarDLog, 1, 12});
                model.Select("X", {"CSeasonal", 0, 10});

                // Fim da janela de estimacao
                model.SetSelSample(-1, -1, iAnoTreinoFim, iMesTreinoFim);
                model.SetForecasts(0, TRUE);
                model.SetMethod("OLS");

                if (sAutoStatus == "on") {
                    model.Autometrics(dPValor, sInd, 0);
                }

                // Estima e Preve
                model.Estimate();
                decl mForc = model.Forecast(iH);
                mForc = mForc[0]; 

                // Se a previsao falhar (NaN), usa DLog zero (nivel constante)
                if (mForc[0][0] == .NaN) {
                    mForc = zeros(iH, 1);
                }

                // Salva o resultado na coluna correspondente da matriz
                mPrevisaoPasso[][v] = mForc;
                delete model;
            }

            // Exportacao da matriz de previsoes para este mes/ano
            decl sPastaDestino = sPastaBaseSaida + sNivel + "\\" + sNomeModelo + "\\";
            decl sNomeArquivo = sPastaDestino + "Prev_" + sprint(iAnoTreinoFim) + "_" + sprint(iMesTreinoFim) + ".csv";
            savemat(sNomeArquivo, mPrevisaoPasso, asNomes);
        }

        // Progresso no console
        oxprintlevel(0);
        println(">>> Concluido: Janela terminando em ", iAnoTreinoFim, " M ", iMesTreinoFim);
        oxprintlevel(-1);

        // Avanca 1 mes na linha do tempo
        iMesTreinoFim++;
        if (iMesTreinoFim > 12) {
            iMesTreinoFim = 1;
            iAnoTreinoFim++;
        }
    }
    
    // Reativa a saida no console
    oxprintlevel(0); 
}

// ==============================================================================
// FUNCAO MAIN 
// ==============================================================================
main()
{
    decl time = timer();
    
    oxprintlevel(0); 

    // CAMINHOS DE ORIGEM (DADOS)
    decl sPastaExp = "C:\\Users\\andre\\Documents\\FGV\\2026\\2026.1\\Monografia I\\Dados\\Exportação\\";
    decl sPastaImp = "C:\\Users\\andre\\Documents\\FGV\\2026\\2026.1\\Monografia I\\Dados\\Importação\\";
    
    // CAMINHO DE DESTINO (RESULTADOS)
    decl sPastaResultados = "C:\\Users\\andre\\Documents\\FGV\\2026\\2026.1\\Monografia I\\Forecasts 24\\";

   println("\n========================================================");
    println(" INICIANDO BATERIA DE EXPORTACOES");
    println("========================================================");
    EstimarNivel(sPastaExp + "EXP_NCM_1.dat", sPastaResultados, "EXP_NCM1");
    EstimarNivel(sPastaExp + "EXP_NCM_2.dat", sPastaResultados, "EXP_NCM2");
    // NCM3 e NCM4 sao estimados, mas nao entram no trabalho
    EstimarNivel(sPastaExp + "EXP_NCM_3.dat", sPastaResultados, "EXP_NCM3");
    EstimarNivel(sPastaExp + "EXP_NCM_4.dat", sPastaResultados, "EXP_NCM4");

    println("\n========================================================");
    println(" INICIANDO BATERIA DE IMPORTACOES");
    println("========================================================");
    EstimarNivel(sPastaImp + "IMP_NCM_1.dat", sPastaResultados, "IMP_NCM1");
    EstimarNivel(sPastaImp + "IMP_NCM_2.dat", sPastaResultados, "IMP_NCM2");
    // NCM3 e NCM4 sao estimados, mas nao entram no trabalho
    EstimarNivel(sPastaImp + "IMP_NCM_3.dat", sPastaResultados, "IMP_NCM3");
    EstimarNivel(sPastaImp + "IMP_NCM_4.dat", sPastaResultados, "IMP_NCM4");

    println("\n========================================================");
    println(" TEMPO TOTAL DE EXECUCAO: ", timespan(time));
    println("========================================================");
}