#include <oxstd.oxh>
#import <packages/PcGive/pcgive>

main()
{
    println("\n========================================================");
    println(" VAR EM NIVEIS COM TENDENCIA - (24 MESES A FRENTE)");
    println("========================================================");

    decl sArquivoDat = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/BALANCA_TOTAL_COINTEGRACAO.dat";
    decl sPastaResultados = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VAR_NIVEL/";

    decl dbRaw = new PcGive();

    if (dbRaw.Load(sArquivoDat) == <>) {
        println("ERRO: Nao carregou o arquivo DAT.");
        return;
    }

    decl vExp = dbRaw.GetVar("EXP_TOTAL");
    if (vExp == <>) vExp = dbRaw.GetVar("Var001");

    decl vImp = dbRaw.GetVar("IMP_TOTAL");
    if (vImp == <>) vImp = dbRaw.GetVar("Var002");

    if (vExp == <> || vImp == <>) {
        println("ERRO: Variaveis EXP_TOTAL/IMP_TOTAL nao encontradas.");
        return;
    }

    // Mantem apenas 1997m1 ate 2025m12: 29 anos * 12 = 348 observacoes
    decl iObsUse = 348;
    vExp = vExp[0:iObsUse-1][];
    vImp = vImp[0:iObsUse-1][];

    // Protecao contra log(0) ou log negativo
    vExp = (vExp .<= 0) .* 0.00000001 + (vExp .> 0) .* vExp;
    vImp = (vImp .<= 0) .* 0.00000001 + (vImp .> 0) .* vImp;

    // Base mensal datada ate 2025m12
    decl dbClean = new PcGive();
    dbClean.Create(12, 1997, 1, 2025, 12);
    dbClean.Append(log(vExp), "L_EXP");
    dbClean.Append(log(vImp), "L_IMP");

    // Tendencia deterministica
    decl mTrend = range(1, iObsUse)';
    dbClean.Append(mTrend, "Trend_Custom");

    decl sArquivoTemp = "C:/Windows/Temp/BALANCA_TOTAL_VAR_LIMPA.in7";
    dbClean.SaveIn7(sArquivoTemp);

    delete dbRaw;
    delete dbClean;

    decl mMatriz_Exp = 0, mMatriz_Imp = 0;
    decl ano, mes;

    decl ano_inicio = 2000, mes_inicio = 12;
    decl ano_fim = 2025, mes_fim = 12;
    decl h = 24;

    println(">> Iniciando loop de previsoes para h=24.\n");
    oxprintlevel(-1);

    for (ano = ano_inicio; ano <= ano_fim; ano++) {
        for (mes = 1; mes <= 12; mes++) {

            if (ano == ano_inicio && mes < mes_inicio) continue;
            if (ano == ano_fim && mes > mes_fim) break;

            decl model = new PcGive();

            if (model.Load(sArquivoTemp) == <>) {
                oxprintlevel(1);
                print("\nERRO: Nao carregou a base temporaria.\n");
                return;
            }

            model.SetModelClass("SYSTEM");
            model.Deterministic(3);
            model.DeSelect();

            // VAR(2) em log-niveis
            model.Select("Y", {"L_EXP", 0, 0});
            model.Select("Y", {"L_IMP", 0, 0});

            model.Select("X", {"L_EXP", 1, 2});
            model.Select("X", {"L_IMP", 1, 2});

            // Constante e tendencia deterministica irrestritas
            model.Select("U", {"Constant", 0, 0});
            model.Select("U", {"Trend_Custom", 0, 0});

            model.SetSelSample(1997, 1, ano, mes);
            model.SetMethod("OLS");
            model.SetForecasts(h, TRUE);

            if (model.Estimate()) {
                decl mForc = model.Forecast(h);

                if (isarray(mForc) && rows(mForc[0]) == h) {
                    decl mVar_T = mForc[0]';

                    decl prev_exp = mVar_T[0][];
                    decl prev_imp = mVar_T[1][];

                    decl linha_exp = ano ~ mes ~ prev_exp;
                    decl linha_imp = ano ~ mes ~ prev_imp;

                    if (mMatriz_Exp == 0) {
                        mMatriz_Exp = linha_exp;
                        mMatriz_Imp = linha_imp;
                    } else {
                        mMatriz_Exp = mMatriz_Exp | linha_exp;
                        mMatriz_Imp = mMatriz_Imp | linha_imp;
                    }
                } else {
                    oxprintlevel(1);
                    print("\nAVISO: Forecast invalido em ", ano, "/", mes, "\n");
                    oxprintlevel(-1);
                }
            } else {
                oxprintlevel(1);
                print("\nAVISO: Falha na estimacao em ", ano, "/", mes, "\n");
                oxprintlevel(-1);
            }

            oxprintlevel(1);
            print("Processado: ", ano, "-", mes, " (Linhas acumuladas: ", rows(mMatriz_Exp), ") \r");
            oxprintlevel(-1);

            delete model;
        }
    }

    oxprintlevel(1);

    decl caminhoExp = sPastaResultados + "TOTAL_VAR_NIVEL_EXP.csv";
    decl caminhoImp = sPastaResultados + "TOTAL_VAR_NIVEL_IMP.csv";

    savemat(caminhoExp, mMatriz_Exp);
    savemat(caminhoImp, mMatriz_Imp);

    println("\nResultados salvos em:");
    println("1. ", caminhoExp);
    println("2. ", caminhoImp);
}