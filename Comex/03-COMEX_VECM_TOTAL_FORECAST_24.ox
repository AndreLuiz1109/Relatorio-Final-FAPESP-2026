#include <oxstd.oxh>
#import <packages/PcGive/pcgive>

main()
{
    println("\n========================================================");
    println(" VECM BIVARIADO - RESTRICAO DE COINTEGRACAO (h=24)");
    println(" SAIDA EM LOG-NIVEL");
    println("========================================================");

    decl sArquivoDat = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/BALANCA_TOTAL_COINTEGRACAO.dat";
    decl sPastaResultados = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/VECM_TOTAL/";

    decl dbRaw = new PcGive();
    if (dbRaw.Load(sArquivoDat) == <>) {
        println("ERRO: Nao carregou o arquivo DAT."); return;
    }

    decl vExp = dbRaw.GetVar("EXP_TOTAL");
    if (vExp == <>) vExp = dbRaw.GetVar("Var001");

    decl vImp = dbRaw.GetVar("IMP_TOTAL");
    if (vImp == <>) vImp = dbRaw.GetVar("Var002");

    decl iObsUse = 348;
    vExp = vExp[0:iObsUse-1][];
    vImp = vImp[0:iObsUse-1][];

    vExp = (vExp .<= 0) .* 0.00000001 + (vExp .> 0) .* vExp;
    vImp = (vImp .<= 0) .* 0.00000001 + (vImp .> 0) .* vImp;

    decl dbClean = new PcGive();
    dbClean.Create(12, 1997, 1, 2025, 12);
    dbClean.Append(log(vExp), "L_EXP");
    dbClean.Append(log(vImp), "L_IMP");

    decl sArquivoTemp = "C:/Windows/Temp/BALANCA_VECM_LIMPA.in7";
    dbClean.SaveIn7(sArquivoTemp);
    delete dbRaw; delete dbClean;

    decl mMatriz_Exp = 0, mMatriz_Imp = 0;
    decl ano, mes;
    decl ano_inicio = 2000, mes_inicio = 12;
    decl ano_fim = 2025, mes_fim = 12;
    decl h = 24;

    println(">> Iniciando loop expansivo (VECM) \n");
    oxprintlevel(-1);

    for (ano = ano_inicio; ano <= ano_fim; ano++) {
        for (mes = 1; mes <= 12; mes++) {
            if (ano == ano_inicio && mes < mes_inicio) continue;
            if (ano == ano_fim && mes > mes_fim) break;

            decl model = new PcGive();
            model.Load(sArquivoTemp);
            model.Deterministic(3);

            // Log-niveis com 2 defasagens, constante e dummies sazonais
            model.Select("Y", {"L_EXP", 0, 0});
            model.Select("Y", {"L_IMP", 0, 0});
            model.Select("Y", {"L_EXP", 1, 2});
            model.Select("Y", {"L_IMP", 1, 2});
            model.Select("U", {"Constant", 0, 0});
            model.Select("U", {"CSeasonal", 0, 10});

            model.SetModelClass("SYSTEM");
            // Posto de cointegracao 1, com vetor restrito beta = (1, -1)
            model.SetCointRank(1); 
            model.SetCointRestrictMat(1, <>, <1;-1>); 

            model.SetSelSample(1997, 1, ano, mes);
            model.SetMethod("COINT"); 

            if (model.Estimate()) {
                decl mForc = model.Forecast(h);
                if (isarray(mForc) && rows(mForc[0]) == h) {
                    decl mVar_T = mForc[0]';
                    decl prev_exp = mVar_T[0][];
                    decl prev_imp = mVar_T[1][];

                    // Saida em log-nivel (convertida para nivel nos scripts em R)
                    decl linha_exp = ano ~ mes ~ prev_exp; 
                    decl linha_imp = ano ~ mes ~ prev_imp;

                    if (mMatriz_Exp == 0) {
                        mMatriz_Exp = linha_exp; mMatriz_Imp = linha_imp;
                    } else {
                        mMatriz_Exp = mMatriz_Exp | linha_exp; mMatriz_Imp = mMatriz_Imp | linha_imp;
                    }
                }
            }
            oxprintlevel(1);
            print("VECM - Janela: ", ano, "-", mes, "\r");
            oxprintlevel(-1);
            delete model;
        }
    }

    oxprintlevel(1);
    decl caminhoExp = sPastaResultados + "TOTAL_VECM_NIVEL_EXP.csv";
    decl caminhoImp = sPastaResultados + "TOTAL_VECM_NIVEL_IMP.csv";
    savemat(caminhoExp, mMatriz_Exp);
    savemat(caminhoImp, mMatriz_Imp);
    println("\n\nVECM concluído. Arquivos salvos na pasta.");
}