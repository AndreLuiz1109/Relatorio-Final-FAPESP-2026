#include <oxstd.oxh>
#import <packages/stamp/stamp_ox_uc>

main()
{
    println("\n========================================================");
    println(" STATE-SPACE (UC STAMP) - h = 24");
    println("========================================================");

    decl sArquivoDat = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Dados/BALANCA_TOTAL_COINTEGRACAO.dat";
    decl sPastaResultados = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Forecasts 24/STATE_SPACE_TOTAL/";

    // 1. CARREGA OS DADOS E FECHA O ARQUIVO
    decl dbRaw = new Database(); 
    if (!dbRaw.Load(sArquivoDat)) {
        println("ERRO: Nao foi possivel carregar ", sArquivoDat); 
        return;
    }
    
    decl vExp = dbRaw.GetVar("EXP_TOTAL");
    if (vExp == <>) { vExp = dbRaw.GetVar("Var001"); }
    
    decl vImp = dbRaw.GetVar("IMP_TOTAL");
    if (vImp == <>) { vImp = dbRaw.GetVar("Var002"); }
    
    delete dbRaw; // Libera o arquivo

    if (vExp == <> || vImp == <>) {
        println("ERRO: Variaveis EXP_TOTAL ou IMP_TOTAL nao encontradas no arquivo.");
        return;
    }

    // 2. FILTRA OS DADOS (Ate Dez 2025) E APLICA O LOGARITMO NA MEMORIA
    decl iObsUse = 348;
    vExp = vExp[0:iObsUse-1][];
    vImp = vImp[0:iObsUse-1][];

    vExp = (vExp .<= 0) .* 0.00000001 + (vExp .> 0) .* vExp;
    vImp = (vImp .<= 0) .* 0.00000001 + (vImp .> 0) .* vImp;

    decl mL_Exp = log(vExp);
    decl mL_Imp = log(vImp);

    // 3. MATRIZES DE SAIDA E PARAMETROS DO LOOP
    decl mMatriz_Exp = <>, mMatriz_Imp = <>;
    decl ano, mes;
    decl ano_inicio = 2000, mes_inicio = 12;
    decl ano_fim = 2025, mes_fim = 12;
    decl h = 24;

    println(">> Iniciando loop expansivo STAMP... \n");
    oxprintlevel(-1);

    for (ano = ano_inicio; ano <= ano_fim; ano++) {
        for (mes = 1; mes <= 12; mes++) {
            if (ano == ano_inicio && mes < mes_inicio) continue;
            if (ano == ano_fim && mes > mes_fim) break;

            // ---- MODELO EXPORTACAO ----
            decl mod_exp = new UCstamp();
            // Base mensal em memoria com as log-exportacoes
            mod_exp.Create(12, 1997, 1, 2025, 12);
            mod_exp.Append(mL_Exp, "L_EXP");
            
            mod_exp.Deterministic(-1);
            mod_exp.Select("Y", {"L_EXP", 0, 0});
            mod_exp.SetSelSample(1997, 1, ano, mes);
            mod_exp.SetMethod("MAXSTAMP");

            // Nivel estocastico; inclinacao, sazonalidade, AR e irregular deterministicos
            mod_exp.StartStamp();
            mod_exp.AddComponent(COM_LEVEL, 1, 0.008); 
            mod_exp.AddComponent(COM_SLOPE, 1, 0);     
            mod_exp.AddComponent(COM_SEASONAL, 12, 0); 
            mod_exp.AddComponent(COM_AR, 2, 0, 0.0001, 0.95); 
            mod_exp.AddComponent(COM_IRREG, 0, 0);     

            // Vetor em linha para garantir a concatenacao
            decl mForcExp = zeros(1, h); 
            oxwarning(0); // Silencia os warnings durante a estimacao
            if (mod_exp.Estimate()) {
                decl temp_for = mod_exp.GetForecast(h);
                if (ismatrix(temp_for) && sizerc(temp_for) > 0) {
                    mForcExp = temp_for[0][];
                }
            }
            oxwarning(1);
            
            decl linha_exp = ano ~ mes ~ mForcExp; 
            if (mMatriz_Exp == <>) mMatriz_Exp = linha_exp; else mMatriz_Exp = mMatriz_Exp | linha_exp;
            delete mod_exp;

            // ---- MODELO IMPORTACAO ----
            decl mod_imp = new UCstamp();
            mod_imp.Create(12, 1997, 1, 2025, 12);
            mod_imp.Append(mL_Imp, "L_IMP");
            
            mod_imp.Deterministic(-1);
            mod_imp.Select("Y", {"L_IMP", 0, 0});
            mod_imp.SetSelSample(1997, 1, ano, mes);
            mod_imp.SetMethod("MAXSTAMP");

            // Mesma especificacao das exportacoes
            mod_imp.StartStamp();
            mod_imp.AddComponent(COM_LEVEL, 1, 0.008);
            mod_imp.AddComponent(COM_SLOPE, 1, 0);
            mod_imp.AddComponent(COM_SEASONAL, 12, 0);
            mod_imp.AddComponent(COM_AR, 2, 0, 0.0001, 0.95);
            mod_imp.AddComponent(COM_IRREG, 0, 0);

            decl mForcImp = zeros(1, h);
            oxwarning(0);
            if (mod_imp.Estimate()) {
                decl temp_for_imp = mod_imp.GetForecast(h);
                if (ismatrix(temp_for_imp) && sizerc(temp_for_imp) > 0) {
                    mForcImp = temp_for_imp[0][];
                }
            }
            oxwarning(1);

            decl linha_imp = ano ~ mes ~ mForcImp;
            if (mMatriz_Imp == <>) mMatriz_Imp = linha_imp; else mMatriz_Imp = mMatriz_Imp | linha_imp;
            delete mod_imp;

            oxprintlevel(1);
            print("STAMP - Processado: ", ano, "-", mes, " \r");
            oxprintlevel(-1);
        }
    }

    oxprintlevel(1);
    decl caminhoExp = sPastaResultados + "TOTAL_STAMP_LOG_EXP.csv";
    decl caminhoImp = sPastaResultados + "TOTAL_STAMP_LOG_IMP.csv";
    savemat(caminhoExp, mMatriz_Exp);
    savemat(caminhoImp, mMatriz_Imp);
    println("\n\nSTAMP concluído.");
}