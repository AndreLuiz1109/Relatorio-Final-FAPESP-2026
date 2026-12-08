#include <oxstd.oxh>

// ==============================================================================
// 06-MCS_SPA.ox
// TESTE SPA (Hansen, 2005) COM BENCHMARK NO FOCUS E
// MODEL CONFIDENCE SET (Hansen, Lunde e Nason, 2011)
// ------------------------------------------------------------------------------
// Entrada : matrizes de perdas T x K geradas por "14. Preparar_MCS_SPA.R"
//           (coluna 0 = Focus), uma por especificacao x grupo x indicador x
//           horizonte x perda.
// Bootstrap: bootstrap estacionario (Politis e Romano, 1994) com bloco medio
//           configuravel; os MESMOS indices reamostram todas as colunas
//           (preserva a dependencia entre modelos).
// SPA     : estatistica studentizada, p-valores inferior (l), consistente (c)
//           e superior (u); Reality Check de White (2000) como referencia.
// MCS     : estatisticas T_max e T_R, com eliminacao sequencial e p-valores
//           MCS acumulados; conjuntos de 90% e 75%.
// Saidas  : Resultado_SPA.csv e Resultado_MCS.csv na mesma pasta.
// ==============================================================================

// ------------------------------------------------------------------------------
// Le os nomes dos modelos (um por linha, sem espacos)
// ------------------------------------------------------------------------------
LerNomes(const sArquivo, const iK)
{
    decl f, asNomes, s, i;
    f = fopen(sArquivo, "r");
    if (!isfile(f))
        return 0;
    asNomes = new array[iK];
    for (i = 0; i < iK; ++i)
    {
        fscan(f, "%s", &s);
        asNomes[i] = s;
    }
    fclose(f);
    return asNomes;
}

// ------------------------------------------------------------------------------
// Indices do bootstrap estacionario (circular). Retorna matriz T x B (base 0).
// Em cada t, com prob. 1/bloco inicia-se um novo bloco em posicao aleatoria;
// caso contrario, avanca-se uma posicao (circularmente).
// ------------------------------------------------------------------------------
IndicesBootstrap(const iT, const iB, const dBloco)
{
    decl dQ, mIdx, mInicio, mNovo, t;
    dQ = 1 / dBloco;
    mIdx = zeros(iT, iB);
    mInicio = floor(ranu(iT, iB) * iT);
    mInicio = mInicio - (mInicio .>= iT);
    mNovo = ranu(iT, iB) .< dQ;
    mIdx[0][] = mInicio[0][];
    for (t = 1; t < iT; ++t)
        mIdx[t][] = mNovo[t][] .* mInicio[t][]
                  + (1 - mNovo[t][]) .* fmod(mIdx[t-1][] + 1, iT);
    return mIdx;
}

// ------------------------------------------------------------------------------
// Medias bootstrap das perdas: matriz B x K
// ------------------------------------------------------------------------------
MediasBootstrap(const mL, const mIdx)
{
    decl iB, mM, b;
    iB = columns(mIdx);
    mM = zeros(iB, columns(mL));
    for (b = 0; b < iB; ++b)
        mM[b][] = meanc(mL[mIdx[][b]][]);
    return mM;
}

// ------------------------------------------------------------------------------
// TESTE SPA (Hansen, 2005). Benchmark = coluna 0.
// d_k = L_bench - L_k  (positivo => modelo k melhor que o benchmark)
// Retorna {estatistica SPA, <p_l, p_c, p_u>, vetor t_k (1 x K-1), p do RC}
// ------------------------------------------------------------------------------
TesteSPA(const mL, const mMB, const iT)
{
    decl vLbar, vD, mDB, vOmega, vZero, vT, dStat, dLim;
    decl vMuL, vMuC, vMuU, amu, vP, j, mTB, vTB, dRC, vRCB, dpRC;

    vLbar  = meanc(mL);
    vD     = vLbar[0][0] - vLbar[0][1:];
    mDB    = mMB[][0] - mMB[][1:];
    vOmega = sqrt(iT * meanc(sqr(mDB - vD)));

    vZero  = vOmega .<= 1e-10;                 // modelos identicos ao benchmark
    vOmega = vOmega + vZero;
    vT     = (1 - vZero) .* (sqrt(iT) * vD ./ vOmega);
    dStat  = max(vT, 0);

    // Recentramentos de Hansen (2005)
    dLim = -sqrt(2 * log(log(iT)));
    vMuL = vD .* (vD .> 0);
    vMuC = vD .* (vT .>= dLim);
    vMuU = vD;
    amu  = {vMuL, vMuC, vMuU};

    vP = zeros(1, 3);
    for (j = 0; j < 3; ++j)
    {
        mTB = (1 - vZero) .* (sqrt(iT) * (mDB - amu[j]) ./ vOmega);
        vTB = maxc(mTB')';
        vTB = vTB .* (vTB .> 0);
        vP[0][j] = double(meanc(vTB .>= dStat - 1e-12));
    }

    // Reality Check (White, 2000): nao studentizado
    dRC  = max(sqrt(iT) * vD);
    vRCB = maxc((sqrt(iT) * (mDB - vD))')';
    dpRC = double(meanc(vRCB .>= dRC - 1e-12));

    return {dStat, vP, vT, dpRC};
}

// ------------------------------------------------------------------------------
// MCS (Hansen, Lunde e Nason, 2011)
// iRegra = 0 -> T_max ; iRegra = 1 -> T_R
// Retorna {p-valores MCS (1 x K), ordem de eliminacao (1 x K; K = sobrevivente)}
// ------------------------------------------------------------------------------
SequenciaMCS(const mL, const mMB, const iRegra)
{
    decl iK, iB, vLbar, vVivos, vPmcs, vOrdem, dPacum, iPasso;
    decl m, vL, mLB, dStat, vStatB, iElim, dP, iMod;
    decl vDi, mC, vVar, vZ, vSd, vT;
    decl mT, vMaxB, i, j, dD, vDB, dVar, dSd, vTB, vMaxLinha;

    iK     = columns(mL);
    iB     = rows(mMB);
    vLbar  = meanc(mL);
    vVivos = range(0, iK - 1);
    vPmcs  = ones(1, iK);
    vOrdem = zeros(1, iK);
    dPacum = 0;
    iPasso = 0;

    while (columns(vVivos) > 1)
    {
        m   = columns(vVivos);
        vL  = vLbar[0][vVivos];
        mLB = mMB[][vVivos];

        if (iRegra == 0)
        {
            // d_i. = L_i - media das perdas do conjunto
            vDi  = vL - meanr(vL);
            mC   = (mLB - meanr(mLB)) - vDi;          // B x m, centrado
            vVar = meanc(sqr(mC));
            vZ   = vVar .<= 1e-12;
            vSd  = sqrt(vVar + vZ);
            vT   = (1 - vZ) .* vDi ./ vSd;
            dStat  = max(vT);
            vStatB = maxc(((1 - vZ) .* mC ./ vSd)')';
            iElim  = int(double(maxcindex(vT')));
        }
        else
        {
            mT    = zeros(m, m);
            vMaxB = zeros(iB, 1);
            for (i = 0; i < m - 1; ++i)
            {
                for (j = i + 1; j < m; ++j)
                {
                    dD   = vL[0][i] - vL[0][j];
                    vDB  = mLB[][i] - mLB[][j] - dD;
                    dVar = double(meanc(sqr(vDB)));
                    if (dVar > 1e-12)
                    {
                        dSd = sqrt(dVar);
                        mT[i][j] = dD / dSd;
                        mT[j][i] = -mT[i][j];
                        vTB   = fabs(vDB) / dSd;
                        vMaxB = vMaxB + (vTB - vMaxB) .* (vTB .> vMaxB);
                    }
                }
            }
            dStat     = max(fabs(mT));
            vStatB    = vMaxB;
            vMaxLinha = maxc(mT')';                    // m x 1: max_j t_ij
            iElim     = int(double(maxcindex(vMaxLinha)));
        }

        dP     = double(meanc(vStatB .>= dStat - 1e-12));
        dPacum = max(dPacum, dP);
        iMod   = vVivos[0][iElim];
        vPmcs[0][iMod]  = dPacum;
        vOrdem[0][iMod] = iPasso + 1;
        iPasso++;
        vVivos = dropc(vVivos, iElim);
    }
    vPmcs[0][vVivos[0][0]]  = 1;
    vOrdem[0][vVivos[0][0]] = iK;
    return {vPmcs, vOrdem};
}

// ==============================================================================
// MAIN
// ==============================================================================
main()
{
    decl time = timer();

    // --- CONFIGURACAO -----------------------------------------------------------
    decl sPasta  = "C:/Users/andre/Documents/FGV/2026/2026.1/Monografia I/Resultados_MCS_SPA/";
    decl asSpec  = {"AR12", "AUTOMETRICS"};
    decl asGrupo = {"A", "B"};
    decl asInd   = {"EXP", "IMP", "SALDO"};
    decl asH     = {"1", "2"};
    decl asPerda = {"SQ", "ABS"};
    decl vBlocos = <2, 3>;          // bloco medio principal = 2; sensibilidade = 3
    decl iB      = 10000;           // replicacoes bootstrap
    decl iSemente = 20261022;

    decl fSPA, fMCS, a, g, i, h, p, k, kk;
    decl sTag, mL, asNomes, iT, iK, dBloco, mIdx, mMB;
    decl aSPA, aTmax, aTR, vLbar, iMelhor, iRank, sT;

    fSPA = fopen(sPasta + "Resultado_SPA.csv", "w");
    fprint(fSPA, "Especificacao,Grupo,Indicador,Horizonte,Perda,Bloco,T,K_modelos,",
                 "Melhor_modelo,Perda_media_melhor,Perda_media_Focus,",
                 "Estat_SPA,p_SPA_l,p_SPA_c,p_SPA_u,p_RC\n");

    fMCS = fopen(sPasta + "Resultado_MCS.csv", "w");
    fprint(fMCS, "Especificacao,Grupo,Indicador,Horizonte,Perda,Bloco,Modelo,Perda_media,Ranking,",
                 "t_SPA_vs_Focus,p_MCS_Tmax,M90_Tmax,M75_Tmax,Ordem_Tmax,",
                 "p_MCS_TR,M90_TR,M75_TR,Ordem_TR\n");

    for (a = 0; a < sizeof(asSpec); ++a)
    for (g = 0; g < sizeof(asGrupo); ++g)
    for (i = 0; i < sizeof(asInd); ++i)
    for (h = 0; h < sizeof(asH); ++h)
    for (p = 0; p < sizeof(asPerda); ++p)
    {
        sTag = asSpec[a] + "_" + asGrupo[g] + "_" + asInd[i] + "_h" + asH[h] + "_" + asPerda[p];

        mL = loadmat(sPasta + "Perdas_" + sTag + ".mat");
        if (!ismatrix(mL) || rows(mL) < 3)
        {
            println("AVISO: arquivo ausente ou vazio: Perdas_", sTag, ".mat");
            continue;
        }
        iT = rows(mL);
        iK = columns(mL);
        asNomes = LerNomes(sPasta + "Nomes_" + sTag + ".txt", iK);
        if (!isarray(asNomes))
        {
            println("AVISO: nomes ausentes para ", sTag);
            continue;
        }

        vLbar = meanc(mL);

        for (k = 0; k < columns(vBlocos); ++k)
        {
            dBloco = vBlocos[0][k];

            // Mesma semente em todos os arquivos: resultados nao dependem da ordem do loop
            ranseed(iSemente);
            mIdx = IndicesBootstrap(iT, iB, dBloco);
            mMB  = MediasBootstrap(mL, mIdx);

            aSPA  = TesteSPA(mL, mMB, iT);
            aTmax = SequenciaMCS(mL, mMB, 0);
            aTR   = SequenciaMCS(mL, mMB, 1);

            iMelhor = int(double(mincindex(vLbar[0][1:]'))) + 1;

            fprint(fSPA, "%s", asSpec[a], ",", "%s", asGrupo[g], ",", "%s", asInd[i], ",",
                   "%s", asH[h], ",", "%s", asPerda[p], ",", "%g", dBloco, ",",
                   "%d", iT, ",", "%d", iK - 1, ",", "%s", asNomes[iMelhor], ",",
                   "%.6f", vLbar[0][iMelhor], ",", "%.6f", vLbar[0][0], ",",
                   "%.6f", aSPA[0], ",", "%.4f", aSPA[1][0][0], ",",
                   "%.4f", aSPA[1][0][1], ",", "%.4f", aSPA[1][0][2], ",",
                   "%.4f", aSPA[3], "\n");

            for (kk = 0; kk < iK; ++kk)
            {
                iRank = 1 + double(sumr(vLbar .< vLbar[0][kk]));
                sT = (kk == 0) ? "" : sprint("%.4f", aSPA[2][0][kk - 1]);
                fprint(fMCS, "%s", asSpec[a], ",", "%s", asGrupo[g], ",", "%s", asInd[i], ",",
                       "%s", asH[h], ",", "%s", asPerda[p], ",", "%g", dBloco, ",",
                       "%s", asNomes[kk], ",", "%.6f", vLbar[0][kk], ",", "%g", iRank, ",",
                       "%s", sT, ",",
                       "%.4f", aTmax[0][0][kk], ",", "%g", aTmax[0][0][kk] >= 0.10, ",",
                       "%g", aTmax[0][0][kk] >= 0.25, ",", "%g", aTmax[1][0][kk], ",",
                       "%.4f", aTR[0][0][kk], ",", "%g", aTR[0][0][kk] >= 0.10, ",",
                       "%g", aTR[0][0][kk] >= 0.25, ",", "%g", aTR[1][0][kk], "\n");
            }
        }
        println("Concluido: ", sTag, " (T = ", iT, ", K = ", iK, ")");
    }

    fclose(fSPA);
    fclose(fMCS);
    println("\nResultados salvos em ", sPasta);
    println("Tempo total: ", timespan(time));
}
