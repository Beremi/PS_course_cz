# Návaznost na původní funkce

Ověřeno 2026-09-13 vůči původní revizi `ba36806911b98004d3a709378dc2c4a4295fd709`, před obsahovou revizí kurzu. Porovnání zahrnuje 21 společných notebooků, jejich kód i Markdown. Čtyři další původní notebooky byly technické kopie v `.tmp`; jejich obsah nepřidal další výukovou metodu. Kontrola volání pomocí parseru R doplnila kontextovou kontrolu názvů a metod.

| Notebook | Původní funkce | Zapracování |
| --- | --- | --- |
| CV2 | `pravd.f`, `dist.f`, `axis` | Vysvětlen vztah k přejmenovaným grafickým funkcím a význam ručního popisu os. |
| CV4 | `F.dist`, `f.dens`, `FY.dist`, `fY.dens` | Vysvětleny původní lokální názvy distribučních funkcí a hustot. |
| CV5 — náhodný vektor | `dimnames` | Doplněna zmínka o společném pojmenování rozměrů matice. |
| CV6 | `setwd`, `statistika_sloupce` | Vysvětleny stabilní relativní cesty a průhledné skupinové souhrny. |
| CV8 | `lawstat::symmetry.test`, `moments::skewness`, `moments::kurtosis` | Doplněna diagnostika symetrie a připomenuty charakteristiky tvaru z CV6. |
| CV10 | `car::leveneTest` | Vysvětlen vztah k `rstatix::levene_test` a význam centrování. |
| CV11 | `dunn.test::dunn.test`, `car::leveneTest`, `lawstat::symmetry.test`, `moments::skewness`, `is.nan` | Doplněno srovnání rozhraní, korekcí a diagnostiky; automatické mazání odlehlých hodnot se nevrací. |
| CV11 — extra | `FSA::dunnTest`, `rcompanion::cldList`, `stringi::stri_detect_fixed`, `which`, `tabulka.phodnot`, `pismenkove.schema` | Doplněn účel původních srovnání a pomůcek pro zobrazení. Společné písmeno neprokazuje rovnost. |
| CV12 | `lsr::cramersV` | Vysvětlen přímý výpočet stejné míry a nutnost sjednotit Yatesovu korekci. |
| CV12 | `epiR::epi.2by2` | Obnoveno spustitelné srovnání v příkladu 7, čtení kompletního výstupu a numerické srovnání Waldových intervalů RR/OR. |
| Ukázka zkoušky | `read_xlsx` | Vysvětlen vztah k importu přes `read_excel`. |

Ostatní rozdíly v běžných funkcích představují přejmenování, kvalifikaci balíčkem nebo použití známé z jiného notebooku; nejde o ztrátu výukové metody. Původní překlep `monents` není balíček a neobnovuje se. Změny zachovávají opravené předpoklady a interpretace; nevracejí původní věcné chyby.

Balíček epiR 2.0.92 je instalován při sestavení kontejneru. Test se stejnými četnostmi ověřil shodu přímého výpočtu a `RR.strata.wald` / `OR.strata.wald` včetně mezí při toleranci `1e-12`. Ostatní uvedená alternativní rozhraní slouží pro orientaci ve starších podkladech a nepřidávají nepoužívané závislosti. Výsledek spuštění všech notebooků a otisky čistých zdrojů obsahuje [validation.json](validation.json).
