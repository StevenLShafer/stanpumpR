# -----------------------------------------------------------------------------
# Build inst/extdata/chemotherapySources.csv, chemotherapyRegistry.csv and
# chemotherapyRelations.csv
# -----------------------------------------------------------------------------
# Drafted by Claude Code, 2026-11-05, at the request of Steven L. Shafer, who
# supplied "Chemotherapy pharmacokinetics for stanpumpR: final
# recommendations after audit" (a ChatGPT/Gemini handoff dated 2026-11-04,
# itself a correction of an earlier Gemini/"Argon" audit) and asked that it be
# audited and incorporated.  docs/chemotherapy.md records that audit: what was
# confirmed, what was wrong, and what was decided.
#
# NO CHEMOTHERAPY DRUG IS IN THE LIBRARY.  Every model here is a candidate.
# The handoff itself asks that none be implemented until its equations,
# units, covariates, observation and population have been read in a primary
# document, and the repository asks the same (AGENTS.md: a parameter is read
# from the PDF, never from a text rendering, a summary or another model's
# output).  In this environment the papers could not be read that way: none
# is in the stanpumpRPapers archive, the NCBI and publisher sites are
# blocked by the network policy, and the PubMed Central text the PubMed tool
# returns omits every table and equation, which is where a population model
# prints its parameters.  So every row is `needs_full_text` or
# `no_source_identified`, and each says what to obtain.
#
# THREE TABLES
# ============
# chemotherapySources.csv    one row per document.  `kind`: primary_study,
#                            guideline, regulatory, label.  The PubMed rows'
#                            first author, year, journal, pages, DOI and
#                            PMCID are PubMed's own (checked 2026-11-05 for
#                            all 89 PMIDs; the year is the print year, which
#                            for twelve records is a year after PubMed's
#                            e-pub date).  `review_depth`, the furthest this
#                            environment read the document:
#
#   record_checked      the bibliographic record only (labels, guidelines
#                       outside PubMed, regulatory guidance)
#   abstract_screened   the PubMed abstract
#   full_text_partial   the PubMed Central text, without its tables and
#                       equations: enough to know the structure, not the
#                       parameters
#
#                            (`full_text_read` and `parameters_verified` are
#                            reserved for a document read in full, as a PDF.)
#
# chemotherapyRegistry.csv   one row per drug, product and candidate source
#                            model.  Readiness:
#
#   implemented           in the library as a selectable drug (none yet)
#   complete_not_implemented
#                         read in full and checked, not offered (none yet)
#   needs_full_text       a candidate model exists; the numbers that fix it
#                         were not read here
#   needs_engine          read in full; a mechanism the engine lacks (none
#                         yet: no paper has been read in full)
#   no_source_identified  this review found no source model for the product.
#                         Not a claim that none exists.
#
#                            `engine` is what the abstract's structure would
#                            need, judged against the engines as they stand
#                            (AGENTS.md; docs/chemotherapy.md, section 4):
#
#   linear                a linear 1-3 compartment model, with or without
#                         first-order absorption: the closed-form engines
#   linear_metabolite     linear parent with one linear metabolite: the
#                         one-level metabolite interface, if its formation
#                         is identifiable as the library requires
#   michaelis_menten      saturable elimination with at most one linear
#                         peripheral compartment, and optionally saturable
#                         distribution to an amount compartment or rapid
#                         target binding: advanceMichaelisMenten()
#   new_engine            a mechanism no engine carries: a metabolite
#                         cascade, enzyme turnover (autoinduction), saturable
#                         tissue binding or distribution in three
#                         compartments, enterohepatic recirculation, release
#                         from a carrier, intracellular formation, or a
#                         time-varying clearance with its own state
#   unknown               the abstract does not say enough
#
# chemotherapyRelations.csv  which document supports which drug (or
#                            "global") and model, and in what role:
#                            structural_pk, covariate, external_validation,
#                            interaction_context, clinical_outcome_trial,
#                            binding_exposure_toxicity, dosing_formula,
#                            dosing_guideline, target_guideline,
#                            management_guideline (a rescue or monitoring
#                            threshold, not a therapeutic range),
#                            pharmacogenetic_guideline, product_label,
#                            regulatory_method, regulatory_safety,
#                            mechanistic_context.  A P-prefixed id is not by
#                            itself a structural model (P01, P11, P22 are
#                            not).
#
# Run with: Rscript data-raw/chemotherapyRegistry.R
# Checked by tests/testthat/test-chemotherapy-registry.R.
# -----------------------------------------------------------------------------

READINESS <- c("implemented", "complete_not_implemented", "needs_full_text",
               "needs_engine", "no_source_identified")
REVIEW    <- c("record_checked", "abstract_screened", "full_text_partial",
               "full_text_read", "parameters_verified")
ENGINE    <- c("linear", "linear_metabolite", "michaelis_menten", "new_engine",
               "unknown")
ROLES     <- c("structural_pk", "covariate", "external_validation",
               "interaction_context", "clinical_outcome_trial",
               "binding_exposure_toxicity", "dosing_formula", "dosing_guideline",
               "target_guideline", "management_guideline",
               "pharmacogenetic_guideline", "product_label", "regulatory_method",
               "regulatory_safety", "mechanistic_context")

# --- Sources -----------------------------------------------------------------
# The PubMed records, as PubMed gives them (title, first author, print year,
# journal, volume and pages, DOI, PMCID).  The ids are the handoff's, with its
# "also screen" pair for paediatric cisplatin named N01b and N01c.
# textConnection(encoding = "bytes"), not read.delim(encoding = "UTF-8"): the
# corruption this avoids happens at the READ, not at the write.  In a C locale
# (LC_CTYPE=C, as a cloud container has) R parses this UTF-8 source and tags
# every literal "unknown", i.e. native bytes, and read.delim then re-encodes
# them to the native encoding and writes each high byte out as the LITERAL TEXT
# "<c3><a9>" -- so "Pérez-Blanco" became "P<c3><a9>rez-Blanco" and the
# non-breaking space in the DeAngelo title became "<c2><a0>".  It was silent:
# exit code 0, a file that parses cleanly, and an author's name quietly
# misspelled in a committed CSV.  `encoding = "UTF-8"` on read.delim made no
# difference, and neither did anything on the write side: dropping
# fileEncoding, untagging the columns and a binary connection were each
# measured on 2026-12-30 and each still produced the escapes.  A "bytes"
# connection hands the parser the bytes unchanged.
pubmedSources <- utils::read.delim(textConnection("
P01	2681557	Calvert	1989	J Clin Oncol	7(11):1748-56	10.1200/JCO.1989.7.11.1748		Carboplatin dosage: prospective evaluation of a simple formula based on renal function.
P02	7752255	Chatelut	1995	J Natl Cancer Inst	87(8):573-80	10.1093/jnci/87.8.573		Prediction of carboplatin clearance from standard morphological and biological patient characteristics.
P03	8541105	Peng	1995	Eur J Cancer	31A(11):1804-10	10.1016/0959-8049(95)00382-s		Comparison of methods for the estimation of carboplatin pharmacokinetics in paediatric cancer patients.
P04	15151521	Urien	2004	Br J Clin Pharmacol	57(6):756-63	10.1111/j.1365-2125.2004.02082.x	PMC1884526	Population pharmacokinetics of total and unbound plasma cisplatin in adult patients.
P05	39711135	Thompson	2025	J Clin Pharmacol	65(6):763-778	10.1002/jcph.6177	PMC12116245	Population Pharmacokinetic Model of Platinum Disposition in Cancer Patients Receiving Cisplatin and Randomized to 5-HTAntagonist Antiemetic Drugs.
P06	16306851	de Jonge	2005	Ther Drug Monit	27(6):756-65	10.1097/01.ftd.0000177224.19294.92		Population pharmacokinetics of cyclophosphamide and its metabolites 4-hydroxycyclophosphamide, 2-dechloroethylcyclophosphamide, and phosphoramide mustard in a high-dose combination with Thiotepa and Carboplatin.
P07	10594468	Hassan	1999	Br J Clin Pharmacol	48(5):669-77	10.1046/j.1365-2125.1999.00090.x	PMC2014348	A mechanism-based pharmacokinetic-enzyme model for cyclophosphamide autoinduction in breast cancer patients.
P08	11014408	Terret	2000	Clin Pharmacol Ther	68(3):270-9	10.1067/mcp.2000.109352		Dose and time dependencies of 5-fluorouracil pharmacokinetics.
P09	42168702	Tan	2026	Clin Pharmacokinet	65(7):1027-1042	10.1007/s40262-026-01645-1	PMC13356066	Advancing Precision Dosing of 5-FU: Population PK Model Development, Limited Sampling Strategies, and Fit-for-Use Application.
P10	42283826	Briki	2026	Cancer Chemother Pharmacol	96(1):63	10.1007/s00280-026-04885-x	PMC13661680	Model-based meta-analysis of individual patient data for the characterization of intravenous 5-fluorouracil population pharmacokinetics.
P11	18445839	Gamelin	2008	J Clin Oncol	26(13):2099-105	10.1200/JCO.2007.13.3934		Individual fluorouracil dose adjustment based on pharmacokinetic follow-up compared with conventional dosage: results of a multicenter randomized trial of patients with metastatic colorectal cancer.
P12	35998099	Ibarra	2023	Br J Clin Pharmacol	89(2):660-671	10.1111/bcp.15506		Insights from a pharmacometric analysis of HDMTX in adults with cancer: Clinically relevant covariates for application in precision dosing.
P13	42174327	Blackman	2026	Eur J Clin Pharmacol	82(6)	10.1007/s00228-026-04080-0	PMC13197298	Development and validation of high-dose methotrexate population pharmacokinetic models to inform clinical decisions on dosing.
P14	38081138	Chen	2024	J Clin Pharmacol	64(4):437-448	10.1002/jcph.2392		External Evaluation of Population Pharmacokinetic Models for High-Dose Methotrexate in Adult Patients with Hematological Tumors.
P15	23314734	Kontny	2013	Cancer Chemother Pharmacol	71(3):749-63	10.1007/s00280-013-2069-1		Population pharmacokinetics of doxorubicin: establishment of a NONMEM model for adults and children older than 3 years.
P16	27447545	Pérez-Blanco	2016	Br J Clin Pharmacol	82(6):1517-1527	10.1111/bcp.13070	PMC5099548	Population pharmacokinetics of doxorubicin and doxorubicinol in patients diagnosed with non-Hodgkin's lymphoma.
P17	16609028	Joerger	2006	Clin Cancer Res	12(7 Pt 1):2150-7	10.1158/1078-0432.CCR-05-2069		Quantitative effect of gender, age, liver function, and body size on the population pharmacokinetics of Paclitaxel in patients with solid tumors.
P18	35986122	Nijstad	2022	Pharm Res	39(10):2487-2495	10.1007/s11095-022-03364-1	PMC9556337	A Population Pharmacokinetic Modelling Approach to Unravel the Complex Pharmacokinetics of Vincristine in Children.
P19	12496745	Klein	2002	Clin Pharmacol Ther	72(6):638-47	10.1067/mcp.2002.129502		Population pharmacokinetic model for irinotecan and two of its metabolites, SN-38 and SN-38 glucuronide.
P20	30610273	Oyaga-Iriarte	2019	Eur J Clin Pharmacol	75(4):529-542	10.1007/s00228-018-02609-6		Population pharmacokinetic model of irinotecan and its metabolites in patients with metastatic colorectal cancer.
P21	9443625	Nguyen	1998	Cancer Chemother Pharmacol	41(2):125-32	10.1007/s002800050718		Population pharmacokinetics of total and unbound etoposide.
P22	8558207	Joel	1996	J Clin Oncol	14(1):257-67	10.1200/JCO.1996.14.1.257		Predicting etoposide toxicity: relationship to organ function and protein binding.
P23	24218510	McCune	2014	Clin Cancer Res	20(3):754-63	10.1158/1078-0432.CCR-13-1960	PMC3946385	Busulfan in infant to adult hematopoietic cell transplant recipients: a population pharmacokinetic model for initial and Bayesian dose personalization.
P24	8875345	Bruno	1996	J Pharmacokinet Biopharm	24(2):153-72	10.1007/BF02353487		A population pharmacokinetic model for docetaxel (Taxotere): model building and validation.
P25	9440742	Bruno	1998	J Clin Oncol	16(1):187-96	10.1200/JCO.1998.16.1.187		Population pharmacokinetics/pharmacodynamics of docetaxel in phase II studies in patients with cancer.
G01	29923599	Beumer	2019	Clin Pharmacol Ther	105(3):598-613	10.1002/cpt.1124	PMC6309286	Therapeutic Drug Monitoring in Oncology: International Association of Therapeutic Drug Monitoring and Clinical Toxicology Recommendations for 5-Fluorouracil Therapy.
G02	38513383	Hertz	2024	Eur J Cancer	202:114024	10.1016/j.ejca.2024.114024	PMC11053297	Paclitaxel therapeutic drug monitoring - International association of therapeutic drug monitoring and clinical toxicology recommendations.
G03	29079637	Ramsey	2018	Oncologist	23(1):52-61	10.1634/theoncologist.2017-0243	PMC5759822	Consensus Guideline for Use of Glucarpidase in Patients with High-Dose Methotrexate Induced Acute Kidney Injury and Delayed Methotrexate Clearance.
G04	39356310	Bielack	2024	J Cancer Res Clin Oncol	150(10):441	10.1007/s00432-024-05945-6	PMC11446969	A European consensus recommendation on the management of delayed methotrexate elimination: supportive measures, leucovorin rescue and glucarpidase treatment.
G05	39271948	Domingos	2024	Bone Marrow Transplant	59(12):1641-1653	10.1038/s41409-024-02413-0		A practical guide to therapeutic drug monitoring in busulfan: recommendations from the Pharmacist Committee of the European Society for Blood and Marrow Transplantation (EBMT).
G07	33939491	Griggs	2021	J Clin Oncol	39(18):2037-2048	10.1200/JCO.21.00471		Appropriate Systemic Therapy Dosing for Obese Adult Patients With Cancer: ASCO Guideline Update.
G08	29152729	Amstutz	2018	Clin Pharmacol Ther	103(2):210-216	10.1002/cpt.911	PMC5760397	Clinical Pharmacogenetics Implementation Consortium (CPIC) Guideline for Dihydropyrimidine Dehydrogenase Genotype and Fluoropyrimidine Dosing: 2017 Update.
G10	36443464	Hulshof	2023	Eur J Hum Genet	31(9):982-987	10.1038/s41431-022-01243-2	PMC10474017	Dutch pharmacogenetics working group (DPWG) guideline for the gene-drug interaction between UGT1A1 and irinotecan.
G11	41618934	Maillard	2026	Clin Pharmacol Ther	119(4):916-927	10.1002/cpt.70209	PMC12997511	Clinical Pharmacogenetics Implementation Consortium (CPIC) Guideline for Thiopurine Dosing Based on TPMT and NUDT15 Genotypes: 2025 Update.
G12	26928249	van der Sluis	2016	Haematologica	101(3):279-85	10.3324/haematol.2015.137380	PMC4815719	Consensus expert recommendations for identification and management of asparaginase hypersensitivity and silent inactivation.
G13	42578884	DeAngelo	2026	Cancer	132(16):e70559	10.1002/cncr.70559	PMC13459976	Optimizing safety and efficacy of asparaginase and blinatumomab therapy in frontline acute lymphoblastic leukemia regimens in diverse health care settings-international expert consensus.
C01	17085665	Ekhart	2006	Clin Cancer Res	12(21):6502-8	10.1158/1078-0432.CCR-05-1076		Flat dosing of carboplatin is justified in adult patients with normal renal function.
C02	9025772	Duffull	1997	Cancer Chemother Pharmacol	39(4):317-26	10.1007/s002800050578		A sequential Bayesian algorithm for dose individualisation of carboplatin.
C03	19401344	Schmitt	2009	Clin Cancer Res	15(10):3633-9	10.1158/1078-0432.CCR-09-0017		A universal formula based on cystatin C to perform individual dosing of carboplatin in normal weight, underweight, and obese patients.
C04	30261554	Duong	2019	Br J Clin Pharmacol	85(1):136-146	10.1111/bcp.13774	PMC6303207	Population pharmacokinetics of carboplatin, etoposide and melphalan in children: a re-evaluation of paediatric dosing formulas for carboplatin in patients with normal or mild impairment of renal function.
C05	12647013	Delord	2003	Cancer Chemother Pharmacol	51(2):127-31	10.1007/s00280-002-0550-3		Population pharmacokinetics of oxaliplatin.
C06	14597876	Bastian	2003	Anticancer Drugs	14(10):817-24	10.1097/00001813-200311000-00007		Population pharmacokinetics of oxaliplatin in patients with metastatic cancer.
C07	15379382	de Jonge	2004	J Pharmacokinet Pharmacodyn	31(2):135-56	10.1023/b:jopa.0000034405.03895.c2		Integrated Population Pharmacokinetic Model of both cyclophosphamide and thiotepa suggesting a mutual drug-drug interaction.
C08	18027989	Joerger	2007	Clin Pharmacokinet	46(12):1051-68	10.2165/00003088-200746120-00005		Population pharmacokinetics and pharmacodynamics of doxorubicin and cyclophosphamide in breast cancer patients: a study by the EORTC-PAMM-NDDG.
C09	18927240	McCune	2009	J Clin Pharmacol	49(1):88-102	10.1177/0091270008325928	PMC2652687	Population pharmacokinetics of cyclophosphamide and metabolites in children with neuroblastoma: a report from the Children's Oncology Group.
C10	10848719	Kerbusch	2000	Br J Clin Pharmacol	49(6):555-61	10.1046/j.1365-2125.2000.00217.x	PMC2015043	Evaluation of the autoinduction of ifosfamide metabolism by a population pharmacokinetic approach using NONMEM.
C11	11488525	Kerbusch	2001	Cancer Chemother Pharmacol	48(1):53-61	10.1007/s002800100277		Population pharmacokinetics of ifosfamide and its 2- and 3-dechloroethylated and 4-hydroxylated metabolites in resistant small-cell lung cancer patients.
C12	32558929	Taylor	2020	Clin Pharmacol Ther	108(3):635-643	10.1002/cpt.1957	PMC7484917	MTXPK.org: A Clinical Decision Support Tool Evaluating High-Dose Methotrexate Pharmacokinetics to Inform Post-Infusion Care and Use of Glucarpidase.
C13	37503924	Taylor	2023	Clin Transl Sci	16(11):2130-2143	10.1111/cts.13600	PMC10651646	Clinical covariates that improve the description of high dose methotrexate pharmacokinetics in a diverse population to inform MTXPK.org.
C14	17112298	Aumente	2006	Clin Pharmacokinet	45(12):1227-38	10.2165/00003088-200645120-00007		Population pharmacokinetics of high-dose methotrexate in children with acute lymphoblastic leukaemia.
C15	30810947	Beechinor	2019	Clin Pharmacokinet	58(7):899-910	10.1007/s40262-018-00734-0	PMC6658326	The Population Pharmacokinetics of High-Dose Methotrexate in Infants with Acute Lymphoblastic Leukemia Highlight the Need for Bedside Individualized Dose Adjustment: A Report from the Children's Oncology Group.
C16	12630975	Gieschke	2003	Br J Clin Pharmacol	55(3):252-63	10.1046/j.1365-2125.2003.01765.x	PMC1884209	Population pharmacokinetics and concentration-effect relationships of capecitabine metabolites in colorectal cancer patients.
C17	24801171	Daher Abdi	2014	Cancer Chemother Pharmacol	73(6):1285-93	10.1007/s00280-014-2466-0	PMC5299968	Pharmacokinetics and exposure-effect relationships of capecitabine in elderly patients with breast or colorectal cancer.
C18	18305939	Tham	2008	Cancer Chemother Pharmacol	63(1):55-64	10.1007/s00280-008-0707-9		Does saturable formation of gemcitabine triphosphate occur in patients?
C19	20608756	Sugiyama	2010	Clin Pharmacokinet	49(8):549-58	10.2165/11532970-000000000-00000		Population pharmacokinetics of gemcitabine and its metabolite in Japanese cancer patients: impact of genetic polymorphisms.
C20	16322991	Latz	2006	Cancer Chemother Pharmacol	57(4):401-11	10.1007/s00280-005-0036-1		Population pharmacokinetic analysis of ten phase II clinical trials of pemetrexed in cancer patients.
C21	8995498	Periclou	1996	Cancer Chemother Pharmacol	39(1-2):42-50	10.1007/s002800050536		NONMEM population pharmacokinetic studies of cytosine arabinoside after high-dose and after loading bolus followed by continuous infusion of the drug in pediatric patients with leukemias.
C22	22212298	Krogh-Madsen	2012	Cancer Chemother Pharmacol	69(5):1155-63	10.1007/s00280-011-1800-z		Population pharmacokinetics of cytarabine, etoposide, and daunorubicin in the treatment for acute myeloid leukemia.
C23	27738808	Varatharajan	2016	Cancer Chemother Pharmacol	78(5):1051-1058	10.1007/s00280-016-3166-8	PMC7115946	Population pharmacokinetics of Daunorubicin in adult patients with acute myeloid leukemia.
C24	15151522	Ralph	2004	Br J Clin Pharmacol	57(6):764-72	10.1111/j.1365-2125.2004.02084.x	PMC1884520	Maximum a posteriori Bayesian estimation of epirubicin clearance by limited sampling.
C25	2208112	Reid	1990	Cancer Res	50(20):6525-8			Plasma pharmacokinetics and cerebrospinal fluid concentrations of idarubicin and idarubicinol in pediatric leukemia patients: a Childrens Cancer Study Group report.
C26	29564719	Hsu	2018	Pharm Res	35(5):106	10.1007/s11095-018-2387-4		Investigation of the Discriminatory Ability of Pharmacokinetic Metrics for the Bioequivalence Assessment of PEGylated Liposomal Doxorubicin.
C27	24719309	Chen	2014	J Clin Pharmacol	54(10):1097-107	10.1002/jcph.304	PMC4302229	Pharmacokinetics and pharmacodynamics of nab-paclitaxel in patients with solid tumors: disposition kinetics and pharmacology distinct from solvent-based paclitaxel.
C28	28445610	Adiwijaya	2017	Clin Pharmacol Ther	102(6):997-1005	10.1002/cpt.720	PMC5697569	Population Pharmacokinetics of Liposomal Irinotecan in Patients With Cancer.
C29	12011819	Mould	2002	Clin Pharmacol Ther	71(5):334-48	10.1067/mcp.2002.123553		Population pharmacokinetic and adverse event analysis of topotecan in patients with solid tumors.
C30	20490798	Urien	2011	Cancer Chemother Pharmacol	67(3):597-603	10.1007/s00280-010-1357-2		Developmental pharmacokinetics of etoposide in 67 children: lack of dexamethasone effect.
C31	33416909	Igarashi	2021	Cancer Chemother Pharmacol	87(4):501-511	10.1007/s00280-020-04220-y		Population pharmacokinetic model development and exposure-response analysis of vincristine in patients with malignant lymphoma.
C32	12389069	Variol	2002	Eur J Clin Pharmacol	58(7):467-76	10.1007/s00228-002-0506-x		A simultaneous oral/intravenous population pharmacokinetic model for vinorelbine.
C33	20573084	Nath	2010	Br J Clin Pharmacol	69(5):484-97	10.1111/j.1365-2125.2010.03638.x	PMC2856049	Population pharmacokinetics of melphalan in patients with multiple myeloma undergoing high dose therapy.
C34	30327943	Langenhorst	2019	Clin Pharmacokinet	58(5):627-637	10.1007/s40262-018-0715-9	PMC6451721	Population Pharmacokinetics of Fludarabine in Children and Adults during Conditioning Prior to Allogeneic Hematopoietic Cell Transplantation.
C35	32067250	Langenhorst	2020	Br J Clin Pharmacol	86(8):1499-1509	10.1111/bcp.14256	PMC7373715	A semi-mechanistic model based on glutathione depletion to describe intra-individual reduction in busulfan clearance.
C36	15173079	Ostermann	2004	Clin Cancer Res	10(11):3728-36	10.1158/1078-0432.CCR-03-0807		Plasma and cerebrospinal fluid population pharmacokinetics of temozolomide in malignant glioma patients.
C37a	20140617	Owen	2010	Cancer Chemother Pharmacol	66(6):1039-49	10.1007/s00280-010-1254-8	PMC2956859	Bendamustine pharmacokinetic profile and exposure-response relationships in patients with indolent non-Hodgkin's lymphoma.
C37b	28255849	Savic	2017	Clin Pharmacokinet	56(10):1245-1253	10.1007/s40262-017-0516-6	PMC5591805	Population Pharmacokinetics of Cladribine in Patients with Multiple Sclerosis.
C38a	33595793	Würthwein	2021	Eur J Drug Metab Pharmacokinet	46(2):289-300	10.1007/s13318-021-00670-8	PMC7935823	Population Pharmacokinetics of PEGylated Asparaginase in Children with Acute Lymphoblastic Leukemia: Treatment Phase Dependency and Predictivity in Case of Missing Data.
C38b	18823306	Hawwa	2008	Br J Clin Pharmacol	66(6):826-37	10.1111/j.1365-2125.2008.03281.x	PMC2675766	Population pharmacokinetic and pharmacogenetic analysis of 6-mercaptopurine in paediatric patients with acute lymphoblastic leukaemia.
C39	25925711	Völler	2015	Clin Pharmacokinet	54(11):1139-49	10.1007/s40262-015-0272-4		Age-Dependent Pharmacokinetics of Doxorubicin in Children with Cancer.
C40	12235447	Xie	2002	Clin Pharmacol Ther	72(3):265-75	10.1067/mcp.2002.126741		Clinical pharmacokinetics of irinotecan and its metabolites in relation with diarrhea.
C41	889590	Owellen	1977	Cancer Res	37(8 Pt 1):2597-602			Pharmacokinetics and metabolism of vinblastine in humans.
C42	6183016	Hall	1982	Cancer Chemother Pharmacol	9(1):22-5	10.1007/BF00296756		Bleomycin clinical pharmacology by radioimmunoassay.
C43	7172404	Breithaupt	1982	Cancer Chemother Pharmacol	9(2):103-9	10.1007/BF00265388		Pharmacokinetics of dacarbazine (DTIC) and its metabolite 5-aminoimidazole-4-carboxamide (AIC) following different dose schedules.
C44	13680158	Panetta	2003	Cancer Chemother Pharmacol	52(6):435-41	10.1007/s00280-003-0670-4		Population pharmacokinetics of temozolomide and metabolites in infants and children with primary central nervous system tumors.
C45	42863554	Maisonneuve	2026	Eur J Pharmacol	1037:179417	10.1016/j.ejphar.2026.179417		Population pharmacokinetic modeling of idarubicin and idarubicinol in acute myeloid leukemia induction therapy: An ancillary study of the BIG-1 trial.
C46	86392	Alberts	1978	Cancer Chemother Pharmacol	1(3):177-81	10.1007/BF00253118		Bleomycin pharmacokinetics in man. I. Intravenous administration.
C47	6188571	Yee	1983	Clin Pharmacol Ther	33(5):668-73	10.1038/clpt.1983.91		Bleomycin disposition in children with cancer.
C48	78932	Kramer	1978	J Clin Pharmacol	18(7):346-52	10.1002/j.1552-4604.1978.tb01604.x		The pharmacokinetics of bleomycin in man.
N01	11599657	Erdlenbruch	2001	Eur J Clin Pharmacol	57(5):393-402	10.1007/s002280100319		Pharmacokinetics of cisplatin and relation to nephrotoxicity in paediatric patients.
N01b	9470840	Peng	1997	Eur J Cancer	33(11):1823-8	10.1016/s0959-8049(97)00341-9		Cisplatin pharmacokinetics in children with cancer.
N01c	6891625	Evans	1982	Cancer Chemother Pharmacol	10(1):22-6	10.1007/BF00257231		Pharmacokinetic modeling of cisplatin disposition in children and adolescents with cancer.
N02	9815740	Kitchen	1997	Clin Cancer Res	3(5):713-7			A pediatric phase I trial and pharmacokinetic study of thioguanine administered by continuous i.v. infusion.
N03	11320662	Lowe	2001	Cancer Chemother Pharmacol	47(3):199-205	10.1007/s002800000229		Plasma pharmacokinetics and cerebrospinal fluid penetration of thioguanine in children with acute lymphoblastic leukemia: a collaborative Pediatric Oncology Branch, NCI, and Children's Cancer Group study.
N04	15757511	Lindemalm	2005	BMC Pharmacol	5:4	10.1186/1471-2210-5-4	PMC1079880	Application of population pharmacokinetics to cladribine.
N05	7906999	Kearns	1994	Cancer Res	54(5):1235-9			Pharmacokinetics of cladribine (2-chlorodeoxyadenosine) in children with acute leukemia.
N06	10473105	Reid	1999	Clin Cancer Res	5(8):2192-7			Metabolic activation of dacarbazine by human cytochromes P450: the role of CYP1A1, CYP1A2, and CYP2E1.
N07	21204910	Bogason	2011	Br J Clin Pharmacol	71(4):514-21	10.1111/j.1365-2125.2010.03894.x		Inverse relationship between leukaemic cell burden and plasma concentrations of daunorubicin in patients with acute myeloid leukaemia.
N08	25557868	Nikanjam	2015	Cancer Chemother Pharmacol	75(3):495-503	10.1007/s00280-014-2667-6	PMC4344382	Population pharmacokinetic analysis of oxaliplatin in adults and children identifies important covariates for dosing.
N09	30446786	Deyme	2018	Cancer Chemother Pharmacol	83(1):27-42	10.1007/s00280-018-3722-5		Population pharmacokinetics of FOLFIRINOX: a review of studies and parameters.
N13	30617624	Crombag	2019	Pharm Res	36(2):33	10.1007/s11095-018-2563-6		Impact of older age on the exposure of paclitaxel: a population pharmacokinetic study.
N10	12764671	Ralph	2003	Cancer Chemother Pharmacol	52(1):34-40	10.1007/s00280-003-0608-x		A population model of epirubicin pharmacokinetics and application to dosage guidelines.
N11	16842378	Ralph	2006	Br J Clin Pharmacol	62(1):47-55	10.1111/j.1365-2125.2006.02584.x	PMC1885074	Assessment of the validity of a population pharmacokinetic model for epirubicin.
N12	28349335	Wurthwein	2017	Eur J Drug Metab Pharmacokinet	42(6):955-963	10.1007/s13318-017-0410-5		Population pharmacokinetics to model the time-varying clearance of the PEGylated asparaginase Oncaspar in children with acute lymphoblastic leukemia.
", encoding = "bytes"), sep = "\t", header = FALSE, quote = "", colClasses = "character",
  col.names = c("source_id", "pmid", "first_author", "year", "journal",
                "volume_pages", "doi", "pmcid", "title"))
pubmedSources[pubmedSources == ""] <- NA

# How far each PubMed document was read here.  Every abstract was screened;
# the PubMed Central text (without tables or equations) was read for these.
FULL_TEXT_PARTIAL <- c("C35", "N04")
pubmedSources$kind <- ifelse(startsWith(pubmedSources$source_id, "G"),
                             "guideline", "primary_study")
# Read in full: every parameter the model uses, from the PubMed Central
# text, the PDF still to confirm (FULL_TEXT_READ); or confirmed on the PDF
# itself (PARAMETERS_VERIFIED: Briki 2026 and Lindemalm 2005, supplied by
# Shafer 2026-11-06)
FULL_TEXT_READ <- c("C15", "N01", "N01b", "N01c", "C28", "C37b", "C45", "C46", "C48", "C41", "C25", "C42", "P06", "C11", "N05", "C01", "P02", "C35", "C03", "C07", "P15", "P08", "C19", "P21", "P25", "C23", "C24", "N11", "C10", "C38a", "N12", "N10", "C09", "P13", "C17", "P05")
# McCune 2014 (P23): Table 2 transcribed from the PDF by Shafer, the
# supplement supplied, the Methods read in PubMed Central
PARAMETERS_VERIFIED <- c(
  # C09 (McCune 2009), C10 (Kerbusch 2000) and N10 (Ralph 2003) joined this list on
  # 2026-11-16: each row already recorded "PDF read (supplied 2026-11-10)" with the
  # equations or tables confirmed on the page, while the derived `to_obtain` still asked
  # for the PDF.  The arrivals report (stanpumpRPapers/_build/arrivals.py) found them.
  # P16 (Perez-Blanco 2016), C21 (Periclou 1996) and C34 (Langenhorst 2019) joined on
  # 2026-11-25, the same case as C09/C10/N10 above: each card records the PDF read and the
  # model's parameters confirmed on the rendered page images, while the derived `to_obtain`
  # still asked for the PDF.  The arrivals report found them as stale rows.
  # C37a (Owen 2010, bendamustine) joined on 2026-11-27, the same case again and
  # found the same way: papers/digests/PMID_20140617.md records the archived PDF
  # read, with Table 1 and Table 2 -- the parameter tables -- on rendered page
  # images and verification `matches`, while the derived `to_obtain` still asked
  # for the PDF that had already been read.
  "C37a",
  "P16", "C21", "C34",
  "P20", "C12", "P03", "P07", "C14", "C38b", "C40", "C09", "C10", "N10", "C26", "N03", "C27", "C47", "C44", "N13", "C36", "N02", "C43", "P10", "N04", "C02", "P23", "C13", "P12", "P09", "C30", "C20", "C33", "C31", "P24", "C08", "P19", "C29", "C32", "P04", "C22", "C39", "N07", "C04", "C16", "C18", "P17", "P18", "C05", "C06", "N08", "N09")
pubmedSources$review_depth <- ifelse(
  pubmedSources$source_id %in% PARAMETERS_VERIFIED, "parameters_verified",
  ifelse(pubmedSources$source_id %in% FULL_TEXT_READ, "full_text_read",
  ifelse(pubmedSources$source_id %in% FULL_TEXT_PARTIAL,
         "full_text_partial", "abstract_screened")))
pubmedSources$url <- paste0("https://pubmed.ncbi.nlm.nih.gov/", pubmedSources$pmid, "/")
pubmedSources$citation <- sprintf(
  "%s et al. %s %s %s;%s.", pubmedSources$first_author,
  sub("\\.$", "", pubmedSources$title), pubmedSources$journal,
  pubmedSources$year, pubmedSources$volume_pages)

# Documents outside PubMed: guidance, regulatory documents and labels, each
# cited as the handoff gives it.  None was read here, and a label's version
# is still to be fixed (a DailyMed setid names a label family, not a version).
other <- function(source_id, kind, citation, year, url)
  data.frame(source_id, pmid = NA, first_author = NA, year, journal = NA,
             volume_pages = NA, doi = NA, pmcid = NA, title = citation, kind,
             review_depth = "record_checked", url, citation,
             stringsAsFactors = FALSE)
dailymed <- function(setid)
  paste0("https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=", setid)
otherSources <- rbind(
  other("G06", "guideline", "International Consensus Guideline on Anticancer Drug Dosing in Kidney Dysfunction (ADDIKD). eviQ, 2022.", "2022",
        "https://www.eviq.org.au/getmedia/b33e4b06-cc18-4cd9-9d0f-3826530c6c53/ADDIKD-Guideline-2022.pdf"),
  other("G09", "guideline", "CPIC/ClinPGx living guideline for DPYD and fluoropyrimidines (version to fix).", NA,
        "https://www.clinpgx.org/guideline/PA166251462"),
  other("G14", "guideline", "eviQ ADDIKD carboplatin information (version to fix).", NA,
        "https://www.eviq.org.au/pages/addikd-frequently-asked-questions/carboplatin-information"),
  other("R01", "regulatory", "FDA. Population Pharmacokinetics: Guidance for Industry. February 2022.", "2022",
        "https://www.fda.gov/regulatory-information/search-fda-guidance-documents/population-pharmacokinetics"),
  other("R02", "regulatory", "FDA. Optimizing the Dosage of Human Prescription Drugs and Biological Products for the Treatment of Oncologic Diseases. 2024.", "2024",
        "https://www.fda.gov/regulatory-information/search-fda-guidance-documents/optimizing-dosage-human-prescription-drugs-and-biological-products-treatment-oncologic-diseases"),
  other("R03", "regulatory", "EMA. Guideline on reporting the results of population pharmacokinetic analyses. 2007 (effective 1 January 2008).", "2007",
        "https://www.ema.europa.eu/en/scientific-guidelines/reporting-results-population-pharmacokinetic-analyses"),
  other("R04", "regulatory", "EMA. Fluorouracil and fluorouracil-related substances referral: DPD testing. 2020.", "2020",
        "https://www.ema.europa.eu/en/medicines/human/referrals/fluorouracil-fluorouracil-related-substances-capecitabine-tegafur-flucytosine-containing-medicinal-products"),
  other("R05", "regulatory", "FDA. Safety labeling update for capecitabine and fluorouracil: risks associated with dihydropyrimidine dehydrogenase deficiency. 2026.", "2026",
        "https://www.fda.gov/drugs/resources-information-approved-drugs/safety-labeling-update-capecitabine-and-fluorouracil-5-fu-risks-associated-dihydropyrimidine"),
  other("L01", "label", "Carboplatin injection, US prescribing information (version to fix).", NA, dailymed("47677091-fd20-49af-933c-c9dd2be21de9")),
  other("L02", "label", "Cisplatin injection, US prescribing information (version to fix).", NA,
        "https://dailymed.nlm.nih.gov/dailymed/fda/fdaDrugXsl.cfm?setid=a440f077-46f6-4688-a209-65bce38d1c92&type=display"),
  other("L03", "label", "Cyclophosphamide injection, US prescribing information (version to fix).", NA, dailymed("20bda486-cb9a-4d67-8c41-50e9fd066434")),
  other("L04", "label", "Fluorouracil injection, US prescribing information, NDA 202668 (2026).", "2026",
        "https://www.accessdata.fda.gov/drugsatfda_docs/label/2026/202668Orig1s011lbl.pdf"),
  other("L05", "label", "Methotrexate injection, US prescribing information (version to fix).", NA, dailymed("b080eb92-fc72-4ce6-a7ab-3f9ce2415526")),
  other("L06", "label", "Doxorubicin injection, US prescribing information (version to fix).", NA, dailymed("1fd148fb-0fbc-4b6f-b790-23546fb46a71")),
  other("L07", "label", "Paclitaxel injection, US prescribing information (version to fix).", NA, dailymed("e4be6cbf-72b9-4f7f-9b1b-459b2d35961a")),
  other("L08", "label", "Vincristine sulfate injection, US prescribing information (Pfizer; version to fix).", NA,
        "https://labeling.pfizer.com/ShowLabeling.aspx?id=4653"),
  other("L09", "label", "Irinotecan injection, US prescribing information (2023).", "2023", dailymed("d04f2471-3085-4fc8-a657-bb3918d48e6e")),
  other("L10", "label", "Etoposide injection, US prescribing information (version to fix).", NA, dailymed("fe870629-104d-4d67-a7c6-f53bc588121e")),
  other("L11", "label", "Busulfan Fresenius Kabi, EMA product information (version to fix).", NA,
        "https://www.ema.europa.eu/en/documents/product-information/busulfan-fresenius-kabi-epar-product-information_en.pdf"),
  other("L12", "label", "Abraxane, EMA product information (version to fix).", NA,
        "https://www.ema.europa.eu/en/documents/product-information/abraxane-epar-product-information_en.pdf"),
  other("L13", "label", "Caelyx pegylated liposomal, EMA product information (version to fix).", NA,
        "https://www.ema.europa.eu/en/documents/product-information/caelyx-pegylated-liposomal-epar-product-information_en.pdf"),
  other("L14", "label", "Onivyde pegylated liposomal, EMA EPAR (version to fix).", NA,
        "https://www.ema.europa.eu/en/medicines/human/EPAR/onivyde-pegylated-liposomal")
)

sources <- rbind(pubmedSources[, names(otherSources)], otherSources)
sources <- sources[, c("source_id", "kind", "citation", "first_author", "year",
                       "journal", "volume_pages", "pmid", "pmcid", "doi", "url",
                       "review_depth", "title")]
src <- function(id) sources[sources$source_id == id, ]

# --- The registry ------------------------------------------------------------
# One row per drug, product and candidate source model.  `structure` is what
# the abstract (or, for P23, the PubMed Central text) says, never a number
# from the handoff or its audit.
WAVE <- c(first = "first", second = "second", expansion = "expansion")

m <- function(model_id, drug, product, route, population, analyte, structure,
              wave, engine, source_id, note = "",
              readiness = "needs_full_text", stanpumpr_drug = NA,
              to_obtain = NULL) {
  s <- if (is.na(source_id)) NULL else src(source_id)
  base <- switch(readiness,
    needs_full_text = if (!is.null(s) && s$review_depth == "full_text_read")
      "Read in full, but incomplete." else
      "The parameters are in the paper's tables, which were not read here.",
    complete_not_implemented = "Read in full: the model is complete.",
    needs_engine = "Read in full.",
    implemented = if (!is.null(s) && s$review_depth == "parameters_verified")
      "Every parameter and equation confirmed on the PDF." else
      paste("Implemented from the PubMed Central text, every parameter read there;",
            "to be confirmed on the PDF."),
    "")
  data.frame(
    model_id, drug, product, route, population, analyte, structure,
    wave = WAVE[[wave]], readiness, engine, stanpumpr_drug,
    source_id = if (is.null(s)) NA else source_id,
    evidence_read = if (is.null(s)) "none" else s$review_depth,
    blocking_issue = trimws(paste(base, note)),
    to_obtain = if (!is.null(to_obtain)) to_obtain else
      if (is.null(s) || s$review_depth == "parameters_verified" ||
                    readiness %in% c("complete_not_implemented", "needs_engine")) NA else
      sprintf(if (readiness == "implemented")
                "%s (PMID %s%s): the PDF, to confirm the parameters read from the PubMed Central text."
              else "%s (PMID %s%s): the full text with its tables and supplement.",
              s$citation, s$pmid,
              ifelse(is.na(s$pmcid), "", paste0(", ", s$pmcid))),
    source_url = if (is.null(s)) NA else s$url,
    stringsAsFactors = FALSE)
}

none <- function(model_id, drug, product, route, wave, note)
  m(model_id, drug, product, route, population = "not identified",
    analyte = "not identified", structure = "not identified", wave = wave,
    engine = "unknown", source_id = NA, note = note,
    readiness = "no_source_identified")

registry <- rbind(
  # ---- First wave: carboplatin, high-dose methotrexate, 5-FU, busulfan -----
  m("carboplatin__adult__ekhart2006", "carboplatin", "carboplatin", "IV",
    "178 adults (280 courses), conventional and high dose, mostly normal renal function",
    "ultrafilterable platinum", "linear two compartments; no serum-creatinine estimate of renal function related to clearance",
    "first", "linear", "C01",
    "PDF read (supplied 2026-11-06), Table 2: two compartments, CL 8.33 L/h, V 16.3 L, k12 0.104 /h, k21 0.171 /h, no covariates (Model 1, the best fit). Concentrations are carboplatin equivalents (dose = AUC x 138.8 mL/min in the Discussion). Fitted in creatinine clearance above about 50 mL/min, so it says nothing of renal impairment; its finding that creatinine-based estimates do not predict clearance means a renal covariate must not be grafted on. Decided by Shafer (2026-11-06): neither this model nor Chatelut 1995; the library offers Duffull 1997 (carboplatinDuffull, in the carboplatin group).",
    readiness = "complete_not_implemented"),
  m("carboplatin__ovarian__duffull1997", "carboplatin", "carboplatin", "IV",
    "12 women with ovarian cancer", "intact carboplatin in serum (HPLC)",
    "two compartments, for sequential Bayesian dosing", "first", "linear", "C02",
    "PDF read (supplied 2026-11-06). A complete fitted model with a renal term: Cl (L/h) = 0.15 LBW^0.75 + 0.78 ClCr, Vss 0.38 LBW, V1 0.26 LBW, Clic 0.15 LBW^0.75 (LBW by Pesola; ClCr by Cockcroft-Gault with LBW and creatinine floored at 60 uM, in L/h), geometric means Cl 6.8 L/h, Vss 21.6 L, V1 14.8 L, Clic 4.4 L/h. Only 12 women, 49-68 years, ovarian cancer; serum carboplatin by HPLC. An erratum exists: MEDLINE's record lists 'Erratum in: Cancer Chemother Pharmacol 1997;41(1):91', which has no PMID of its own and so was missed by the PubMed search of 2026-11-06 (found by Gemini's chemotherapy audit of 2026-11-23, F21; confirmed in Europe PMC's MEDLINE mirror). It may settle the Clic 0.15 against Table 2's 4.4 L/h; not yet obtained. Shafer chose this model for the library's carboplatin (2026-11-06). The paper contradicts itself on Clic: equation 5.4 prints 0.15 LBW^0.75 (2.7-3.4 L/h over the study's LBW 48-64 kg), Table 2 a geometric mean of 4.4 L/h, range 3.9-5.0; the 0.15 repeats equation 5.1's non-renal coefficient. Decided (Shafer, 2026-11-06): Table 2's level in the equation's form, 4.4 (LBW/56)^0.75. Clic affects only the distribution phase, not the AUC.",
    readiness = "implemented", stanpumpr_drug = "carboplatin",
    to_obtain = "Duffull 1997 erratum, Cancer Chemother Pharmacol 1997;41(1):91 (no PMID): may settle Clic (equation 5.4 against Table 2)"),
  m("carboplatin__adult__schmitt2009", "carboplatin", "carboplatin", "IV",
    "357 adults, including the underweight and the obese", "carboplatin (analyte to confirm)",
    "a clearance equation in serum creatinine, cystatin C, weight, age and sex; the disposition model is not in the abstract",
    "first", "unknown", "C03",
    "Table 2: CL (mL/min) = 117.8 (Scr/75)^-0.450 (cysC/1.0)^-0.385 (ABW/65)^0.504 (age/56)^-0.366 x 0.847^sex (Scr in uM, sex 1 for women).  NO PAPER WILL UNBLOCK THIS ROW, so `to_obtain` is NA: Schmitt 2009's references 9 (Chatelut 2000, PMID 10741287) and 11 (Leger 2002, PMID 11750839) were both obtained and read in full on 2026-11-06 and digested, and they describe the same two-compartment model on the same 103-patient database with volumes proportional to BSA and print no volume or Q.  Only the authors' own database would fix the curve, and a cystatin C field, which the Patient Profile does not have. The typical Vc, Vp and Q were taken from a rich-sampling database and are not printed (Vc and Vp proportional to BSA), so the paper does not fix a curve. The Patient Profile has no cystatin C, and serum creatinine is not a substitute for it (the chlorthalidone decision, docs/antihypertensives.md).",
    readiness = "needs_full_text",
    to_obtain = NA),
  m("carboplatin__adult__chatelut1995", "carboplatin", "carboplatin", "IV",
    "adults with cancer", "carboplatin (analyte to confirm)",
    "a clearance equation in creatinine, weight, age and sex (the Chatelut formula); whether the paper gives volumes was not established",
    "first", "unknown", "P02",
    "PDF read (supplied 2026-11-06). The clearance formula, CL (mL/min) = 0.134 weight + 218 weight (1 - 0.00457 age)(1 - 0.314 sex)/creatinine (uM), sex 1 for women, fitted in 34 patients (creatinine 56-353 uM) and validated prospectively in 36; Table 2 gives only the means of individual two-compartment fits (CL 107 mL/min, distribution half-life 8 min, elimination half-life 3.8 h, Vdss 28 L), which close a two-compartment model by derivation. The paper does not state the creatinine assay, but Leger 2002 (PMID 11750839, PDF read 2026-11-06) says the formula was developed with an ENZYMATIC assay (creatinine amidohydrolase), and that a Jaffe creatinine must be corrected before use, Scr = (Jaffe - 1.6)/1.08 uM (its NONMEM covariate analysis put the Jaffe value 11.6% too high); an earlier note here guessed Jaffe, which was wrong. Leger prints no typical Vc, Vp or Q either. Do not splice its clearance into another source's volumes. Decided by Shafer (2026-11-06): Duffull 1997 is offered instead; see the Ekhart 2006 row.",
    readiness = "complete_not_implemented"),
  m("carboplatin__children__peng1995", "carboplatin", "carboplatin", "IV",
    "children with cancer", "carboplatin (analyte to confirm)",
    "two compartments per m2 (Table 2's lognormal population means, the Bayesian prior): V 5.09 L/m2, k10 0.0206, k12 0.0253, k21 0.0185 /min, i.e. CL 6.3 L/h/m2; no covariate",
    "first", "linear", "P03",
    "PDF read (supplied 2026-11-17). Ultrafilterable platinum by atomic absorption, as carboplatin. The prior came from 22 children of an earlier study (ref 21, ages not printed here; 16 fitted with two compartments by ADAPT II maximum likelihood, 6 by MAP), validated in 23 children 1 month-18 years (5-63 kg, GFR 42-213 mL/min/1.73 m2), whose model-independent clearance had a median of 88 mL/min/m2 (5.3 L/h/m2, range 51-129). No renal term in the model: the paper's renal dosing equation, CL = GFR + 0.36 BW, is separate. Against carboplatinPediatric (Duong 2019) the prior's clearance is 40-50% higher at 0.5, 5 and 14 years (2.24 against 1.51, 4.64 against 3.13, 9.40 against 6.72 L/h), and its validation set's median 13-25% higher. [decision, asked 2026-11-17] A candidate of the carboplatin group would be chosen for children the two current models do not contain (under 1.7 and from 8.3 to 18 years), which are where Duong 2019 is now chosen as the nearest: the source population of the prior itself is not printed, and its clearance disagrees with Duong's. Decided by Shafer (2026-11-17): yes, a candidate of the carboplatin group, with the validation set's ranges (1 month-18.4 years, 5-63 kg).",
    readiness = "implemented", stanpumpr_drug = "carboplatinPeng"),
  m("carboplatin__children_neuroblastoma__duong2019", "carboplatin", "carboplatin", "IV",
    "51 children with high-risk neuroblastoma, high-dose conditioning", "carboplatin (analyte to confirm)",
    "two compartments allometric in weight (CL, Q x (WT/WT_STD)^0.75, volumes x WT/WT_STD): CL 2.7 L/h, VC 8.3 L, Q 0.23 L/h, VP 0.74 L",
    "first", "linear", "C04",
    "PDF read (supplied 2026-11-06). High-dose conditioning only. WT_STD is not printed; 15.5 kg on Shafer's decision (2026-11-06), with which Table 4's carboplatin exposures reproduce (14.5, the printed median, puts them 2-7% low). Measured GFR, creatinine, age, sex and BSA not retained; Q and VP essentially unidentified. The handoff named the first author Nath; PubMed's is Duong.",
    readiness = "implemented", stanpumpr_drug = "carboplatinPediatric"),

  m("methotrexate__adult__ibarra2023", "methotrexate", "methotrexate (high dose)", "IV",
    "243 adults (693 courses), 18-88 years, 0.5-13.4 g/m2 over 3-24 h",
    "methotrexate",
    "three mammillary compartments allometric in weight: CL 5.92 L/h x (SCRpop/SCR)^0.694 x (albumin/4)^0.594, V1 14.4 L, Q2 0.571 L/h, V2 3.55 L, Q3 0.0365 L/h, V3 2.09 L",
    "first", "linear", "P12",
    "PDF read (supplied 2026-11-06). Table 2 reproduces the paper's half-lives (1.46, 4.93, 39.9 against 1.5, 4.9, 40 h) and Vss (20.0 L). SCRpop is not printed; the Methods' healthy-adult means 0.92 and 0.77 mg/dL are taken. 68% of courses were hypoalbuminaemic. [decided 2026-11-06, Shafer] An albumin field was added; Ibarra's (albumin/4)^0.594 and Taylor's severe-hypoalbuminaemia factors read it.",
    readiness = "implemented", stanpumpr_drug = "methotrexate"),
  m("methotrexate__mixed__blackman2026", "methotrexate", "methotrexate (high dose)", "IV",
    "145 adults 18-84 years (training set of 208), 42-141 kg, BSA 1.32-2.66 m2", "methotrexate",
    "three compartments: CL 9.41 L/h x (BSA/1.97)^0.61 x (SCR/68.08 umol/L)^-0.56 x exp(0.01 female), V1 30.67, Q2 0.87, V2 5.62, Q3 0.14, V3 10.60, every volume and Q x BSA/1.97",
    "first", "linear", "P13",
    "PDF read (supplied 2026-11-10). Complete, but the model selector would never choose it: Ibarra 2023 (243 adults 18-88) contains every patient Blackman studied and is larger, so adding it as a candidate would change no curve. Sampled from 24 h (troughs), so Q2 and Q3 are weak; no assay or BSA formula named; the sex term (1%, interval spanning zero) is called significant.",
    readiness = "complete_not_implemented"),
  m("methotrexate__pediatric_all__taylor2020", "methotrexate", "methotrexate (high dose)", "IV",
    "772 children with ALL (Nordic protocol), 24-h infusions", "methotrexate",
    "three compartments per 1.73 m2, linear in BSA: CL 11 L/h x (SCr/29 umol/L)^-0.247, V1 16.5 L, Q2 0.602 L/h, V2 4.55 L, Q3 0.111 L/h, V3 13.1 L",
    "first", "linear", "C12",
    "PDF read (in the archive, 2026-11-17). The model behind MTXPK.org: 772 children 1-18.8 years (7.2-105 kg, BSA 0.4-2.31 m2) in the Nordic ALL protocols, 31,672 levels, 0.6-10.1 g/m2 over 24 h; serum creatinine time-varying in the fit. At a 4-year-old of 17.8 kg (BSA 0.745 m2, SCr 0.33 mg/dL) its clearance is 4.74 L/h against the library's Taylor 2023 (methotrexatePediatric) 4.00 L/h. Taylor 2023 is its successor from the same group (1668 patients, 0.1-32.3 years) and contains every patient it does, so the selector would never choose it. A simulation must not replace measured levels or rescue guidance (G03, G04). Not implemented.",
    readiness = "complete_not_implemented"),
  m("methotrexate__pediatric_aya__taylor2023", "methotrexate", "methotrexate (high dose)", "IV",
    "1668 children, adolescents and young adults, 0.1-32.3 years, ALL, osteosarcoma and NHL",
    "methotrexate",
    "three mammillary compartments (ADVAN11 TRANS4) per 1.73 m2 (Mosteller): CL 8.24 L/h x (creatinine/40 uM)^-0.26, V1 22.1 L, Q2 0.225 L/h, V2 2.19 L, Q3 0.0342 L/h, V3 6.07 L; short infusion CL x 1.05, Down syndrome CL x 0.84, severe hypoalbuminaemia Q2 x 1.17 and Q3 x 1.34, pleural effusion V1 x 1.06 and V2 x 1.43",
    "first", "linear", "C13",
    "PDF read (Shafer placed it on Google Drive, 2026-11-06), with the supplement. Table 2's footnote calls Q3 the clearance between V2 and V3, but the Methods state ADVAN11 (mammillary) and the supplement agrees, so the footnote is a misprint; equation 3 prints Down syndrome 0.83 against Table 2's 0.84. Down syndrome, effusion and infusion length are not Patient Profile fields and are held at the reference (long infusion: a short one clears 5% faster); severe hypoalbuminaemia reads the Serum albumin field (2.5 g/dL or less), added 2026-11-06. Reproduces Table 5's 24-h mean concentration for 5 g/m2 over 24 h (85.9 against 84.8 uM).",
    readiness = "implemented", stanpumpr_drug = "methotrexatePediatric"),
  m("methotrexate__pediatric_all__aumente2006", "methotrexate", "methotrexate (high dose)", "IV",
    "49 children with ALL, 0.5-17 years", "methotrexate",
    "two compartments: under 10 years CL 0.287 WT^0.876 L/h, V1 0.465 WT L; from 10 years CL 0.149 WT, V1 0.437 WT; k12 0.0155, k21 0.0724 /h (Table III)",
    "first", "linear", "C14",
    "PDF read (supplied 2026-11-17). 49 children 0.5-17 years (7.5-80 kg), 3 g/m2 courses; 37 index, 12 validation. The age split makes clearance jump at 10 years (22% at 30 kg). Serum creatinine, urine pH and BSA were tested and not retained. Taylor 2023 (1668 patients, 0.1-32.3 years) contains every child it does, so the selector would never choose it. Not implemented.",
    readiness = "complete_not_implemented"),
  m("methotrexate__infant_all__beechinor2019", "methotrexate", "methotrexate (high dose)", "IV",
    "71 infants with ALL", "methotrexate",
    "two compartments, allometric weight only; high interoccasion variability", "first", "linear", "C15",
    "Infants only; do not extend older children's models into infancy. Its supplement's two figures (supplied 2026-11-06) show weight-normalised clearance near 0.27 L/h/kg without trend in age (2-15 months) or treatment cycle, and a visual predictive check. Article read in full 2026-11-16 (PDF supplied): Table 2, per 70 kg, CL 11.0 L/h, Vc 63.4 L, Vp 13.6 L, Q 0.13 L/h, allometric weight (0.75 on CL and Q, 1 on volumes, fixed); 71 infants under 366 days born after 36 weeks, 3.0-12.1 kg, 4 g/m2 over 24 h (COG P9407); no renal or maturation term (eligibility CrCl > 70 mL/min/1.73 m2). At 7.6 kg the 24-h level is about 63 uM against the observed 61.5. [decision, asked 2026-11-16] Whether to add it as the infants' candidate of the methotrexate group: Taylor 2023 (1668 patients, 0.1-32.3 years) includes infants and is larger, so the selector never chooses it unless infancy is made a rule of its own.",
    readiness = "complete_not_implemented"),

  m("fluorouracil__adult__terret2000", "fluorouracil", "fluorouracil", "IV",
    "21 adults with colorectal cancer (40-79 years, 48-97 kg, BSA 1.46-2.00 m2)", "5-FU",
    "two compartments with Michaelis-Menten elimination: Vc 12.7 L, k12 5.35, k21 5.69 /h, Vmax 831 mg/h/m2 x BSA (Dubois), Km 5.57 mg/L (day 1)",
    "first", "michaelis_menten", "P08",
    "PDF read (supplied 2026-11-07), complete for day 1; not implemented. Reproduces its own peak (30.1 against 31.3 mg/L) and end-of-infusion level (0.193 against 0.178). The day-2 rise in Km (6.08 to 9.83 mg/L, a DPD covariate) and the liver-metastasis covariate have no field. A selector candidate beside Briki and Tan.",
    readiness = "complete_not_implemented"),
  m("fluorouracil__adult__tan2026", "fluorouracil", "fluorouracil", "IV",
    "140 Dutch adults from four prospective studies, 46-h infusions with or without a bolus", "5-FU",
    "two compartments with Michaelis-Menten elimination alone: Vmax 1900 mg/h x (BSA/1.94)^1.14, Km 8.04 mg/L, V1 19.7 L, Q 52.4 L/h, V2 15 L",
    "first", "michaelis_menten", "P09",
    "PDF read (supplied 2026-11-06). The library's second 5-FU drug, beside Briki 2026. Reproduces Table 3's median AUCs (20.8, 28.7 and 23.6 against 21, 29 and 24 mg h/L for 2400 mg/m2 over 46 h alone, after 400 and after 200 mg/m2 bolus). BSA formula not stated; Mosteller used. DPYD tested and not retained.",
    readiness = "implemented", stanpumpr_drug = "fluorouracilTan"),
  m("fluorouracil__adult__briki2026", "fluorouracil", "fluorouracil", "IV",
    "726 patients from three studies (individual-patient meta-analysis)", "5-FU",
    "two compartments with parallel Michaelis-Menten and linear elimination; the authors' alternative model (supplement Table S3): lean body mass and age on Vmax, BSA on CL, weight on V2",
    "first", "michaelis_menten", "P10",
    "Run by advanceMichaelisMenten() with clLinear and one peripheral compartment. First read in the PubMed Central text, whose Table 3 had lost its subscripts; the PDF's Table 3 and printed equations confirm every identification. Since 2026-11-25 the supplement's Table S3 model, lean body mass on Vmax in place of sex (Shafer's decision), read from the supplement's Word file. DPD deficiency is not represented.",
    readiness = "implemented", stanpumpr_drug = "fluorouracil"),

  m("busulfan__infant_adult__mccune2014", "busulfan", "busulfan", "IV",
    "1610 HCT recipients, 0.1-66 years (92% under 20)", "busulfan, plasma",
    "two compartments; theory-based allometry on normal fat mass (fat fractions 0.509 CL, 0.203 V); maturation of clearance by postmenstrual age (TM50 45.7 weeks, Hill 2.3); V1 and V2 7% higher in women; clearance x 0.932 from 6 h and x 0.919 from 36 h",
    "first", "linear", "P23",
    "Table 2 transcribed from the PDF by Shafer (2026-11-06): CL 11.4 L/h per 62 kg NFM, V1 13.9 L and V2 29.9 L per 59 kg NFM, Q 135.2 L/h. The clearance steps run through courseSteps on the event engine. Table S7's worked example does not follow the FFM equation the Methods state (49.7 against 56.1 kg for its 70-kg man); the stated equation is used.",
    readiness = "implemented", stanpumpr_drug = "busulfan"),
  m("busulfan__hct__langenhorst2020", "busulfan", "busulfan", "IV",
    "HCT recipients 0-73 years", "busulfan",
    "semi-mechanistic glutathione depletion driving a time-varying clearance; age over 40 an effect",
    "first", "new_engine", "C35",
    "PDF read (supplied 2026-11-06). A depletion state is a mechanism the engine lacks; not to be generalised to every regimen. Its empirical predecessor (a stepwise day-1 versus later clearance) is the source to look at for a PK-event version.",
    readiness = "needs_engine"),

  # ---- Second wave ---------------------------------------------------------
  m("paclitaxel__adult__joerger2006", "paclitaxel", "paclitaxel (solvent-based)", "IV",
    "168 adults with solid tumours (82 women), 100-250 mg/m2 over 3 h", "total plasma paclitaxel",
    "three compartments: saturable elimination (VMEL 37.4 umol/h x 1.2^male x (BSA/1.8)^0.842 x (bilirubin/7)^-0.167 x (age/56)^-0.352, KMEL 0.53 umol/L), saturable transport to a first peripheral compartment held as an amount (VMTR 169 umol/h x 1.2^male x (BSA/1.8)^0.911, KMTR 0.826 umol/L x 2.11^male) returning at first order (K21 1.15 /h x 0.893^male), linear distribution to a second (Q 20.1 L/h x (BSA/1.8)^0.724, V3 252 L x (BSA/1.8)^1.17), V1 12.8 L",
    "second", "michaelis_menten", "P17",
    "PDF read on the page images (2026-11-06). Run by advanceMichaelisMenten() with its saturableDistribution block, added for this drug (Shafer's decision, 2026-11-06). The ODEs are not printed; reconstructed from the text, they reproduce the paper's simulations (175 mg/m2 over 3 h at BSA 1.8: woman Cmax 3.83 umol/L, 17.7 h above 0.1 umol/L; man 3.29, 13.0 h; Figs. 3-4). The Results swap the KMEL and KMTR labels (Table 2 and Eq. D are right) and the Methods give Q in L/min (L/h is right). Bilirubin (no Patient Profile field) held at 7 umol/L; BSA formula not stated, Mosteller used; age floored at 18. Not transferable to nab-paclitaxel.",
    readiness = "implemented", stanpumpr_drug = "paclitaxelJoerger"),
  m("paclitaxel__adult__crombag2019", "paclitaxel", "paclitaxel (solvent-based)", "IV",
    "684 adults 18-84 years (383 women; 166 aged 70 or more), 1- or 3-h infusions of 38-290 mg/m2", "total plasma paclitaxel",
    "Joerger's three compartments refitted: VMEL 31.7 umol/h x 1.12^male x (BSA/1.8)^1.41 x (bilirubin/7)^-0.17 x (age/61)^-0.31, KMEL 0.46 umol/L, VMTR 177 umol/h, KMTR 1.63 umol/L, K21 1.20 /h, Q 16.6 L/h, V3 267 L, V1 12.0 L; covariates on VMEL only",
    "second", "michaelis_menten", "N13",
    "PDF read (supplied 2026-11-13). The pooled NKI, Erasmus MC and prospective data, Joerger 2006's patients among them; Table II's covariate model with age. Reproduces the text's 5% fall in VMEL per decade. Implemented as a candidate of the paclitaxel group (R/modelSelection.R), which chooses it over Joerger 2006 for adults within its range (684 patients against 168); Janssen 2021's pregnancy factors apply to its own parameters. Bilirubin held at 7 umol/L; BSA formula not stated, Mosteller used; V1, V3, VMTR, KMTR, K21 and Q fixed in both switch positions.",
    readiness = "implemented", stanpumpr_drug = "paclitaxelCrombag"),
  m("cisplatin__adult__urien2004", "cisplatin", "cisplatin", "IV",
    "43 adults with cancer", "unbound (ultrafilterable) and total plasma platinum",
    "unbound platinum in two compartments (V1 23.4 L x (BSA/1.7)^1.60, CL 35.5 L/h x (BSA/1.7)^0.83 x (CLCr/81)^0.36, Q 8.64 L/h, V2 12.0 L) binding irreversibly to proteins, a metabolite with fm/Vm 0.017 /L and CLm0/Vm 0.014 /h",
    "second", "linear_metabolite", "P04",
    "PDF read (supplied 2026-11-06). Table 4's V1 exponent 1.60 is used, on Shafer's decision (2026-11-06); the text's 2.3 belongs to the separate total-platinum model. Doses in mg of cisplatin, concentrations of platinum, as fitted (the unconverted reading reproduces the figures). Serum protein (70 g/L) and the dose per m2 (25 mg/m2, a regimen covariate) are held; they act only on binding.",
    readiness = "implemented", stanpumpr_drug = "cisplatin"),
  m("cisplatin__adult__thompson2025", "cisplatin", "cisplatin", "IV",
    "33 adults 32-75 years, BSA 1.4-2.6 m2, randomised between 5-HT3 antagonists", "unbound and bound platinum",
    "two compartments for unbound platinum forming one compartment of bound platinum (the Urien 2004 structure); visit on V1 and lorazepam on Q",
    "second", "linear_metabolite", "P05",
    "PDF read (supplied 2026-11-10). Combined model: V1_u 31.2 L (x e^2.04 at the first visit), V2_u 484 L, CL2_u 64.0 L/h (x e^0.298 with lorazepam), V1_b 1.10 L, CL1_b 0.508 L/h, fb 0.990, CL1_u 1.64 L/h. Whether 1.64 is the total unbound clearance or its non-binding part is ambiguous; only the former reproduces Figure 5, and even then it is a twentieth of Urien's 35.5 L/h. Covariates (first cycle, lorazepam) have no Patient Profile field. READ AND REJECTED, and the question is closed (Shafer, 2026-11-25, Group B item 16): Urien 2004 is kept and no Thompson parameter set is used. The authors call their own covariate models poor and the numbers are the argument -- V2_u 1.19e9 L with CV 709% in the first covariate attempt, CVs over 20% for all six final parameters, V1_b 1.10 L (CV 42%) against 7.37 L in the base combined model, and eta shrinkage of 0.92-0.98 on V2_u and 0.88 on CL1_b. Those figures are recorded here so the question is not reopened by an audit that reads only the abstract.",
    readiness = "complete_not_implemented"),
  m("cisplatin__children__erdlenbruch2001", "cisplatin", "cisplatin", "IV",
    "12 children (25 courses)", "free platinum",
    "two compartments fitted to each child (TopFit), not a population model: Table 2's means (n 12) t1/2 alpha 0.36 h, beta 25.9 h, CL 135 mL/min/m2, Vss 126 L/m2, which close V1 7.05, V2 119 L/m2, Q 5.3 L/h/m2",
    "second", "linear", "N01",
    "PDF read (supplied 2026-11-16). 12 children 5-19 years, 25 courses of 75-120 mg/m2 over 1-72 h; free platinum by perchloric-acid deproteinisation (90% of ultrafiltrate values), Pt or cisplatin basis unstated; Table 2's spread labelled SEM but SD by its own abstract; three Ae% values do not reproduce. Its free-Pt clearance is 0.58 of Peng 1997's, and its 26-h terminal phase is near the assay limit. Not Urien's analyte or structure (no bound platinum). [decision, asked 2026-11-16] Whether a children's cisplatin candidate should be built from it, or none until a population model exists.",
    readiness = "complete_not_implemented"),
  m("cisplatin__children__peng1997", "cisplatin", "cisplatin", "IV",
    "21 children, 24-h infusions", "free platinum",
    "one compartment per child (ADAPT): Table 2 means CL 231 mL/min/m2, V 12.5 L/m2 (t1/2 39 min) of ultrafilterable platinum, in cisplatin equivalents",
    "second", "linear", "N01b",
    "PDF read (supplied 2026-11-16). 21 children 0.5-19.3 years, 50-120 mg/m2 over 24 h. Free platinum fell below the limit 2-3 h after the infusion, so no slow phase is observable; no covariates (not GFR, albumin or course). A cross-check for a children's model, not one itself.",
    readiness = "complete_not_implemented"),
  m("cisplatin__children__evans1982", "cisplatin", "cisplatin", "IV",
    "14 children and adolescents", "platinum",
    "a physiological flow-limited model and an operational model (parent one compartment converting to two-compartment 'metabolite' platinum), partly built from dog and in-vitro constants",
    "second", "linear", "N01c",
    "PDF read on the page images (supplied 2026-11-16). 14 patients, 90 mg/m2 over 6 h; demographics and assay deferred to Crom 1981. Its conversion constant is an in-vitro aquation rate and its biliary clearance a dog's; the operational model's terminal half-life (about 73 h) misses the measured 44.4 h. Historical; no candidate.",
    readiness = "complete_not_implemented"),
  m("cyclophosphamide__highdose__dejonge2005", "cyclophosphamide", "cyclophosphamide", "IV",
    "adults, high-dose cyclophosphamide, thiotepa and carboplatin", "cyclophosphamide, 4-hydroxycyclophosphamide, 2-dechloroethylcyclophosphamide, phosphoramide mustard",
    "two compartments (CL 3.03 L/h before induction, V 43.7 L, k37 0.0509, k73 0.00833 /h): 75% of CL through an enzyme induced at zero order (kenz1 0.0223 /h) and inactivated by thiotepa (kass 0.179, kdiss 0.374), 5% through a second (kenz3 0.0198 /h), 20% renal; 4OHCP, PM and 2DCECP one compartment each",
    "second", "new_engine", "P06",
    "PDF read (supplied 2026-11-13). 35 adults 16-59 years (70 courses), 1000-1500 mg/m2 daily for 4 days with thiotepa and carboplatin. Its enzymes rise at ZERO order while cyclophosphamide is present and never turn over (Table 2, eqs 10 and 13), which the autoinduction block (a turnover model) does not carry, and every parameter was fitted with thiotepa present, so a cyclophosphamide-alone curve is the mechanistic model with thiotepa set to zero, never observed. With 35 patients it would not displace Joerger 2007 (59) under the selector except at 16-17 years. Not implemented.",
    readiness = "needs_engine"),
  m("cyclophosphamide__breast__hassan1999", "cyclophosphamide", "cyclophosphamide", "IV",
    "women with breast cancer", "cyclophosphamide",
    "two compartments with a non-inducible (1.14 L/h) and an inducible (1.76 L/h) clearance, the drug raising the enzyme's production; enzyme turnover half-life 24 h",
    "second", "michaelis_menten", "P07",
    "PDF read (supplied 2026-11-17). 14 women 33-58 years, 96-h infusion of 6 g/m2 with thiotepa and carboplatin. Table 1: CLind 1.76 and CLnon 1.14 L/h, V1 9.75 L, V2 21.5 L, Q 12.6 L/h; enzyme degradation kenz 0.670 /day; production kenz (1 + SCP C) with SCP 0.0614 per mg/L (printed \"l mol-1\"; the text's steady states, 16 and 32 mg/L doubling and trebling the enzyme, fix the unit); 4-OH-CP CL 301 L/h, V fixed 30 L. The induction is LINEAR in the concentration, where the autoinduction block takes an Emax (an Emax fitted no better, the paper says), so the block would need a slope term. Every parameter was fitted with thiotepa present, a CYP2B6 inhibitor. With 14 patients it would never be chosen over Joerger 2007 (59). Not implemented.",
    readiness = "complete_not_implemented"),
  m("cyclophosphamide__breast__joerger2007", "cyclophosphamide", "cyclophosphamide", "IV",
    "65 women with breast cancer (with doxorubicin)", "cyclophosphamide",
    "one compartment: CL 4.23 L/h x 1.89^EIAD, V 34.6 L; joined to a neutropenia model",
    "second", "linear", "C08",
    "PDF read (supplied 2026-11-06). EIAD (an enzyme-inducing antiepileptic) held at 0. 4-hydroxycyclophosphamide was not measured and autoinduction cannot be identified from one first-cycle profile. The Methods' L/min and the Results' 4.25 L/h are misprints for Table IV's 4.23 L/h.",
    readiness = "implemented", stanpumpr_drug = "cyclophosphamide"),
  m("cyclophosphamide__neuroblastoma__mccune2009", "cyclophosphamide", "cyclophosphamide", "IV",
    "22 children with neuroblastoma", "cyclophosphamide, 4-hydroxycyclophosphamide, carboxyethylphosphoramide mustard",
    "one compartment, CL_NON 1.83 + CL_IND 1.79 L/h/m2 x an enzyme amount (Emax 5, EC50 0.6 uM fixed, k_enz 0.00657 /h), V 13.1 L/m2, forming 4-hydroxycyclophosphamide and CEPM (measured GFR on their rate constants)",
    "second", "new_engine", "C09",
    "PDF read (supplied 2026-11-10). 22 children 1.3-9.4 years, 8.7-52.8 kg, BSA 0.45-1.47 m2; 400 mg/m2 daily over 30 min for 5 days. The parent's only covariate is BSA; induction accumulates across the course (enzyme half-life 105 h). Implemented 2026-11-10 on the autoinduction block of the Michaelis-Menten engine (Shafer's request), the parent only (the metabolites need measured GFR, which has no field); a candidate of the cyclophosphamide group beside Joerger 2007, chosen for children.",
    readiness = "implemented", stanpumpr_drug = "cyclophosphamideMcCune"),
  m("doxorubicin__adult_child__kontny2013", "doxorubicin", "doxorubicin (conventional)", "IV",
    "adults and children over 3 years (3-73 years, 12-137 kg, BSA 0.6-2.7 m2)", "doxorubicin and doxorubicinol",
    "three compartments: CL 53.3 L/h, V1 17.7 L, Q2 58.7 L/h, V2 1830 L, Q3 21.8 L/h, V3 71.6 L; doxorubicinol one compartment, CL 44 L/h, V 1150 L; every parameter x (1 + 0.643 (BSA - 1.8))",
    "second", "linear_metabolite", "P15",
    "PDF read (supplied 2026-11-07), complete; not implemented. Decided by Shafer (2026-11-10): use the reported CL 53.3 L/h, although the control stream (page image) adds a formation clearance Q4 32.1 L/h on top of it, so doxorubicin is cleared at 85.4 L/h as run. The BSA factor reaches zero at 0.245 m2 and needs a floor; the salt is unstated. The source of Perez-Blanco's fixed volumes. A selector candidate (3-73 years) under the model-selection rule.",
    readiness = "complete_not_implemented"),
  m("doxorubicin__nhl__perezblanco2016", "doxorubicin", "doxorubicin (conventional)", "IV",
    "44 adults with non-Hodgkin lymphoma on R-CHOP", "doxorubicin and doxorubicinol",
    "three compartments (CL 62.4 L/h, V1 17.7, V2 1830, V3 71 L fixed from Kontny 2013, Q2 50.7, Q3 28.4 L/h) forming two-compartment doxorubicinol (Fm 0.22, CLm 26.8 L/h, V4 79.8, V5 653 L fixed, Q5 424 L/h); no covariates",
    "second", "linear_metabolite", "P16",
    "Tables read in the PubMed Central text (2026-11-07) and confirmed on the PDF page images (papers/digests/PMID_27447545.md, 2026-11-17): every parameter the model uses matches Table 2 on the rendered page. Added as a third doxorubicin model on Shafer's decision (2026-11-09), as doxorubicinPerezBlanco with doxorubicinolPerezBlanco. The fixed volumes are cited to the wrong reference (Rudek; Kontny is ref 15); sampling ends 3 h after the infusion, so the terminal phase is the fixed volumes'. Doses as labelled with no conversion and mwRatio 1, as the paper's own mass arithmetic. Table 3's total-AUC unit is a misprint (mg.h/L).",
    readiness = "implemented", stanpumpr_drug = "doxorubicinPerezBlanco",
    to_obtain = paste("PubMed Central HTML of Table 1 (PMC5099548): the PDF's Table 1 prints",
                      "the row \"66 (15), 26-84\" with no label, and the model-selection range",
                      "for doxorubicinPerezBlanco takes it as age in years. The PDF cannot",
                      "settle the label; everything else is confirmed on it.")),
  m("doxorubicin__breast__joerger2007", "doxorubicin", "doxorubicin (conventional)", "IV",
    "65 women with breast cancer (with cyclophosphamide)", "doxorubicin and doxorubicinol",
    "two compartments forming one-compartment doxorubicinol: CL 47.6 L/h x (BSA/1.8)^1.4 x (AST/21)^-0.24 x (age/56)^-0.54, V1 12.3 L, Q 60.3 L/h, V2 421 L; CL_DOL/fm 108 x (CLcr/80)^0.54 L/h, V3/fm 1580 L",
    "second", "linear_metabolite", "C08",
    "PDF read (supplied 2026-11-06). AST has no Patient Profile field and is held at 21 U/L. Doses as the hydrochloride (Table VII's mean AUC is reproduced with it, missed by 8% with the base), so the volumes and clearances are divided by 0.937. Sampling stopped at 24 h, so the terminal half-life (11 h) is short of the usual 20-48 h.",
    readiness = "implemented", stanpumpr_drug = "doxorubicin"),
  m("doxorubicin__children__voller2015", "doxorubicin", "doxorubicin (conventional)", "IV",
    "94 children 0-18 years", "doxorubicin and doxorubicinol",
    "three compartments and one doxorubicinol compartment (fM 0.5 fixed); every parameter x (1 + 1.30 (BSA - 0.77)); CL 24.1 L/h/m2 at the median child x (1 + (age/5.32)^0.286)/2",
    "second", "linear_metabolite", "C39",
    "PDF read; Eq. 1 confirmed on the page image (2026-11-06). The only source for children under 3 years. Reproduces its three printed clearances (24.1, 12.0, 29.1 L/h/m2). The BSA formula is in the unread supplement (Mosteller used); the dose basis is not stated (doses as labelled).",
    readiness = "implemented", stanpumpr_drug = "doxorubicinPediatric"),
  m("vincristine__children__nijstad2022", "vincristine", "vincristine (conventional)", "IV",
    "206 patients 0.04-33.9 years (25 under 1 year)", "vincristine",
    "two compartments (CL 30.6 L/h x (WT/70)^0.75, Vc 5.39 L x WT/70, Q 63.2 L/h x (WT/70)^0.75, Vp 400 L x WT/70) with saturable binding to beta-tubulin from the central amount (Bmax 0.525 mg x WT/70 x (age/18)^-0.199, kon 1300 /h fixed, koff 11.5 /h); unbound central concentration observed",
    "second", "michaelis_menten", "P18",
    "PDF read on the page images and the supplement's Table S1 (2026-11-06). Run by advanceMichaelisMenten() as rapidBinding (the binding at quasi-equilibrium, kd = Bmax koff/kon/Vc) with the option plotted = \"unbound\", added for this drug (Shafer's decision, 2026-11-06): kon is beyond the Runge-Kutta step's stability, and the reduction is within 1.1% of the full binding ODE at 5 min and 0.8% from 30 min (test-drugs-vincristinePediatric.R). AUC = dose/CL (mass balance). Age floored at 0.04 years, the youngest studied. [decision] kon and koff taken as not allometrically scaled (the Methods say every parameter was; Table II labels only CL, Q, Vc, Vp as 70-kg values). [decision] Doses as labelled (vincristine sulfate), the paper never converting to the base. Not exclusively paediatric, but not an adult lymphoma model either. Intravenous only: never intrathecal.",
    readiness = "implemented", stanpumpr_drug = "vincristinePediatric"),
  m("vincristine__lymphoma__igarashi2021", "vincristine", "vincristine (conventional)", "IV",
    "30 adults with malignant lymphoma (R-CHOP)", "vincristine",
    "three compartments: CL 31.1 L/h x (BSA/1.60)^1.74 x (age/60)^-0.485, V1 13.2 L, Q2 60.2 L/h, V2 33.9 L (both fixed), Q3 81.1 L/h, V3 544 L",
    "second", "linear", "C31",
    "PDF read (supplied 2026-11-06). Reproduces its 1.7- and 0.8-fold covariate checks and Table 3's exposures. The BSA formula and the dose basis (sulfate or base) are not stated; Mosteller and the dose as labelled are used. V1 is poorly determined (first sample at 10 min).",
    readiness = "implemented", stanpumpr_drug = "vincristine"),
  m("irinotecan__adult__klein2002", "irinotecan", "irinotecan (conventional)", "IV",
    "adults with cancer", "irinotecan, SN-38, SN-38 glucuronide",
    "irinotecan in three compartments (Vc 5.52 L, k10 4.56, k12 57.8, k21 2.58, k13 1.96, k31 0.0812 /h) forming SN-38 (two compartments, Vc/Fmsn 200 or 466 L in a two-group mixture, k10 2.52, k12 2.6, k21 0.0584 /h) forming SN-38G (one compartment)",
    "second", "linear_metabolite", "P19",
    "PDF read (supplied 2026-11-06); implemented on Shafer's choice (2026-11-06) as irinotecan forming SN-38, SN-38G not carried (a third generation). Reproduces the printed CL, Vss and half-lives. The 466-L SN-38 group is used: Table I's mixture proportions appear swapped against Fig 2 and the validation set, and that group's Fmsn was fixed (12%). The covariate effects are printed only as percentages that contradict Table I's references and cannot be rebuilt; none is applied.",
    readiness = "implemented", stanpumpr_drug = "irinotecan"),
  m("irinotecan__crc__oyagairiarte2019", "irinotecan", "irinotecan (conventional)", "IV",
    "adults with metastatic colorectal cancer", "irinotecan and metabolites",
    "irinotecan two compartments (V1 52.5, V2 145 L, Q 225 L/h) cleared ENTIRELY to SN-38 (CL 46.9 L/h); SN-38 one compartment (V 0.01 L, CL 3730 L/h) to SN-38G, two compartments (V4 392, V5 6455 L, Q2 619, CL 441 L/h), with a one-way return Q3 270 L/h from SN-38G's peripheral compartment to SN-38",
    "second", "new_engine", "P20",
    "PDF read (supplied 2026-11-17). 20 patients, 53 FOLFIRINOX cycles; Pmetrics, nonparametric (Table 2's means printed, medians beside them); no covariate retained. Not usable: every mg of irinotecan cleared becomes SN-38 (no other elimination, where the conversion is a few per cent), so SN-38's volume collapses to 0.01 L (shrinkage 83%) and its clearance to 3730 L/h; Q3 is a one-way flow from a 6455-L compartment (shrinkage 61%). Klein 2002 is kept. Not implemented.",
    readiness = "complete_not_implemented"),
  m("irinotecan__adult__xie2002", "irinotecan", "irinotecan (conventional)", "IV",
    "109 adults", "irinotecan, SN-38, SN-38 glucuronide",
    "irinotecan three compartments proportional to BSA (CL 16.9, Q2 61.0, Q3 4.75 L/h/m2; V1 36.7, V2 35.9, V3 67.9 L/m2) forming SN-38 (two compartments, CL/Fm 712, Q2/Fm 1530 L/h, V1/Fm 408, V2/Fm 71600 L) forming SN-38G (two compartments, CL/Fm 66.8, Q2/Fm 23.9 L/h, V1/Fm 37, V2/Fm 48.4 L)",
    "second", "linear_metabolite", "C40",
    "PDF read (supplied 2026-11-17). 109 adults 34-75 years (38-115 kg, BSA 1.29-2.40 m2), 100-350 mg/m2 over 0.75-2.25 h, 44 with a second course; fitted sequentially (irinotecan's parameters fixed for SN-38's, SN-38's for SN-38G's). Irinotecan CL 31.6 L/h and Vss 263 L at the median BSA. SN-38's V2/Fm of 71,600 L is a terminal tail the 60-h sampling barely defines. Sex and age not significant. NOT ADOPTED, and the question is closed (Shafer, 2026-11-25, Group B item 15). The library's irinotecan stays Klein 2002, his choice of 2026-11-06. Xie has more patients and BSA on every parameter, and the reason for keeping Klein is simply that NOTHING SUGGESTS KLEIN IS FAILING: replacing a working model with another changes this drug's body-size basis from Klein's weight and fat-free mass to per square metre, and a change of basis wants a reason beyond the newer paper having more patients. Recorded as read and complete so that a later audit does not reopen it; the point is that Klein is sound, not that Xie is defective.
      # NOT A REASON, and this row said otherwise until 2026-11-25: that a per-square-metre basis would make irinotecan inconsistent with the rest of the library. It would not. Twenty-three models carry a BSA term, methotrexatePediatric scaling every volume and clearance by BSA/1.73 and fluorouracilBriki carrying BSA on clearance, and temozolomidePanetta, edited in the same pull request, is BSA throughout. Per m2 is ordinary here, especially in chemotherapy. The claim was mine and it was wrong (CodeRabbit on PR #932); it is written down so that nobody reinstates it as grounds for refusing a per-m2 model.",
    readiness = "complete_not_implemented"),
  m("etoposide__adult__nguyen1998", "etoposide", "etoposide", "IV and PO",
    "100 adults 25-85 years (35-106 kg, BSA 1.21-2.64 m2)", "total and unbound etoposide",
    "two compartments: CL (mL/min) = 49.8 (1 - 0.009 protein) WT/SCr[uM] + 33.8 (1 - 0.29 liver metastases)(1 - 0.012 albumin); Vc 5.5 x BSA, Vp 4.1 x BSA L; ka 3.2 /h, lag 14 min, F 66%",
    "second", "linear", "P21",
    "PDF read (supplied 2026-11-07): the intercompartmental clearance is printed nowhere, so the two-compartment model cannot be run. Would also need total serum protein and liver-metastasis status. Clearance at a matched adult 2.02 L/h, beside Krogh-Madsen's 2.12 and Urien's 2.05.",
    to_obtain = NA_character_),
  m("etoposide__children__urien2011", "etoposide", "etoposide", "IV",
    "67 children 14 weeks-16.7 years", "etoposide",
    "two compartments allometric in weight (3/4 on clearances, 1 on volumes, at 70 kg): CL 2.05 L/h, Vc 9.3 L, Q 0.68 L/h, Vp 5.7 L; no dexamethasone or CYP3A/MDR1 effect",
    "second", "linear", "C30",
    "PDF read (supplied 2026-11-06). The handoff named the first author You; PubMed's is Urien. Three misprints, none affecting the model: the Methods give the clearance exponent as 1/4 where the Abstract, Table 3 and the dosing formula give 3/4; Table 3's covariate column prints CL70 for every parameter; and its footnote's 15-kg check, 0.75 L/h, is 0.646 by its own equation. The Abstract's Vc is 9.21 L, Table 3's 9.3 (used).",
    readiness = "implemented", stanpumpr_drug = "etoposidePediatric"),
  m("etoposide__neuroblastoma__duong2019", "etoposide", "etoposide", "IV",
    "51 children with high-risk neuroblastoma", "etoposide",
    "two compartments allometric in weight: CL 0.59 L/h, VC 2.7 L, Q 0.07 L/h, VP 3.8 L at WT_STD",
    "second", "linear", "C04",
    "PDF read (supplied 2026-11-06). WT_STD 15.5 kg on Shafer's decision. VP unidentified (RSE 234%), giving a 42-h terminal half-life.",
    readiness = "implemented", stanpumpr_drug = "etoposideDuong"),
  m("etoposide__aml__kroghmadsen2012", "etoposide", "etoposide", "IV",
    "23 adults with AML", "etoposide",
    "two compartments: CL 0.99 + 0.00996 x CLCR L/h (Cockcroft-Gault) x (1 + 0.00185 (bWBC - median)), Vc 9.13 L x (1 - 0.2793 in women), Q 1.14 L/h, Vp 4.75 L",
    "second", "linear", "C22",
    "PDF read (supplied 2026-11-06); it reports the Q that Nguyen 1998 omits, so it is the adult model. Baseline white cell count is not a Patient Profile field and is held at its (unprinted) median. Table 2's renal slope does not reproduce the text's -30%/+24% or Fig 4's AUCs, which need about 0.0133; the table is used. The handoff named the first author Bogason; PubMed's is Krogh-Madsen.",
    readiness = "implemented", stanpumpr_drug = "etoposide"),

  # ---- Expansion -----------------------------------------------------------
  m("docetaxel__adult__bruno1996", "docetaxel", "docetaxel", "IV",
    "547 adults in phase I and II", "docetaxel",
    "three compartments: CL = BSA x (22.1 - 3.55 AAG - 0.095 age + 0.225 albumin) x (1 - 0.334 HEP12) L/h, V1 8.31 L, k12 1.07, k21 1.74, k13 1.28, k31 0.0787 /h",
    "expansion", "linear", "P24",
    "PDF read (supplied 2026-11-06; an older scan, every number read on the page images). Reproduces Table II's CL 36.7 L/h, Vss 149 L and three half-lives at the mean covariates. AAG (1.46 g/L) and HEP12 (0) have no Patient Profile field and are held; albumin reads the Patient Profile's field. The BSA formula is not named (Mosteller used).",
    readiness = "implemented", stanpumpr_drug = "docetaxel"),
  m("docetaxel__phase2__bruno1998", "docetaxel", "docetaxel", "IV",
    "640 adults in phase II", "docetaxel",
    "no structural parameters: Bayesian estimates with Bruno 1996 (the library's docetaxel) as the prior",
    "expansion", "unknown", "P25",
    "PDF read (supplied 2026-11-07). Prints no model of its own; its first-course medians (CL 36.3 L/h, AUC 4.81 ug.h/mL, peak 3.26) agree with the library's Bruno 1996 docetaxel within 9%, a consistency check rather than a validation since the estimates shrink to that prior. Its elevated-liver-enzyme clearance fall is 27% (ULN-based) against Bruno 1996's 33.4%; the library holds that factor at 0.",
    to_obtain = NA_character_),
  m("oxaliplatin__crc__delord2003", "oxaliplatin", "oxaliplatin", "IV",
    "40 adults with colorectal cancer (oxaliplatin, 5-FU, levofolinic acid)", "ultrafilterable platinum; whole-blood platinum",
    "ultrafiltrate: two compartments, CL = 5.49 BSA + 4.55 BSA (140 - age)(1 - 0.15 female)/SCr L/h, V1 40.8 L, V2 21.0 L, no Q; whole blood: three compartments, CL = 0.28 BSA (1 - 0.058 Hb) L/h, V1 17.9 L, k12 2.97, k21 1.77, k13 0.0747, k31 0.0119 /h",
    "expansion", "linear", "C05",
    "PDF read on the page images (2026-11-06). The ultrafilterable model, the analyte that matters, prints CL, V1 and V2 but never the intercompartmental clearance, and no Q makes Table 2 reproduce Fig. 1, so it cannot be run. The whole-blood model is complete but plots red-cell-bound platinum, largely inactive, and its haemoglobin term reaches zero clearance at 17.2 g/dL (inside the normal range); the authors advise against using it for dosing. Bastian 2003 is the library's model.",
    readiness = "complete_not_implemented"),
  m("oxaliplatin__adult__bastian2003", "oxaliplatin", "oxaliplatin", "IV",
    "56 adults with metastatic cancer", "ultrafilterable platinum, as oxaliplatin",
    "two compartments, CL 14.1 L/h x (BW/71)^1.10 x (SCr/87 umol/L)^-0.57 x 0.60 if female, V1 24.9 L x (BW/71)^1.29, Q 34.8 L/h x (BW/71)^1.01, V2 136 L; a gallbladder store filled at k1B 1.78 /h until TLAG 2 h after each course starts, emptied as a bolus into a gut depot returning at Ka 0.23 /h",
    "expansion", "new_engine", "C06",
    "PDF read on the page images (supplied 2026-11-06). Implemented AS PUBLISHED on Shafer's decision (2026-11-06): the store stops filling at TLAG, the only reading that reproduces the paper's AUC = Dose/CL and its terminal half-lives; Plusquellec & Houin 1992, whose equations it cites, keep the store filling after its last emptying (a sink). A new exact engine, R/advanceBiliaryStore.R. Concentrations taken as oxaliplatin equivalents, which the paper's AUC arithmetic requires.",
    readiness = "implemented", stanpumpr_drug = "oxaliplatin"),
  m("capecitabine__crc__gieschke2003", "capecitabine", "capecitabine", "PO",
    "481 adults with colorectal cancer", "5'-DFUR, 5-FU, FBAL",
    "a linear chain, molar: dose -> 5'-DFUR (ka 1.09 /h, V1 90.6 L, CL1 75.8 L/h) -> 5-FU (V2 17.8 L fixed, CL2 1190 L/h x (ALP/140)^-0.169) -> FBAL (V3 73.6 L x (BSA/1.8)^0.812 x (CLCR/80)^0.394, CL3 27.5 L/h x (CLCR/80)^0.615)",
    "expansion", "linear_metabolite", "C16",
    "PDFs read (Gieschke and Blesch, supplied 2026-11-06). Molar amounts, the only reading that reproduces Table 6. Implemented on Shafer's request as 5'-DFUR forming 5-FU (capecitabine5FU); FBAL, the third step, needs a cascade engine and is not carried; ALP held at 140 U/L.",
    readiness = "implemented", stanpumpr_drug = "capecitabine"),
  m("capecitabine__elderly__daherabdi2014", "capecitabine", "capecitabine", "PO",
    "20 patients 75-92 years and 40 younger adults", "capecitabine and three metabolites",
    "four sequential compartments: ka 1.86 /h (x 0.45 at 75 years and over), tlag 0.31 h, V1 292 L, CL10 214, CL12 13.6 L/h, k23 10.9, k34 6.0, k40 77.1 /h (x 0.77 from day 15)",
    "expansion", "new_engine", "C17",
    "PDF read (supplied 2026-11-10). 20 patients 75-92 years and 40 adults 30-73. No metabolite volume is printed (only rate constants), so 5'-DFUR and 5-FU concentrations cannot be formed without Urien 2005's convention; the 5-FU step is a per-occasion switch; both covariates' bootstrap intervals include 1. The library's Gieschke 2003 is kept.",
    to_obtain = NA_character_),
  m("gemcitabine__lung__tham2008", "gemcitabine", "gemcitabine", "IV",
    "56 Asian adults with lung cancer", "gemcitabine, dFdU, intracellular dFdCTP",
    "gemcitabine in two compartments (V1 2.96 L, V2 47.6 L, Q 156 L/h, CLG 305.2 L/h per 70 kg/1.76 m) forming dFdU (73%; one compartment, 52.6 L, 21.5 L/h) and PBMC dFdCTP (23%); lean body mass by Janmahasatian, as the 2015 erratum corrects",
    "expansion", "linear_metabolite", "C18",
    "PDF and erratum read (supplied 2026-11-06). The LBM constants and exponents are not printed: ffmAlSallami() (Janmahasatian in adults; Shafer's choice) with the male standard (56.13 kg), exponents 0.75/1. Intracellular dFdCTP (a second metabolite, not a plasma concentration) and the unselected saturable variant are not carried.",
    readiness = "implemented", stanpumpr_drug = "gemcitabine"),
  m("gemcitabine__japanese__sugiyama2010", "gemcitabine", "gemcitabine", "IV",
    "250 Japanese adults (35-80 years, 30-80 kg, BSA 1.14-1.97 m2)", "gemcitabine and dFdU",
    "two compartments each: CL 73.7 x BSA x CDA-genotype x S-1 L/h, V1 12.6 L (fixed), Q 37.5 L/h, V2 9.54 L; dFdU CL 11.0 x BSA with age and creatinine, Vm1 15.0 x BSA with age and sex, Qm 58.0 L/h, Vm2 31.7 L; fm 1",
    "expansion", "linear_metabolite", "C19",
    "PDF read (supplied 2026-11-07), complete; not implemented. Needs a CDA genotype (*3 and -31delC) and S-1 co-administration, neither a field. The dFdU creatinine term reaches zero at 2.07 mg/dL and needs a cap; dFdU sampled only 4.5 h. Clearance at 1.8 m2 is 133 L/h, 0.45 of Tham's 305 (the paper's quoted 'Tham 222.8 L/h' is Tham's formation clearance). Dose basis unstated.",
    readiness = "complete_not_implemented"),
  m("cytarabine__children__periclou1996", "cytarabine", "cytarabine", "IV",
    "52 children 2 months-19 years with leukaemia", "cytarabine and Ara-U",
    "Model I (ara-C alone): two compartments, every parameter linear in AGE x BSA: CL 2.59, Q 2.01 L/h, V1 0.48, V2 38.1 L per year-m2 (abstract; Table 1 I-2 prints 2.60, 1.82, 0.46, 34.6); Model II-3 (with ara-U): k12 1.16, k21 0.08 /h, k13 (conversion to ara-U, the only elimination) 1.53 x AGE /h, V1 1.37 L with no size term, ara-U k30 0.41 /h, V3 4.98 L",
    "expansion", "linear_metabolite", "C21",
    "PDF read (supplied 2026-11-07); the Results/abstract estimates CL 2.59, Q 2.01 L/h, Vd1 0.48, Vd2 38.1 L per year-m2, which the model uses, confirmed on the rendered page images (papers/digests/PMID_8995498.md, 2026-11-19). Implemented (2026-11-10) as the children's half of cytarabine, Model I with the Results' estimates, under 19 years, on Shafer's decision to combine it with Krogh-Madsen 2012 for adults under one name, accepting the jump at the boundary. Its limits, stated on the help page: (1) every term is linear in age with no plateau, so CL is 0 at birth and grows without bound; at 18 years it is 38-79 L/h against Krogh-Madsen 2012's adult 272 L/h (a 3.5-7-fold jump at the age boundary); (2) Model I's half-lives are 4 min and 23 h at every age (all four parameters scale together), against the 17 min and 4 h the paper quotes from the two-stage analyses; (3) the abstract and Table 1 disagree; (4) Model II-3 has a central volume of 1.37 L whatever the child's size. Under the model-selection rule it would be cytarabine's candidate for 0.17-19 years beside Krogh-Madsen for adults. Not an intracellular Ara-CTP model.",
    readiness = "implemented", stanpumpr_drug = "cytarabine"),
  m("cytarabine__aml__kroghmadsen2012", "cytarabine", "cytarabine", "IV",
    "23 adults with AML", "cytarabine",
    "two compartments: CL 272 L/h x (1 - 0.0020 (bWBC - median)), Vc 62.8 L, Q 13.7 L/h, Vp 75.4 L",
    "expansion", "linear", "C22",
    "PDF read (supplied 2026-11-06). Implemented (2026-11-10) as the adults' half of cytarabine, from 19 years, on Shafer's decision; white count at the median. Samples fell below the limit after about 2 h, so the terminal phase is weak (Vp RSE 32%).",
    readiness = "implemented", stanpumpr_drug = "cytarabine"),
  m("pemetrexed__phase2__latz2006", "pemetrexed", "pemetrexed", "IV",
    "287 adults from ten phase II trials", "pemetrexed",
    "two compartments: CL 43.0 + 47.2 x CrCL/92.6 mL/min (Cockcroft-Gault), V1 6.13 x BSA^1.32 L, Q 14.5 mL/min, V2 3.38 L",
    "expansion", "linear", "C20",
    "PDF read (supplied 2026-11-06). Reproduces its terminal half-life (3.50 h) and Vss (16.3 L at its own V1). Fitted without folate and B12 supplementation: PK may transfer, toxicity does not. Q is 14.5 mL/min in Table 3 and 14.4 in the text; neither the BSA formula nor the Cockcroft-Gault weight is named (Mosteller and total weight used). The linear clearance's 43 mL/min intercept is untested below a CrCL of about 40 mL/min.",
    readiness = "implemented", stanpumpr_drug = "pemetrexed"),
  m("ifosfamide__sarcoma__kerbusch2000", "ifosfamide", "ifosfamide", "IV",
    "15 adults with soft-tissue sarcoma, 72-h infusion", "ifosfamide",
    "one compartment with enzyme-turnover autoinduction: CL 2.94 L/h x enzyme amount, V 43.5 L, Kenz,out 0.0546 /h, IC50 30.7 uM on enzyme degradation; no covariates",
    "expansion", "new_engine", "C10",
    "PDF read (supplied 2026-11-10). Equations confirmed on the page: dA1/dt = R - CL x A2 x Cp; dA2/dt = Kenz,out (1 - A2 (1 - Cp/(Cp + IC50))), A2(0) = 1; no Imax or Hill term. Simulated, it reproduces Figure 6's peaks (108 and 204 uM after 10 and 20 g). Table 2's AUC unit is g h/L, not uM h, and its 20-g value does not reproduce. 15 adults, 23-72 years, 49-82 kg; no covariates; umol (ifosfamide 261.09 g/mol, not printed). Implemented 2026-11-10 on the autoinduction block of the Michaelis-Menten engine (Shafer's request).",
    readiness = "implemented", stanpumpr_drug = "ifosfamide"),
  m("ifosfamide__sclc__kerbusch2001", "ifosfamide", "ifosfamide", "IV",
    "14 adults with small-cell lung cancer", "ifosfamide, 2- and 3-dechloroethylifosfamide, 4-hydroxyifosfamide",
    "Kerbusch 2000's autoinduction (CL 2.49 L/h, V 46.2 L, Kenz,out 0.114 /h, IC50 21.4 uM) with one-compartment metabolites (F*/V and K: 2DCE 0.0426 /L, 2.22 /h; 3DCE 0.00771 /L, 0.138 /h; 4OHIF 0.0180 /L, 9.90 /h)",
    "expansion", "michaelis_menten", "C11",
    "PDF read (supplied 2026-11-13). 14 adults 44-69 years given 1-h infusions of 1.5-3 g/m2 with paclitaxel and carboplatin. The parent model runs on the existing autoinduction block. Not implemented: with 14 patients it would not displace Kerbusch 2000 (15, 23-72 years, 72-h infusions) under the selector anywhere. [decision, asked 2026-11-13] Whether the infusion schedule should weigh in the choice (this model was fitted to the 1-h infusions in common use, Kerbusch 2000 to 72-h infusions). The dechloroethylated metabolites are inactive; chloroacetaldehyde, released as they form, is the neurotoxic species and is not measured.",
    readiness = "complete_not_implemented"),
  m("melphalan__neuroblastoma__duong2019", "melphalan", "melphalan", "IV",
    "51 children with high-risk neuroblastoma", "melphalan",
    "two compartments allometric in weight: CL 8.9 L/h, VC 6.8 L, Q 4.1 L/h, VP 4.6 L at WT_STD",
    "expansion", "linear", "C04",
    "PDF read (supplied 2026-11-06). WT_STD 15.5 kg on Shafer's decision.",
    readiness = "implemented", stanpumpr_drug = "melphalanPediatric"),
  m("melphalan__myeloma__nath2010", "melphalan", "melphalan", "IV",
    "100 adults with myeloma, 36-73 years", "total and unbound melphalan",
    "two compartments, total melphalan: CL 17 x (HCT/34)^0.462 x (FFM/50)^0.75 + 11.1 x CLcr/88 L/h (Cockcroft-Gault per 70 kg), V1 13.2 x FFM/50 L, Q 30.6 L/h, V2 15 L",
    "expansion", "linear", "C33",
    "PDF read (supplied 2026-11-06). Its own fat-free-mass (Janmahasatian) and Cockcroft-Gault equations, which the library's ffmAlSallami() (Janmahasatian in adults) and creatinineClearanceCG() at 70 kg reproduce (to 0.05%). Reproduces its CL (28.1 L/h, 40% renal), Table 7's half-lives and median AUC. The FFM reference is 50 kg as printed, though the Methods centre on the median 53.3. Haematocrit has no Patient Profile field and is held at 34%. The unbound model is not used.",
    readiness = "implemented", stanpumpr_drug = "melphalan"),
  m("fludarabine__hct__langenhorst2019", "fludarabine", "fludarabine", "IV",
    "258 HCT recipients 0.3-74 years", "F-ara-A",
    "three compartments allometric in weight about 70 kg: CL (3.24 + 0.782 x eGFR [L/h]) x (WT/70)^0.75, V1 39, V2 20, V3 50 L, Q2 8.6, Q3 3.8 L/h; eGFR Cockcroft-Gault or Schwartz 1976, capped by age",
    "expansion", "linear", "C34",
    "Tables and Eq. 7 read in the PubMed Central text (2026-11-07) and confirmed on the PDF page images (papers/digests/PMID_30327943.md, 2026-11-18): every model number matches Table 2. On Shafer's decisions (2026-11-07): eGFR read in L/h per 70 kg (the abstract's reading; Eq. 7's 'l/h/kg' would make the renal share 2% against the paper's 65%), and doses entered as fludarabine phosphate (label, 365.2 g/mol) with the model run in F-ara-A (x 285.24/365.21), the only basis that reproduces the adult median AUC (26.1 against 26 mg.h/L).",
    readiness = "implemented", stanpumpr_drug = "fludarabine"),
  m("thiotepa__highdose__dejonge2004", "thiotepa", "thiotepa", "IV",
    "49 adults (86 courses; 16-59 years, 52-96 kg, 42 women), high-dose cyclophosphamide, thiotepa and carboplatin", "thiotepa and TEPA",
    "ten-compartment joint model: thiotepa CL 17.0 + 12.4 x enzyme L/h, V 44.5 L, TEPA k 0.555 /h, V 14.2 L; thiotepa enzyme kenz 0.0343 /h, Emax 0.361; cyclophosphamide CL 1.76 + 2.91 x enzyme L/h, V 31.9 L; cyclophosphamide autoinduction, thiotepa inhibition of it, cyclophosphamide induction of thiotepa's clearance",
    "expansion", "new_engine", "C07",
    "PDF read (supplied 2026-11-07). Needs an enzyme-turnover engine across two drugs. Table II's ODEs carry misprints that must be corrected by inference (TEPA formation printed 'R -'; k39/k93 for k310/k103; '+kdiss' for '-kdiss'; kass in uM against an amount; the kenzTT label swapped). Concentrations in uM with no molar masses printed. No covariates. A trial simulation reproduces thiotepa's 10-25% clearance rise but doubles cyclophosphamide's against the paper's 50%. Thiotepa given alone reduces to a linear parent-metabolite model. The handoff's audit gave a different first author (Huitema); PubMed's is de Jonge.",
    readiness = "needs_engine"),
  m("topotecan__adult__mould2002", "topotecan", "topotecan", "IV",
    "245 adults with solid tumours, nine trials", "total topotecan (lactone and carboxylate)",
    "two compartments: CL (5.77 + 12.8 x CLCR/70 x 70/WT) x (WT/70)^0.75 x exp(-0.12 (ECOG - 1)) L/h, V1 19.3, V2 45.7 L x WT/70, Q 90.4 L/h x (WT/70)^0.75",
    "expansion", "linear", "C29",
    "PDF read (supplied 2026-11-06). The printed renal-function equation (Cockcroft-Gault standardised to 70 kg) is used, on Shafer's decision of 2026-11-06, although Table VI's worked clearances and the Discussion's median AUC reproduce only without the 70/WT term. ECOG held at 1; the research formulation's factor not applied; the fitted infusion duration replaced by the entered one.",
    readiness = "implemented", stanpumpr_drug = "topotecan"),
  m("temozolomide__glioma__ostermann2004", "temozolomide", "temozolomide", "PO",
    "35 adults with malignant glioma", "temozolomide, plasma and CSF",
    "oral, first-order absorption (Ka 5.8 /h, F 1) into one compartment with a CSF compartment (K23 0.00072, K32 0.76 /h, Vp 0.14 L fixed): CL 10.0 x (1 + 0.19 male) + 4.2 x dBSA L/h, V 30.3 + 19.9 x dBSA L, dBSA the relative deviation of Du Bois BSA from the mean",
    "expansion", "linear", "C36",
    "PDF read (supplied 2026-11-13). Table 4's model; the pooled mean BSA (1.81 m2) from Table 1's two trial means. Reproduces the text's 11.9 L/h in a man and 14.2 L/h and 50.2 L on doubling BSA, and the 2.1-h half-life. The CSF compartment is carried as the PK set's peripheral compartment (exact for plasma); its panel concentration is not the CSF concentration (0.21 of plasma at equilibrium). Oral only; adults 30-79.",
    readiness = "implemented", stanpumpr_drug = "temozolomideOstermann"),
  m("temozolomide__children__panetta2003", "temozolomide", "temozolomide", "PO",
    "39 infants, children and young adults 0.7-21.9 years with CNS tumours", "temozolomide, MTIC, AIC",
    "oral, first-order absorption (ka 2.4 /h, F 1) into one compartment: ln CL/F = 0.42 + 1.08 BSA (L/h), ln V/F = 1.34 + 1.09 BSA (L)",
    "expansion", "linear", "C44",
    "PDF read (supplied 2026-11-16). Two-stage (ADAPT II per study, then linear mixed effects of the log parameters); Table 3's BSA equations are the only complete model of the absolute parameters (an age term on CL per m2 is printed separately, with no combined equation, and is not applied). At the median BSA 1.1 m2 the equations give ke 0.394 /h against Table 2's 0.39, and at 1.8 m2 CL/F 10.6 L/h, between Ostermann's woman and man. [decision, asked 2026-11-16] Held proportional to BSA outside the studied 0.45-2.1 m2, where the exponential equations do not scale with size. The candidate for children in the temozolomide group (Ostermann 2004 for adults). MTIC and AIC not carried (their rate constants are not printed); a 17% fall in clearance at 150 against 200 mg/m2 not modelled.",
    readiness = "implemented", stanpumpr_drug = "temozolomidePanetta"),
  m("mercaptopurine__all__hawwa2008", "mercaptopurine", "mercaptopurine", "PO",
    "19 children with ALL", "red-cell 6-TGN and 6-mMPN",
    "red-cell metabolite model; BSA and TPMT genotype", "expansion", "new_engine", "C38b",
    "PDF read (supplied 2026-11-17). 19 children, 75 samples; models only the red-cell nucleotides (6-TGN, 6-mMPN) at steady state on maintenance, with no plasma mercaptopurine. Red-cell nucleotides are not plasma concentrations, and TPMT is not a Patient Profile field: nothing to implement.",
    to_obtain = NA_character_),
  m("thioguanine__civ__kitchen1997", "thioguanine", "thioguanine", "IV",
    "18 patients 4-25 years (median 18), mostly solid tumours, continuous infusion", "thioguanine",
    "two compartments with capacity-limited elimination: Vc 56 L/m2, Vm 3.7 uM/h (a rate of change of concentration), Km 2.5 uM, kcp 0.42 and kpc 0.29 /h",
    "expansion", "michaelis_menten", "N02",
    "PDF read (supplied 2026-11-13). The model's 24-h concentrations give, through the paper's own CL = Vm Vc / (Km + Css), 985 and 609 mL/min/m2 against its 987 and 608. Implemented as thioguanineIV, an intravenous research route (the approved product is the oral tablet); continuous infusion only, not oral maintenance. BSA formula not named, Mosteller used.",
    readiness = "implemented", stanpumpr_drug = "thioguanineIV"),
  m("thioguanine__all__lowe2001", "thioguanine", "thioguanine", "PO and IV",
    "41 children 1-9 years (median 3) with standard-risk ALL", "thioguanine, plasma and CSF",
    "noncompartmental: oral 60 mg/m2 (Table 2, n 35: Cmax median 0.29 uM, Tmax median 2.0 h, AUC median 1.0 and mean 1.5 uM h, harmonic-mean t1/2 1.6 h) and the same children's 24-h infusions at 20 mg/m2/h (Css 2.7 uM, CL 935 mL/min/m2)",
    "expansion", "linear", "N03",
    "PDF read (supplied 2026-11-16). No model is fitted. Implemented 2026-11-16 on Shafer's decision as the DERIVED oral drug thioguanine: Kitchen 1997's intravenous disposition (thioguanineIV) with F 0.234 (Lowe's mean oral AUC x his intravenous clearance / dose, the library's rule that F be read within one population), ka 0.62 /h and a 1.0-h lag set to his median Cmax and Tmax; checks his median AUC (model 1.03) and half-life (1.75 against 1.6 h). Oral AUC spans 50-fold.",
    readiness = "implemented", stanpumpr_drug = "thioguanine"),
  m("pegaspargase__all__wurthwein2021", "asparaginase", "pegaspargase", "IV",
    "1374 children with ALL (1253 for validation)", "asparaginase activity",
    "a chain of 14 compartments, all serum activity, each losing CL_initial and the last also Q_tr (= CL_induced), so clearance rises with time after each dose; volume, CL and Q linear in BSA; phase (second induction dose, reinduction) on V and CL; age over 8 and sex on CL",
    "expansion", "new_engine", "C38a",
    "PubMed Central text and Tables 1-3 read 2026-11-10: IV PEG-asparaginase (Oncaspar), 2545 children 1-17.9 years, BSA 0.41-2.42 m2; V 1.69 L/m2, CL initial 0.126 and Q_tr (= CL induced) 0.918 L/day/m2 at BSA 0.79, linear BSA terms, dose and phase (second induction dose, reinduction), age over 8 and sex on CL. The number of transit compartments and where the clearance rises are printed only in the supplement's control stream or in Wurthwein 2017. Activity in U/L; patients with inactivation excluded. PDF, supplement and Wurthwein 2017 read (supplied 2026-11-10): the supplement's $DES gives 14 identical transit compartments (ktr = Q/V), the observation their sum over V; the $THETA it prints are initial estimates, the final THETAs Table 3 x 0.79. Simulated, it gives 881 and 510 U/L at days 7 and 14 after 2500 U/m2 against the observed medians 901 and 547 (reinduction 1348 and 719 against 1437 and 751). The fourteen equal eigenvalues are a defective system (advanceTransitChain territory), and the phase is set by which dose it is.",
    readiness = "needs_engine"),
  none("calaspargase__none", "asparaginase", "calaspargase pegol", "IV", "expansion",
       "No source model identified in this review; pegaspargase's does not transfer."),
  none("asparaginase_ecoli_native__none", "asparaginase", "native E. coli asparaginase", "IM or IV", "expansion",
       "No source model identified in this review."),
  none("asparaginase_erwinia__none", "asparaginase", "Erwinia-derived and recombinant Erwinia asparaginase", "IM or IV", "expansion",
       "No source model identified in this review."),
  m("daunorubicin__aml__kroghmadsen2012", "daunorubicin", "daunorubicin (conventional)", "IV",
    "23 adults with AML", "daunorubicin",
    "two compartments: CL 129 L/h, Vc 453 L x (1 + 0.0185 (bWBC - 39)), Q 152 L/h, Vp 911 L, estimated with Bogason 2011 as a NONMEM prior",
    "expansion", "linear", "C22",
    "PDF read (supplied 2026-11-06), complete but mostly the prior's: every sample after 9 h was below the limit, and the data alone gave Vc 198 and Vp 223 L against the prior's 373 and 1120. The dose basis (hydrochloride or base) is not stated. Not implemented.",
    readiness = "complete_not_implemented"),
  m("oxaliplatin__pedsadult__nikanjam2015", "oxaliplatin", "oxaliplatin", "IV",
    "186 children and adults, 0.6-86 years (three paediatric trials, NCI renal and hepatic impairment)", "ultrafilterable platinum",
    "three compartments allometric in weight: CL 0.67 x WT^0.75 x (0.6/SCr)^0.67 L/h, Q3 0.22 x WT^0.75, Q2 Q3 + 2.95 x WT^0.75 L/h, V1 0.39 x WT x (age/21)^0.16, V2 6.22 x WT, V3 16.9 x WT L",
    "expansion", "linear", "N08",
    "PDF read on the page images (supplied 2026-11-06). The printed CL equation omits theta1 (0.67), a misprint every printed number needs. Doses mg oxaliplatin, concentrations ng/mL platinum, no molar conversion in the fit. At the cohort's medians it reproduces the values Deyme 2019 (N09) tabulates. A second oxaliplatin drug beside Bastian 2003.",
    readiness = "implemented", stanpumpr_drug = "oxaliplatinNikanjam"),
  m("daunorubicin__aml__bogason2011", "daunorubicin", "daunorubicin (conventional)", "IV",
    "40 adults with AML, 33-83 years", "daunorubicin",
    "two compartments (basic model): CL 115 L/h, Vc 373 L, Q 252 L/h, Vp 1120 L; WBC model Vc 412 x (1 + 0.0138 (WBC - 39))",
    "expansion", "linear", "N07",
    "PDF read (supplied 2026-11-06). The basic model is used (the white count has no field, and its term's RSE is 47%). Krogh-Madsen 2012 used this model as a NONMEM prior. The dose basis is not named; doses as labelled. Daunorubicinol measured but not in the final model.",
    readiness = "implemented", stanpumpr_drug = "daunorubicin"),
  m("daunorubicin__aml__varatharajan2016", "daunorubicin", "daunorubicin (conventional)", "IV",
    "70 adults with de novo AML", "daunorubicin and daunorubicinol",
    "two compartments each for daunorubicin (CL 269.8 L/h, V 15.0 L, k12 22.4, k21 0.6 /h) and daunorubicinol (CL 23.6 L/h, V 7.6 L, k12 32.0, k21 0.4 /h); no covariates",
    "expansion", "linear_metabolite", "C23",
    "PubMed Central text and Tables 1-2 read 2026-11-10. 70 adults 16-60 years (Table 1 lists 42 men and 33 women, 75); day 1 only, 7 samples to 24 h; residual error 47% (parent). How daunorubicinol is formed (fraction, metabolite volume) is not stated, and nor is the dose basis; clearance is 2.3 times Bogason 2011's. Its parameters predict a terminal half-life of 2.6 h and almost nothing in plasma at 24 h (Bogason measured about 11 ng/mL there, above this assay's 10 ng/mL limit). Reference only, on Shafer's decision (2026-11-10): Bogason 2011 stays the daunorubicin model for every adult and Varatharajan is not a candidate for the model selector, although it studied more patients.",
    readiness = "complete_not_implemented"),
  m("epirubicin__adult__ralph2004", "epirubicin", "epirubicin", "IV",
    "105 + 18 adults with breast cancer or hepatocellular carcinoma", "epirubicin",
    "limited-sampling MAP Bayesian clearance on Ralph 2003's population model", "expansion", "linear", "C24",
    "PubMed Central text read 2026-11-10: fits no model of its own; its Methods print Ralph 2003's no-covariate set (CL 28, V1 9.88, Q2 29.0, V2 35.2, Q3 60.3 L/h, V3 780 L) and cite it to the wrong reference.",
    readiness = "complete_not_implemented"),
  m("epirubicin__breast__ralph2003", "epirubicin", "epirubicin", "IV",
    "105 women with advanced breast cancer (109 in the abstract), 35-79 years, 37-89 kg", "epirubicin",
    "three compartments: CL 72.9 x (1 - 0.135 ln AST) L/h, V1 10.3, Q2 30.2, V2 35.7, Q3 61.5 L/h, V3 772 L (as Ralph 2006 Table 4 reprints it)",
    "expansion", "linear", "N10",
    "PDF read (supplied 2026-11-10): Table 3's final model is exactly Ralph 2006's Table 4 (its Table 2's 74.9 and 0.139 are not in this paper). 105 of 109 women modelled, 35-79 years, 37-89 kg, AST 7-815 IU/L; first cycle, samples to 48 h; no LLOQ. BSA had no identifiable effect. Clearance reaches zero at AST 1650 IU/L, with no limit given; AST has no Patient Profile field; the salt basis is not stated. Ralph 2006's external validation over-predicted concentrations by 81%. Implemented 2026-11-10 on Shafer's decision: a Serum AST field, the AST held within 7-815 IU/L, a normal 20 IU/L when blank; doses as labelled (the hydrochloride), by his rule on salts.",
    readiness = "implemented", stanpumpr_drug = "epirubicin"),
  m("idarubicin__children__reid1990", "idarubicin", "idarubicin", "IV and PO",
    "21 children with relapsed leukaemia", "idarubicin, idarubicinol, CSF",
    "classical three compartments per patient; Table 1 prints only the three half-lives, Vss and CL",
    "expansion", "linear", "C25",
    "PDF read (supplied 2026-11-13): not identifiable. Table 1 gives per patient the three half-lives, Vdss and CL (mean 13.0 min, 2.1 h, 17.6 h; 562 L/m2; 679 mL/min/m2) but no intercepts or micro-constants, five numbers where three compartments need six; and several Vdss (3-16 L/m2) are implausible beside half-lives of 10-40 h. Idarubicinol gets only a half-life (56.8 h). Intravenous only, children 1-21 years. A source with intercepts or a population model is needed.",
    readiness = "needs_full_text", to_obtain = NA_character_),
  m("idarubicin__aml__maisonneuve2026", "idarubicin", "idarubicin", "IV",
    "27 adults 21-61 years with AML (BIG-1 induction, 9 mg/m2 over 30 min)", "idarubicin and idarubicinol",
    "idarubicin three compartments (V1 168.71, V2 2073.24, V3 817.4 x (BSA/1.76)^2.08 L; Q1 266.47 to V2, Q2 610.42 L/h to V3), eliminated ONLY by conversion to idarubicinol, from V1 (kp1m 0.15 /h) into its central compartment V4 = V1 and from V3 (kp3m 0.19 /h) into its peripheral V5 (2155.69 x (lymphocytes/1.43)^-0.3 L, Q3 31.33 L/h); idarubicinol eliminated from V4 at k40 0.02 /h, FIXED by a grid search",
    "expansion", "new_engine", "C45",
    "PDF and supplement read (both supplied 2026-11-16). Table 3's final model; the supplement's MLXTRAN code (Code S1) confirms the structure: V4 = V1, k12 = Q1/V1, k13 = Q2/V1, k45 = Q3/V1, transfers 1 to 4 (kp1m) and 3 to 5 (kp3m), elimination from 4 only. Idarubicinol's k40 is NOT identified: over Table S1's grid the objective function stays within 2.7 points of its minimum from 0.0005 to 0.06 /h (an idarubicinol half-life from 12 h to 58 days) and rises only above 0.07 /h, so 0.02 /h (35 h) is one value among equals and the idarubicinol curve after 24 h is not a prediction; Table S3 shows the peripheral metabolite compartment and the V3-to-V5 transfer each worth 59 and 83 OFV points. Most of idarubicin's elimination is from the peripheral compartment (0.19 x 817 = 155 L/h equivalent, against 0.15 x 169 = 25 L/h from V1), and half the metabolite is formed in the metabolite's peripheral compartment, which no engine of the library carries: the closed-form metabolite route forms the metabolite from the parent's central compartment only. The parent's plasma curve alone could be carried exactly by the equivalent mammillary model with central elimination, but its V2/V3 panels would not be the paper's. Idarubicinol's elimination (k40) was fixed, not estimated (24-h sampling), so its terminal phase is not identified. Lymphocyte count has no Patient Profile field. [decision, asked 2026-11-16] Whether to build a general linear compartmental engine (a matrix exponential of any compartment matrix, as advanceTransitChain.R and advanceBiliaryStore.R are for their structures), which would carry this model and de Jonge 2005's, or to implement idarubicin's parent alone now.",
    readiness = "needs_engine"),
  m("bleomycin__adult__hall1982", "bleomycin", "bleomycin", "IV and SC",
    "19 patients (11 IV, 8 SC)", "bleomycin by radioimmunoassay (units)",
    "biexponential after IV (t1/2 0.26 and 2.3 h, CL 67.8 mL/min/m2, VD 13.2 L/m2); after SC a single phase (peak 1.1 h, t1/2 4.3 h)",
    "expansion", "linear", "C42",
    "PDF read (supplied 2026-11-13): not identifiable. VD is the area volume (CL/beta: 67.8 x 2.3 h / 0.693 = 13.5 L/m2), so CL, VD and the two half-lives are three independent numbers, not the four two compartments need; no intercepts or central volume are printed. The creatinine relation (Fig. 3, r2 0.42, SC patients) is a graph without an equation. Dosed in units (activity), not mass. The handoff named the first author Crooke; PubMed's is Hall.",
    readiness = "needs_full_text", to_obtain = NA_character_),
  m("bleomycin__adult__alberts1978", "bleomycin", "bleomycin", "IV",
    "9 adults (8 with normal creatinine) given 13.7-19.9 U/m2 by bolus", "bleomycin by radioimmunoassay (units)",
    "biexponential per patient (Table 2: half-lives 24.4 min and 241.9 min, CL 50.6 mL/min/m2, Vd 17.5 L/m2, means of 8)",
    "expansion", "linear", "C46",
    "PDF read (supplied 2026-11-16): not identifiable, as Hall 1982. Vd is the area volume, Dose/(beta x AUC) = CL/beta (50.6 x 241.9/0.693 = 17.7 L/m2 against the printed 17.5), so CL, Vd and the two half-lives are three independent numbers, not the four two compartments need; Eq. 1's intercepts A and B are not printed, and the composite fit (Fig. 2) is a graph. 24-h urine 44.8% of the dose.",
    readiness = "needs_full_text",
    to_obtain = NA_character_),
  m("bleomycin__children__yee1983", "bleomycin", "bleomycin", "IV",
    "14 children 1-17 years (median 14.5) with cancer; 11 bolus courses with cisplatin below 300 mg/m2", "bleomycin by radioimmunoassay (units)",
    "two compartments per m2, closed from Table II's CL 51.8 mL/min/m2, Vc 4.3 and Vss 9.9 L/m2 and the 3.2-h terminal half-life: k12 0.637, k21 0.489 /h, Q 2.74 L/h/m2, V2 5.6 L/m2",
    "expansion", "linear", "C47",
    "PDF read (supplied 2026-11-16). Five per-course means for four parameters: the fast half-life (0.3 +/- 0.1 h, one figure) is the check, the closure giving 0.42 h (1.2 SEM); closing on both half-lives instead gives Vss 11.2 (1.2 SEM), on Vss and both half-lives Vc 3.3 (1.9 SEM). [decision, asked 2026-11-16] the closure chosen, and the children's model offered to adults: Alberts 1978's adults (not fitted) measured CL 50.6 mL/min/m2 and half-lives 24.4 and 242 min against this model's 51.8, 25 and 192, and the label quotes 51 mL/min/m2. Not applied: the higher clearance under 3 years (70.5, three courses) and any renal term (two thirds renal; no relation to creatinine clearance found at normal function). Doses in USP units, concentrations in mcU/mL (1 unit = the former mg activity, the label).",
    readiness = "implemented", stanpumpr_drug = "bleomycin"),
  m("bleomycin__adult__kramer1978", "bleomycin", "bleomycin", "IV",
    "adults with cancer, 10-min and 4-5-day infusions", "bleomycin by radioimmunoassay (units)",
    "biexponential per patient after a 10-min infusion of 7-10 U (Table II, group II, 7 patients: beta 0.371 /h, t1/2 2.03 h, Vd-beta 0.354 L/kg, renal clearance 76.9 and total 128.0 mL/min/1.73 m2); 4-5-day infusions consistent only with levels below 10 microunits/mL excluded",
    "expansion", "linear", "C48",
    "PDF read on the page images (supplied 2026-11-16): not identifiable. Table II prints only beta, the half-life, Vd-beta (= CL/beta) and the clearances: two independent numbers, no alpha and no intercepts (Eq. 1's A and B are fitted per patient and not printed). The long infusions' terminal phase below 10 microunits/mL, which the authors attribute to a metabolite in the assay or tissue binding, is a caution for any bleomycin model.",
    readiness = "needs_full_text", to_obtain = NA_character_),
  m("dacarbazine__adult__breithaupt1982", "dacarbazine", "dacarbazine", "IV",
    "8 adults with melanoma or sarcoma", "dacarbazine and AIC",
    "two compartments derived per patient from Table 2's CL, Vss and both half-lives (which close a two-compartment model) and averaged: V1 0.178, V2 0.454 L/kg, CL 15.4, Q 21.9 mL/min/kg",
    "expansion", "linear", "C43",
    "PDF read (supplied 2026-11-13). Six patients 42-57 years (the two BCG-preceded cycles excluded, as the paper's mean is). Checks the derivation did not use: each derived V1 near Table 2's Ve (mean 0.178 against 0.202 L/kg) and a fast-phase share of 30% against the text's 28%. AIC is a downstream product, not the active methylating species (MTIC; N06): the parent curve only. About half the clearance is renal, with no renal term estimable.",
    readiness = "implemented", stanpumpr_drug = "dacarbazine"),
  m("bendamustine__nhl__owen2010", "bendamustine", "bendamustine", "IV",
    "78 adults with rituximab-refractory indolent non-Hodgkin lymphoma", "bendamustine (base)",
    "three compartments, linear, no covariates: CL 31.7 L/h, V1 14.1 L, Q1 0.989 L/h, V2 0.92 L, Q2 0.159 L/h, V3 25.2 L; M3 and M4 fitted alone with lagged zero-order inputs (not carried)",
    "expansion", "linear", "C37a",
    "Tables read in the PubMed Central author manuscript (2026-11-07). Doses entered as the hydrochloride (TREANDA label, 394.7 g/mol) and the model run in base (x 358.26/394.72), on Shafer's decision (2026-11-07): the paper's Cmax and AUC reproduce only on the base basis.",
    readiness = "implemented", stanpumpr_drug = "bendamustine"),
  m("vinblastine__adult__owellen1977", "vinblastine", "vinblastine", "IV",
    "adults (number not in the abstract)", "vinblastine (radioimmunoassay)",
    "classical three compartments: per-run triexponentials (A, B, C and three half-lives) in two patients, three runs",
    "expansion", "linear", "C41",
    "PDF read on the page images (supplied 2026-11-13): two patients (0.20 mg/kg; one dosed twice), radioimmunoassay of serum. Table 1's own transfer constants do not reproduce its exponents (their sum is 0.074 /min against alpha + beta + gamma 0.247 /min), but each run's triexponential solves to an admissible three-compartment model (threeCompartmentFromTriexponential): run B V1 0.376, V2 1.89, V3 24.0 L/kg, CL 1.73 L/h/kg; run C 0.450, 0.76, 12.5 L/kg, 1.31; run D (a second dose, the first's residue not removed) 0.145, 0.61, 12.5 L/kg, 0.79. [decision, asked 2026-11-13] Whether to implement vinblastine from two patients' triexponentials (runs B and C averaged), or to wait for a larger source (Nelson 1982 reports 0.74 L/h/kg).",
    readiness = "complete_not_implemented"),
  m("vinorelbine__adult__variol2002", "vinorelbine", "vinorelbine", "IV and PO",
    "175 adults in phase I and II", "vinorelbine",
    "three compartments fitted to oral and IV together (Table 3: CL 41.9 L/h, Vc 22.2 L, K24 2.46, K42 0.402, K23 1.39, K32 0.0337 /h; F 0.36, ka 0.481 /h, lag 0.15 h); BSA, platelets, creatinine clearance and transaminases on clearance in Eq. 1",
    "expansion", "linear", "C32",
    "PDF read (supplied 2026-11-06). Table 3's values are used, without covariates, on Shafer's decision (2026-11-06): Eq. 1 gives 53.1 L/h at the mean BSA, 27% above Table 3, whose 41.9 L/h fits Fig 1's tail. Whole blood. The IV infusion duration and the dose basis are not stated.",
    readiness = "implemented", stanpumpr_drug = "vinorelbine"),
  m("cladribine__lymphoid__lindemalm2005", "cladribine", "cladribine", "IV, SC and PO",
    "161 adults with lymphoid malignancies", "cladribine",
    "three compartments; F 100% SC and 35% oral; no covariates", "expansion", "linear", "N04",
    "Table 3 confirmed on the PDF. No renal term (no patient had severe impairment); the oral route is the solution, not the multiple-sclerosis tablet.",
    readiness = "implemented", stanpumpr_drug = "cladribine"),
  m("cladribine__children__kearns1994", "cladribine", "cladribine", "IV",
    "25 children with acute leukaemia, 5-day infusion", "cladribine, plasma and CSF",
    "two compartments: Vc 31.3 L/m2, CL 39.4 L/h/m2, kcp 0.52 and kpc 0.05 /h fixed (Table 2 means); renal clearance about half",
    "expansion", "linear", "N05",
    "PDF read (supplied 2026-11-13). 25 children and young adults 0.7-23.3 years, 8.9 mg/m2/day for 5 days by continuous infusion, radioimmunoassay. The means close a model that returns the paper's own Vdss (356.8 against 356.6 L/m2) and terminal half-life (19.7 h). [decision, asked 2026-11-13] Whether to make cladribine a group with Lindemalm 2005 (adults, IV, SC and oral) and this model for children; this one is intravenous only, so a child's SC or oral dose would have no model unless Lindemalm's absorption were borrowed, which the library does not do.",
    readiness = "complete_not_implemented"),
  m("cladribine__ms__savic2017", "cladribine", "cladribine (tablets, multiple sclerosis)", "IV and PO",
    "173 adults 19-65 years with multiple sclerosis", "cladribine and 2-chloroadenine",
    "cladribine three compartments (Table 4: V1 44.0, V3 347, V4 89.5 L; Q3 14.3, Q4 53.7 L/h; CL = 3.52 x Cockcroft-Gault CLCR (L/h) + 23.4 L/h, 22.2 + 23.4 at the typical 6.31 L/h); tablet ka 1.08 /h and F 0.456 fasted, ka 1.03 /h, F 0.40 and lag 0.319 h in phase III (food unknown), food a transit delay (MTT 0.91 h, 2.24 compartments); 2-chloroadenine one compartment with saturable renal elimination",
    "expansion", "linear_metabolite", "C37b",
    "PDF read (supplied 2026-11-16): complete. 173 adults from four studies, IV (3 mg over 1 h, 16 patients) and the 10-mg tablet. No effect of weight, age or sex beyond the creatinine clearance; interferon beta-1a CLNR x 1.21. The earlier note (from the PubMed Central text) had renal and nonrenal clearance swapped: CLR is 22.2 and CLNR 23.4 L/h. The 2.24 transit compartments of the fed state are not an integer, which advanceTransitChain.R does not carry; the fasted or phase-III absorption is first order and needs nothing new. [decision, asked 2026-11-13, restated 2026-11-16] Whether the tablet (Mavenclad, the approved oral product) joins cladribine as a group candidate (Savic's 173 patients outnumber Lindemalm's 161, so the selector would make it every adult's model for every route, though its population has multiple sclerosis rather than leukaemia), or is offered as its own product, cladribineTablets, oral only; and which absorption (fasted phase I, or phase III with food unknown, the clinical setting).",
    readiness = "complete_not_implemented"),
  m("paclitaxel_nab__adult__chen2014", "paclitaxel", "paclitaxel protein-bound (nab-paclitaxel)", "IV",
    "150 adults with solid tumours", "paclitaxel",
    "three compartments: saturable elimination (VMEL 8070 ug/h x (albumin/3.9 g/dL)^0.554, KMEL 40.2 ug/L), saturable carrier transfer to V2 1650 L (VMTR 325000 ug/h, KMTR 4260 ug/L, both directions saturated by the central concentration), linear to V3 75.4 L (Q 41.6 L/h), V1 15.8 L",
    "expansion", "new_engine", "C27",
    "PDF read (supplied 2026-11-16; first read 2026-11-10). Table 2's mg/h and mg/L are ug (its own sb-paclitaxel column matches Joerger 2006 only in ug, and V1 + V2 + V3 = 1741 L is the label's total volume). The return from V2: Fig. 1 gives both rate constants with one C and the legend defines KMTR by the central concentration, so both directions are saturated by C1, net VMTR (C1 - C2)/(KMTR + C1); [decision, asked 2026-11-16] the other reading (each side by its own concentration) differs by at most 3.5%. Implemented 2026-11-16 on Shafer's decision as its own drug, paclitaxelProteinBound, with the saturable return added to advanceMichaelisMenten()'s saturableDistribution block (its volume field). Reproduces the label's clearance 13-30 L/h/m2 over 80-300 mg/m2 and half-life 13-27 h, which it was not fitted to.",
    readiness = "implemented", stanpumpr_drug = "paclitaxelProteinBound"),
  m("doxorubicin_liposomal__hsu2018", "doxorubicin", "pegylated liposomal doxorubicin", "IV",
    "women with ovarian cancer (number not printed), Doxil/Caelyx 50 mg/m2 over 1 h, crossover", "encapsulated and free doxorubicin",
    "encapsulated one compartment (V1 2.52 L) emptied only by release (Rel 0.0212 L/h; CLres 0 fixed), 98% encapsulated (fixed), releasing free doxorubicin in two compartments (V 9.52 and 35.1 L, Q 2.87, CL 2.68 L/h)",
    "expansion", "linear_metabolite", "C26",
    "PDF read (supplied 2026-11-16). Implemented 2026-11-16 on Shafer's decision as doxorubicinLiposomal with the metabolite-only doxorubicinLiposomalFree (free doxorubicin as a model of its own: its clearance is about a twentieth of conventional doxorubicin's, only the release/elimination ratio being identified); the unencapsulated 2% enters free doxorubicin through the metabolite block's directFraction, added for this drug, and the encapsulated 98% by an exact reparameterisation. Held to an independent integration (1e-4). The label's nonlinearity (higher clearance at 10-20 mg/m2) makes it a 50 mg/m2 curve.",
    readiness = "implemented", stanpumpr_drug = "doxorubicinLiposomal"),
  m("irinotecan_liposomal__adiwijaya2017", "irinotecan", "liposomal irinotecan", "IV",
    "353 adults from six studies", "total irinotecan and total SN-38",
    "total irinotecan two compartments (Table S6: V1 4.60 L, CL 13.6 L/week, Q 0.471 L/week, V2 48.7 L); total SN-38 = 0.090 ng/ug x total irinotecan (encapsulated SN-38) + unencapsulated SN-38 in one compartment of volume V1, formed at Kcov 0.00072 /week from the irinotecan amount, CL 14.2 L/week (Table S7); exponential covariates on log10 laboratory values centred on unprinted medians",
    "expansion", "linear_metabolite", "C28",
    "PDF and supplement read (supplied 2026-11-16; read by an agent, numbers to confirm before implementing). Half-lives reproduce (irinotecan 38.1 and 12,460 h against 38.2 and 12,200; SN-38 37.7 against 38.2). Doses as irinotecan free base (70 mg/m2 free base = 80 mg/m2 hydrochloride trihydrate); the infusion length is not stated (the label's 90 min). Kcov's units disagree between Tables S7 (/week) and S11 (L/week, 23x); the typical values are the phase 1/2 manufacturer's, NAPOLI-1's product lower (V1 x0.842, CL x0.828, fSN38 x0.54), and which is today's Onivyde is not stated; the irinotecan fast exponent nearly ties SN-38's rate (3.06 against 3.09 /week). [decision, asked 2026-11-16] Which manufacturing reference to use, and whether to build it with SN-38 as a metabolite-only model.",
    readiness = "complete_not_implemented")
)

# --- Relations ----------------------------------------------------------------
# Every registry row's source as its structural model, then the documents that
# support a drug in another role, then the guidance that applies to all.
r <- function(source_id, drug, role, model_id = NA, note = NA)
  data.frame(source_id, drug, model_id, role, note, stringsAsFactors = FALSE)

withSource <- registry[!is.na(registry$source_id), ]
relations <- rbind(
  r(withSource$source_id, withSource$drug, "structural_pk", withSource$model_id),
  r("P01", "carboplatin", "dosing_formula", note = "The Calvert formula: a dose from GFR and a target AUC, not a concentration model."),
  r("G06", "carboplatin", "dosing_guideline"),
  r("N11", "epirubicin", "external_validation", "epirubicin__breast__ralph2003", "Reprints the final model (Table 4) and validates it: internally sound, but in 79 Uppsala patients it over-predicted concentrations by 81% and clearance's imprecision was 43%."),
  r("N12", "asparaginase", "structural_pk", "pegaspargase__all__wurthwein2021", "The transit-chain structure the 2021 model simplifies: 1342 children, chains of 2-20 compartments compared, 14 chosen; PDF read (supplied 2026-11-10)."),
  r("N09", "oxaliplatin", "external_validation", "oxaliplatin__pedsadult__nikanjam2015", "A review of FOLFIRINOX population models, not new data: it tabulates Nikanjam 2015 at the cohort medians, a check of the transcription, which the oxaliplatinNikanjam test reproduces."),
  r("G14", "carboplatin", "dosing_guideline", note = "Linked to carboplatin, as the handoff asks."),
  r("L01", "carboplatin", "product_label"),
  r("G06", "cisplatin", "dosing_guideline"),
  r("L02", "cisplatin", "product_label"),
  r("C07", "cyclophosphamide", "interaction_context", "thiotepa__highdose__dejonge2004",
    "The joint model includes cyclophosphamide's induction of thiotepa's elimination."),
  r("L03", "cyclophosphamide", "product_label"),
  r("P06", "thiotepa", "interaction_context", note = "A cyclophosphamide model in a regimen containing thiotepa; not a thiotepa model. P07 is not thiotepa evidence at all."),
  r("P11", "fluorouracil", "clinical_outcome_trial", note = "Randomised PK-guided dosing against BSA dosing; not a structural model."),
  r("G01", "fluorouracil", "target_guideline"),
  r("G08", "fluorouracil", "pharmacogenetic_guideline", note = "A genotype dose recommendation, not a fitted clearance multiplier."),
  r("G09", "fluorouracil", "pharmacogenetic_guideline"),
  r("R04", "fluorouracil", "regulatory_safety"),
  r("R05", "fluorouracil", "regulatory_safety"),
  r("L04", "fluorouracil", "product_label"),
  r("R04", "capecitabine", "regulatory_safety"),
  r("R05", "capecitabine", "regulatory_safety"),
  r("G08", "capecitabine", "pharmacogenetic_guideline"),
  r("P14", "methotrexate", "external_validation", note = "An external evaluation of published HDMTX models in adults with haematological tumours."),
  r("G03", "methotrexate", "management_guideline", note = "Glucarpidase: a rescue threshold, not a therapeutic range."),
  r("G04", "methotrexate", "management_guideline"),
  r("G06", "methotrexate", "dosing_guideline"),
  r("L05", "methotrexate", "product_label"),
  r("L06", "doxorubicin", "product_label"),
  r("G02", "paclitaxel", "target_guideline", note = "A regimen-specific time above a concentration, not a band."),
  r("L07", "paclitaxel", "product_label"),
  r("L08", "vincristine", "product_label"),
  r("G10", "irinotecan", "pharmacogenetic_guideline"),
  r("L09", "irinotecan", "product_label"),
  r("P22", "etoposide", "binding_exposure_toxicity", note = "Organ function and binding against toxicity; not a structural model."),
  r("L10", "etoposide", "product_label"),
  r("G05", "busulfan", "target_guideline"),
  r("L11", "busulfan", "product_label"),
  r("L12", "paclitaxel", "product_label", "paclitaxel_nab__adult__chen2014"),
  r("L13", "doxorubicin", "product_label", "doxorubicin_liposomal__hsu2018"),
  r("L14", "irinotecan", "product_label", "irinotecan_liposomal__adiwijaya2017"),
  r("G11", "mercaptopurine", "pharmacogenetic_guideline"),
  r("G11", "thioguanine", "pharmacogenetic_guideline"),
  r("G12", "asparaginase", "management_guideline"),
  r("G13", "asparaginase", "management_guideline", note = "Also discusses blinatumomab, which is not part of this project."),
  r("N06", "dacarbazine", "mechanistic_context", note = "In vitro activation by CYP; not a clinical model."),
  r("G07", "global", "dosing_guideline", note = "Obesity: applies to each drug as its own guidance says."),
  r("R01", "global", "regulatory_method"),
  r("R02", "global", "regulatory_method"),
  r("R03", "global", "regulatory_method")
)

stopifnot(!anyDuplicated(sources$source_id), !anyDuplicated(registry$model_id),
          all(registry$readiness %in% READINESS), all(registry$engine %in% ENGINE),
          all(sources$review_depth %in% REVIEW), all(relations$role %in% ROLES),
          all(relations$source_id %in% sources$source_id))

dir <- file.path("inst", "extdata")
utils::write.csv(sources, file.path(dir, "chemotherapySources.csv"), row.names = FALSE)
utils::write.csv(registry, file.path(dir, "chemotherapyRegistry.csv"), row.names = FALSE)
utils::write.csv(relations, file.path(dir, "chemotherapyRelations.csv"), row.names = FALSE)

# The writes are verified, because the failure they replace was silent: it left
# a file that parses, so nothing downstream complained and an author's name
# stayed misspelled until somebody regenerated the file and read the diff.  A
# generator whose output is wrong must fail loudly, not exit 0.
#
# THE CHECK IS ABSOLUTE, NOT A COMPARISON WITH THE FRAME, and that distinction
# is the whole point: the corruption happens at the READ, so a mangled run
# destroys the high bytes in the frame too, and a guard that compares the file
# with the frame compares 0 with 0 and passes.  Measured on 2026-12-30 -- the
# first version of this guard did exactly that and let the mutation through.
# (pregnancyRegistry.R's relative check is right for ITS failure, which is on
# the write, with the frame still intact.  A read-side failure needs an
# absolute expectation.)  Counted in BYTES, for the reason that file records:
# in a C locale strsplit() splits an "unknown"-tagged string per byte and
# utf8ToInt() answers NA for a lone continuation byte, so a check written on
# characters compares NA with NA and passes on a file whose characters are
# gone.
#
# A row added with new non-ASCII text RAISES the count, which is why the test
# is a floor and not equality: it catches the collapse to 0 that both failure
# modes produce without failing every time a name with an accent is added.
CHEMOTHERAPY_MIN_HIGH_BYTES <- 20L  # today: 20, all in chemotherapySources.csv
ESCAPED_BYTE <- "<[0-9a-f][0-9a-f]>"
chemotherapyHighByteCount <- function(d) {
  text <- paste(unlist(d[vapply(d, is.character, TRUE)], use.names = FALSE),
                collapse = "")
  sum(as.integer(charToRaw(text)) > 127L)
}
chemotherapyText <- function(d) {
  paste(unlist(d[vapply(d, is.character, TRUE)], use.names = FALSE), collapse = "")
}
# The read preserved the bytes: an absolute floor, and no literal escape text.
stopifnot(
  chemotherapyHighByteCount(sources) >= CHEMOTHERAPY_MIN_HIGH_BYTES,
  !grepl(ESCAPED_BYTE, chemotherapyText(sources)),
  !grepl("<U\\+", chemotherapyText(sources), fixed = FALSE)
)
for (part in list(list("chemotherapySources.csv", sources),
                  list("chemotherapyRegistry.csv", registry),
                  list("chemotherapyRelations.csv", relations))) {
  path <- file.path(dir, part[[1]])
  frame <- part[[2]]
  written <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  stopifnot(
    nrow(written) == nrow(frame),
    identical(names(written), names(frame)),
    # and the write did not undo it: the file holds the frame's own high bytes
    sum(as.integer(readBin(path, "raw", file.size(path))) > 127L) ==
      chemotherapyHighByteCount(frame),
    !grepl(ESCAPED_BYTE, chemotherapyText(written))
  )
}
