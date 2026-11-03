## ---------------------------------------------------------------------------
##  dictionary.R
##
##  Plain-language names for GTAP HAR headers, set elements and model variables.
##
##  Everything in this file is *data*, not logic.  If your aggregation uses
##  different region or sector codes, add them to the lookup vectors below --
##  anything not found falls back to a tidied version of the raw code, so the
##  app never breaks because of a missing entry.
## ---------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

## Helper: turn c("can=Canada", "usa=United States") into a named vector.
kv <- function(x) {
  p <- strsplit(x, "=", fixed = TRUE)
  stats::setNames(
    trimws(vapply(p, function(z) paste(z[-1], collapse = "="), character(1))),
    trimws(vapply(p, `[`, character(1), 1))
  )
}

## ---------------------------------------------------------------------------
## 1. Header dictionary -------------------------------------------------------
##
##  code  : 4-character HAR header
##  coef  : GEMPACK coefficient name carried inside the header
##  label : the intuitive name shown in the app
##  dims  : role of each dimension, in order (this is the big win over ViewHAR,
##          which only tells you that dimensions 2 and 3 are both "REG")
## ---------------------------------------------------------------------------

.header_txt <- "code|coef|label|group|units|dims|note
POP|POP|Population|Regional aggregates|Millions of people|Region|Drives per-capita income and the CDE demand system.
SAVE|SAVE|Net regional saving|Regional aggregates|US$ million|Region|Saving by the regional household; equals investment plus the current-account balance.
VDEP|VDEP|Capital depreciation|Regional aggregates|US$ million|Region|Depreciation on the beginning-of-period capital stock.
VKB|VKB|Capital stock (start of period)|Regional aggregates|US$ million|Region|Beginning-of-period net capital stock. The key dynamic state variable in GDyn.
DPSM|CDPSM|Sum of CDE distribution parameters|Behavioural parameters|Index|Region|Calibration residual of the CDE private demand system.
VOSB|VOSB|Commodity output at basic prices|Production and factor use|US$ million|Commodity;Region|Total domestic supply of each commodity. Equals the MAKE matrix summed over activities.
MAKS|MAKS|MAKE matrix at supply prices (pre output tax)|Production and factor use|US$ million|Commodity;Activity;Region|Which activity produces which commodity. Column sums equal each activity's total production cost.
MAKB|MAKB|MAKE matrix at basic prices (post output tax)|Production and factor use|US$ million|Commodity;Activity;Region|MAKS plus the net output tax. Row sums equal commodity output at basic prices.
EVFP|EVFP|Factor use by activities at agents' prices|Production and factor use|US$ million|Endowment;Activity;Region|Factor cost as paid by firms, including factor-use taxes. Summed over factors this is gross value added at producers' prices.
EVFB|EVFB|Factor use by activities at basic prices|Production and factor use|US$ million|Endowment;Activity;Region|Factor payments received before factor income tax. EVFP minus EVFB is the net factor-use tax.
EVOS|EVOS|Factor income received by households|Production and factor use|US$ million|Endowment;Activity;Region|Endowment income accruing to the regional household, net of direct factor income tax.
FTRV|FTRV|Factor-use tax revenue (gross)|Taxes and support|US$ million|Endowment;Activity;Region|Gross tax collected on factor use. Net of FBEP this equals EVFP minus EVFB.
FBEP|FBEP|Factor-based subsidies (gross)|Taxes and support|US$ million|Endowment;Activity;Region|Gross factor-based tax if positive, subsidy if negative.
OSEP|OSEP|Net output tax or subsidy|Taxes and support|US$ million|Commodity;Region|Positive is a tax on output, negative a production subsidy.
VDFB|VDFB|Intermediate use of domestic goods, basic prices|Intermediate demand|US$ million|Commodity;Activity;Region|Domestically sourced intermediate inputs valued at basic prices.
VDFP|VDFP|Intermediate use of domestic goods, purchasers' prices|Intermediate demand|US$ million|Commodity;Activity;Region|As VDFB plus intermediate input taxes.
VMFB|VMFB|Intermediate use of imports, basic prices|Intermediate demand|US$ million|Commodity;Activity;Region|Imported intermediate inputs valued at basic (post-duty) prices.
VMFP|VMFP|Intermediate use of imports, purchasers' prices|Intermediate demand|US$ million|Commodity;Activity;Region|As VMFB plus intermediate input taxes.
CSEP|CSEP|Net intermediate input tax by source|Taxes and support|US$ million|Commodity;Activity;Region;Source|Equals VDFP minus VDFB for domestic and VMFP minus VMFB for imported inputs.
VDPB|VDPB|Household purchases of domestic goods, basic prices|Final demand|US$ million|Commodity;Region|Private household consumption of domestically produced goods.
VDPP|VDPP|Household purchases of domestic goods, purchasers' prices|Final demand|US$ million|Commodity;Region|As VDPB plus consumption taxes.
VMPB|VMPB|Household purchases of imports, basic prices|Final demand|US$ million|Commodity;Region|Private household consumption of imported goods.
VMPP|VMPP|Household purchases of imports, purchasers' prices|Final demand|US$ million|Commodity;Region|As VMPB plus consumption taxes.
VDGB|VDGB|Government purchases of domestic goods, basic prices|Final demand|US$ million|Commodity;Region|Government consumption of domestically produced goods.
VDGP|VDGP|Government purchases of domestic goods, purchasers' prices|Final demand|US$ million|Commodity;Region|As VDGB plus taxes on government purchases.
VMGB|VMGB|Government purchases of imports, basic prices|Final demand|US$ million|Commodity;Region|Government consumption of imported goods.
VMGP|VMGP|Government purchases of imports, purchasers' prices|Final demand|US$ million|Commodity;Region|As VMGB plus taxes on government purchases.
VDIB|VDIB|Investment purchases of domestic goods, basic prices|Final demand|US$ million|Commodity;Region|Capital goods sourced domestically.
VDIP|VDIP|Investment purchases of domestic goods, purchasers' prices|Final demand|US$ million|Commodity;Region|As VDIB plus taxes on investment inputs.
VMIB|VMIB|Investment purchases of imports, basic prices|Final demand|US$ million|Commodity;Region|Imported capital goods.
VMIP|VMIP|Investment purchases of imports, purchasers' prices|Final demand|US$ million|Commodity;Region|As VMIB plus taxes on investment inputs.
ISEP|ISEP|Net investment input tax by source|Taxes and support|US$ million|Commodity;Region;Source|Tax wedge on capital goods, split between domestic and imported sourcing.
VXSB|VXSB|Bilateral exports at basic prices|Trade|US$ million|Commodity;Exporter;Importer|Exports valued in the exporting country's domestic market, before export taxes.
VFOB|VFOB|Bilateral exports FOB|Trade|US$ million|Commodity;Exporter;Importer|Exports at free-on-board prices. VFOB minus VXSB is the export tax.
VCIF|VCIF|Bilateral imports CIF|Trade|US$ million|Commodity;Exporter;Importer|Imports including international freight and insurance. VCIF minus VFOB is the trade and transport margin.
VMSB|VMSB|Bilateral imports at domestic basic prices|Trade|US$ million|Commodity;Exporter;Importer|Landed value after import duties. VMSB minus VCIF is the tariff paid.
VTWR|VTWR|International transport margins by mode|Trade|US$ million|Margin;Commodity;Exporter;Importer|Freight cost on each bilateral flow, split by transport mode.
VST|VST|Exports of international transport services|Trade|US$ million|Margin;Region|Each region's supply of shipping and freight services to the global margin pool.
TFRV|TFRV|Import duty revenue|Taxes and support|US$ million|Commodity;Exporter;Importer|Ordinary customs duty collected by the importing region.
VMRT|VMRT|Import duty revenue by tariff type|Taxes and support|US$ million|Tariff type;Commodity;Exporter;Importer|Splits TFRV into ad valorem and specific components.
XTRV|XTRV|Export tax revenue|Taxes and support|US$ million|Commodity;Exporter;Importer|Ordinary export tax collected by the exporting region. Negative values are export subsidies.
ADRV|ADRV|Anti-dumping duty revenue|Taxes and support|US$ million|Commodity;Exporter;Importer|Export tax equivalent of anti-dumping measures.
MFRV|MFRV|MFA quota rent|Taxes and support|US$ million|Commodity;Exporter;Importer|Export tax equivalent of Multi-Fibre Arrangement quota premia.
PURV|PURV|Price undertaking rent|Taxes and support|US$ million|Commodity;Exporter;Importer|Export tax equivalent of price undertakings.
VRRV|VRRV|Voluntary export restraint rent|Taxes and support|US$ million|Commodity;Exporter;Importer|Export tax equivalent of VERs.
SUBP|SUBPAR|CDE substitution parameter|Behavioural parameters|Parameter|Commodity;Region|Governs own-price responsiveness of private household demand.
INCP|INCPAR|CDE expansion parameter|Behavioural parameters|Parameter|Commodity;Region|Governs the income elasticity of private household demand.
ESBT|ESUBT|Elasticity: value added versus intermediates|Behavioural parameters|Elasticity|Activity;Region|CES substitution between the primary factor bundle and intermediates. Zero means Leontief.
ESBC|ESUBC|Elasticity: among intermediate inputs|Behavioural parameters|Elasticity|Activity;Region|CES substitution across intermediate inputs within an activity.
ESBV|ESUBVA|Elasticity: among primary factors|Behavioural parameters|Elasticity|Activity;Region|CES substitution between land, labour, capital and resources.
ESBD|ESUBD|Armington elasticity: domestic versus imported|Behavioural parameters|Elasticity|Commodity;Region|Top-level Armington substitution. Conventionally half of ESUBM.
ESBM|ESUBM|Armington elasticity: across import sources|Behavioural parameters|Elasticity|Commodity;Region|Second-level Armington substitution across supplying regions. The single most influential trade parameter.
ESBI|ESUBI|Armington elasticity: investment goods|Behavioural parameters|Elasticity|Region|Substitution across commodities in the capital goods bundle.
ESBS|ESUBS|Elasticity: international transport modes|Behavioural parameters|Elasticity|Margin|Substitution between shipping modes in the global margin pool.
ESBG|ESUBG|Elasticity: government demand|Behavioural parameters|Elasticity|Region|Substitution across commodities in government consumption.
ETRE|ETRAE|CET elasticity: sluggish factor mobility|Behavioural parameters|Elasticity|Endowment;Region|Transformation across sectors for imperfectly mobile factors. Negative by convention.
ETRQ|ETRAQ|CET elasticity: output mix by activity|Behavioural parameters|Elasticity|Activity;Region|Transformation across commodities produced by one activity (v7 MAKE matrix).
ESBQ|ESUBQ|Elasticity: commodity sourcing across activities|Behavioural parameters|Elasticity|Commodity;Region|Substitution across the activities supplying one commodity (v7 MAKE matrix).
SBCR|ESUBCR|Elasticity: intermediates, regional household level|Behavioural parameters|Elasticity|Activity;Region|Region-level counterpart of ESUBC.
SBVR|ESUBVAR|Elasticity: primary factors, regional household level|Behavioural parameters|Elasticity|Activity;Region|Region-level counterpart of ESUBVA.
SBDR|ESUBDR|Armington domestic versus imported, regional level|Behavioural parameters|Elasticity|Commodity;Region|Region-level counterpart of ESUBD.
SBMR|ESUBMR|Armington across sources, regional level|Behavioural parameters|Elasticity|Commodity;Region|Region-level counterpart of ESUBM.
RFLX|RORFLEX|Rate of return flexibility|Behavioural parameters|Parameter|Region|Controls how strongly investment reallocates to regions with higher returns.
RDLT|RORDELTA|Investment allocation rule|Behavioural parameters|Binary|Scalar|1 allocates investment by equalising rates of return; 0 keeps regional investment shares fixed.
EFLG|ENDOWFLAG|Endowment type flags|Behavioural parameters|Binary|Endowment;Endowment type|Marks each factor as perfectly mobile, sluggish or sector-specific.
ESMS|ESUPMS|Supply elasticity: mobile and sluggish factors|Behavioural parameters|Elasticity|Endowment;Region|Elasticity of aggregate factor supply.
ESPF|ESUPF|Supply elasticity: sector-specific factors|Behavioural parameters|Elasticity|Endowment;Activity;Region|Natural resource supply response.
DVER|VERNUM|Data format version|Metadata|Number|Scalar|Version number of the GTAP data structure.
DREL|DREL|Database release identifier|Metadata|Text|Text|Identifies the database vintage and reference year.
XXCR|XXCR|File creation program|Metadata|Text|Text|Which GEMPACK program wrote this file.
XXCD|XXCD|File creation date|Metadata|Text|Text|Timestamp written by GEMPACK.
XXCP|XXCP|Fortran compiler|Metadata|Text|Text|Compiler used to build the writing program.
REG|REG|Set: regions|Sets|Set|Element|Regions in the aggregation.
COMM|COMM|Set: commodities|Sets|Set|Element|Traded and non-traded commodities.
ACTS|ACTS|Set: activities|Sets|Set|Element|Producing industries.
ENDW|ENDW|Set: endowments|Sets|Set|Element|Primary factors of production.
ENDM|ENDWM|Set: mobile endowments|Sets|Set|Element|Factors that move freely between sectors.
ENDL|ENDWL|Set: labour endowments|Sets|Set|Element|Labour categories.
ENDC|ENDWC|Set: capital endowment|Sets|Set|Element|Capital.
ENDS|ENDWS|Set: sluggish endowments|Sets|Set|Element|Imperfectly mobile factors, allocated by a CET function.
ENDF|ENDWF|Set: sector-specific endowments|Sets|Set|Element|Factors fixed to one activity, typically natural resources.
MARG|MARG|Set: margin commodities|Sets|Set|Element|Commodities that provide international transport services.
RMUV|RMUV|Set: regions in the MUV index|Sets|Set|Element|Regions whose manufactures prices define the numeraire.
CMUV|CMUV|Set: commodities in the MUV index|Sets|Set|Element|Manufactures used to build the unit value index numeraire.
TARS|TARSET|Set: tariff components|Sets|Set|Element|Ad valorem and specific tariff components.
DREG|DREG|Set: source database regions|Sets|Set|Element|The 141 regions of the unaggregated database.
DCOM|DCOMM|Set: source database commodities|Sets|Set|Element|The 65 commodities of the unaggregated database.
DACT|DACTS|Set: source database activities|Sets|Set|Element|The 65 activities of the unaggregated database.
DEND|DENDW|Set: source database endowments|Sets|Set|Element|Factors before aggregation.
DMAR|DMARG|Set: source database margins|Sets|Set|Element|Margin commodities before aggregation.
MREG|MREG|Mapping: source regions to aggregate regions|Sets|Mapping|Element|Which underlying region maps into each aggregate region.
MCOM|MCOM|Mapping: source commodities to aggregate commodities|Sets|Mapping|Element|Commodity concordance.
MACT|MACT|Mapping: source activities to aggregate activities|Sets|Mapping|Element|Activity concordance.
MEND|MEND|Mapping: source endowments to aggregate endowments|Sets|Mapping|Element|Factor concordance.
MLEN|MLEN|Mapping: labour endowments|Sets|Mapping|Element|Labour concordance.
MCEN|MCEN|Mapping: capital endowment|Sets|Mapping|Element|Capital concordance.
MSEN|MSEN|Mapping: sluggish endowments|Sets|Mapping|Element|Sluggish factor concordance.
MFEN|MFEN|Mapping: sector-specific endowments|Sets|Mapping|Element|Natural resource concordance.
MMAR|MMAR|Mapping: margin commodities|Sets|Mapping|Element|Margin concordance."

gtap_header_dict <- local({
  d <- NULL
  function() {
    if (is.null(d)) {
      d <<- utils::read.delim(text = .header_txt, sep = "|", quote = "",
                              stringsAsFactors = FALSE, strip.white = TRUE)
      d$code <- tolower(d$code)
    }
    d
  }
})

## Look up one header. Always returns a list, even for unknown headers.
header_info <- function(code) {
  code <- tolower(code)
  d <- gtap_header_dict()
  i <- match(code, d$code)
  if (is.na(i)) {
    return(list(code = code, coef = toupper(code), label = toupper(code),
                group = "Other headers", units = "", dims = character(0),
                note = "Not in the dictionary. Dimension names are taken from the file itself."))
  }
  out <- as.list(d[i, ])
  out$dims <- if (nzchar(out$dims)) trimws(strsplit(out$dims, ";")[[1]]) else character(0)
  out
}

header_label <- function(code, with_code = TRUE) {
  h <- header_info(code)
  if (with_code) sprintf("%s -- %s", toupper(code), h$label) else h$label
}

## ---------------------------------------------------------------------------
## 2. Model variable dictionary (for .sl4 solution files) ---------------------
## ---------------------------------------------------------------------------

.var_map <- kv(c(
  ## Welfare and macro
  "ev=Equivalent variation (US$m)",
  "ev_alt=Equivalent variation, alternative decomposition (US$m)",
  "u=Per-capita utility of the regional household",
  "up=Per-capita utility from private consumption",
  "ug=Per-capita utility from government consumption",
  "y=Regional household income",
  "qgdp=Real GDP",
  "pgdp=GDP price index",
  "vgdp=Nominal GDP",
  "qcgds=Investment (capital goods output)",
  "pcgds=Price of capital goods",
  "qsave=Real saving",
  "psave=Price of saving",
  "ppriv=Private consumption price index",
  "pgov=Government consumption price index",
  "qpriv=Aggregate real private consumption",
  "qgov=Aggregate real government consumption",
  "pfactor=Regional primary factor price index",
  "pfactwld=Global primary factor price index (numeraire)",
  "pop=Population",
  "walraslack=Walras slack (should be zero)",
  "dtbal=Change in the trade balance (US$m)",
  "dtbaly=Change in the trade balance as a share of GDP",
  ## Output, prices, factors
  "qo=Output quantity",
  "po=Output price (basic)",
  "qoa=Activity output quantity",
  "poa=Activity output price",
  "qca=Commodity output by activity",
  "pca=Price of commodity output by activity",
  "qfe=Factor demand by activity",
  "pfe=Factor price paid by firms",
  "qes=Factor supply to an activity",
  "pes=Factor price received by owners",
  "qesf=Sector-specific factor supply",
  "qo_endw=Aggregate factor endowment",
  "peb=Factor price at basic values",
  "qva=Value added quantity",
  "pva=Value added price",
  "qint=Intermediate input composite quantity",
  "pint=Intermediate input composite price",
  ## Armington demands
  "qf=Intermediate demand by source",
  "pf=Intermediate price by source",
  "qfa=Composite intermediate demand",
  "pfa=Composite intermediate price",
  "qfd=Intermediate demand for domestic goods",
  "qfm=Intermediate demand for imported goods",
  "pfd=Price of domestic intermediates",
  "pfm=Price of imported intermediates",
  "qpa=Private household composite demand",
  "ppa=Private household composite price",
  "qpd=Private demand for domestic goods",
  "qpm=Private demand for imported goods",
  "ppd=Price of domestic goods to households",
  "ppm=Price of imported goods to households",
  "qga=Government composite demand",
  "pga=Government composite price",
  "qgd=Government demand for domestic goods",
  "qgm=Government demand for imported goods",
  "qia=Investment composite demand",
  "qid=Investment demand for domestic goods",
  "qim=Aggregate import demand",
  "pim=Aggregate import price",
  ## Trade
  "qxs=Bilateral export quantity",
  "pfob=Export price, FOB",
  "pcif=Import price, CIF",
  "pmds=Bilateral import price at domestic market values",
  "pms=Composite import price",
  "qxw=Aggregate export quantity",
  "pxw=Aggregate export price",
  "qiw=Aggregate import quantity",
  "piw=Aggregate import price",
  "qst=Supply of international transport services",
  "pt=Price of international transport services",
  "qtmfsd=Demand for transport services on a bilateral flow",
  "tot=Terms of trade",
  "psw=Export price index",
  "pdw=Import price index",
  ## Policy instruments
  "tms=Power of the import tariff",
  "tm=Import tariff shifter, all sources",
  "txs=Power of the bilateral export tax",
  "tx=Export tax shifter, all destinations",
  "to=Power of the output tax",
  "tf=Power of the tax on factor use",
  "tfd=Power of the tax on domestic intermediates",
  "tfm=Power of the tax on imported intermediates",
  "tpd=Power of the tax on domestic private consumption",
  "tpm=Power of the tax on imported private consumption",
  "tgd=Power of the tax on domestic government consumption",
  "tgm=Power of the tax on imported government consumption",
  "tp=Private consumption tax shifter",
  "tg=Government consumption tax shifter",
  "tinc=Income tax shifter",
  ## Technical change and slack variables
  "aoall=Output augmenting technical change, all inputs",
  "aoreg=Output technical change, all sectors in a region",
  "aosec=Output technical change, one sector in all regions",
  "ao=Output augmenting technical change",
  "afall=Intermediate input augmenting technical change",
  "afeall=Factor augmenting technical change",
  "afe=Factor augmenting technical change by factor",
  "ams=Import augmenting technical change (used for NTM shocks)",
  "atall=Transport technical change",
  "ava=Value added augmenting technical change",
  "incomeslack=Income slack variable",
  "endwslack=Endowment market slack variable",
  "tradslack=Trade balance slack variable",
  "cgdslack=Investment slack variable",
  "psaveslack=Saving price slack variable",
  "profitslack=Zero profit slack variable",
  ## GDyn / recursive dynamic variables
  "kb=Capital stock, beginning of period",
  "ke=Capital stock, end of period",
  "qk=Capital stock quantity",
  "rore=Expected net rate of return on capital",
  "rorc=Current net rate of return on capital",
  "rorg=Global net rate of return on capital",
  "rental=Rental rate on capital",
  "gret=Growth in the expected rate of return",
  "del_rore=Change in the expected rate of return",
  "wqhhld=Wealth of the regional household",
  "qwealth=Real wealth",
  "time=Length of the period in years"
))

var_label <- function(v, with_code = TRUE) {
  v <- tolower(v)
  lab <- unname(.var_map[v])
  lab[is.na(lab)] <- toupper(v[is.na(lab)])
  if (with_code) sprintf("%s -- %s", v, lab) else lab
}

## Percentage-change versus level-change variables: GEMPACK writes both into the
## sl4. Variables whose names start with "del_" or that are upper case in the
## TABLO file are ordinary change variables.
var_units <- function(v) {
  v <- tolower(v)
  ifelse(grepl("^(del_|d_)", v) | v %in% c("ev", "ev_alt", "dtbal", "dtbaly", "walraslack"),
         "change", "% change")
}

## ---------------------------------------------------------------------------
## 3. Set element names -------------------------------------------------------
## ---------------------------------------------------------------------------

.region_map <- kv(c(
  ## Common aggregate labels
  "canada=Canada", "usa=United States", "mexico=Mexico", "china=China",
  "india=India", "vietnam=Viet Nam", "uk=United Kingdom", "eu=European Union",
  "eu27=European Union (27)", "ea=East Asia", "sea=Southeast Asia",
  "la=Latin America and the Caribbean", "af=Africa", "row=Rest of the world",
  "rest=Rest of the world", "world=World", "na=North America",
  "aunz=Australia and New Zealand", "oceania=Oceania", "asia=Asia",
  "sasia=South Asia", "seasia=Southeast Asia", "eastasia=East Asia",
  "northam=North America", "southam=South America", "centralam=Central America",
  "resteur=Rest of Europe", "oasia=Other Asia and Middle East",
  "nafrica=North Africa", "ssafrica=Sub-Saharan Africa", "mena=Middle East and North Africa",
  ## ISO3 codes used in the unaggregated database
  "aus=Australia", "nzl=New Zealand", "xoc=Rest of Oceania", "chn=China",
  "hkg=Hong Kong SAR", "jpn=Japan", "kor=Korea, Rep.", "mng=Mongolia",
  "twn=Chinese Taipei", "xea=Rest of East Asia", "brn=Brunei", "khm=Cambodia",
  "idn=Indonesia", "lao=Lao PDR", "mys=Malaysia", "phl=Philippines",
  "sgp=Singapore", "tha=Thailand", "vnm=Viet Nam", "xse=Rest of Southeast Asia",
  "bgd=Bangladesh", "ind=India", "npl=Nepal", "pak=Pakistan", "lka=Sri Lanka",
  "afg=Afghanistan", "xsa=Rest of South Asia", "can=Canada", "mex=Mexico",
  "xna=Rest of North America", "arg=Argentina", "bol=Bolivia", "bra=Brazil",
  "chl=Chile", "col=Colombia", "ecu=Ecuador", "pry=Paraguay", "per=Peru",
  "ury=Uruguay", "ven=Venezuela", "xsm=Rest of South America", "cri=Costa Rica",
  "gtm=Guatemala", "hnd=Honduras", "nic=Nicaragua", "pan=Panama",
  "slv=El Salvador", "xca=Rest of Central America", "dom=Dominican Republic",
  "hti=Haiti", "jam=Jamaica", "pri=Puerto Rico", "tto=Trinidad and Tobago",
  "xcb=Rest of the Caribbean", "aut=Austria", "bel=Belgium", "bgr=Bulgaria",
  "hrv=Croatia", "cyp=Cyprus", "cze=Czechia", "dnk=Denmark", "est=Estonia",
  "fin=Finland", "fra=France", "deu=Germany", "grc=Greece", "hun=Hungary",
  "irl=Ireland", "ita=Italy", "lva=Latvia", "ltu=Lithuania", "lux=Luxembourg",
  "mlt=Malta", "nld=Netherlands", "pol=Poland", "prt=Portugal", "rou=Romania",
  "svk=Slovakia", "svn=Slovenia", "esp=Spain", "swe=Sweden",
  "gbr=United Kingdom", "che=Switzerland", "nor=Norway", "xef=Rest of EFTA",
  "alb=Albania", "srb=Serbia and Montenegro", "blr=Belarus", "rus=Russia",
  "ukr=Ukraine", "xee=Rest of Eastern Europe", "xer=Rest of Europe",
  "kaz=Kazakhstan", "kgz=Kyrgyzstan", "tjk=Tajikistan", "uzb=Uzbekistan",
  "xsu=Rest of the former Soviet Union", "arm=Armenia", "aze=Azerbaijan",
  "geo=Georgia", "bhr=Bahrain", "irn=Iran", "irq=Iraq", "isr=Israel",
  "jor=Jordan", "kwt=Kuwait", "lbn=Lebanon", "omn=Oman", "pse=Palestine",
  "qat=Qatar", "sau=Saudi Arabia", "syr=Syria", "tur=Turkiye",
  "are=United Arab Emirates", "xws=Rest of Western Asia", "dza=Algeria",
  "egy=Egypt", "mar=Morocco", "tun=Tunisia", "xnf=Rest of North Africa",
  "ben=Benin", "bfa=Burkina Faso", "cmr=Cameroon", "civ=Cote d'Ivoire",
  "gha=Ghana", "gin=Guinea", "mli=Mali", "ner=Niger", "nga=Nigeria",
  "sen=Senegal", "tgo=Togo", "xwf=Rest of Western Africa",
  "caf=Central African Republic", "tcd=Chad", "cog=Congo, Rep.",
  "cod=Congo, Dem. Rep.", "gnq=Equatorial Guinea", "gab=Gabon",
  "xac=Rest of South and Central Africa", "com=Comoros", "eth=Ethiopia",
  "ken=Kenya", "mdg=Madagascar", "mwi=Malawi", "mus=Mauritius",
  "moz=Mozambique", "rwa=Rwanda", "sdn=Sudan", "tza=Tanzania", "uga=Uganda",
  "zmb=Zambia", "zwe=Zimbabwe", "xec=Rest of Eastern Africa", "bwa=Botswana",
  "swz=Eswatini", "nam=Namibia", "zaf=South Africa",
  "xsc=Rest of South African Customs Union", "xtw=Rest of the world"
))

.sector_map <- kv(c(
  ## Aggregate sector codes used in this database
  "agricult=Agriculture", "frst_fsh=Forestry and fishing",
  "otherext=Mining and other extraction", "oil_gas=Oil and gas extraction",
  "procfood=Processed food", "bevtbco=Beverages and tobacco",
  "text_cloth=Textiles, apparel and leather",
  "wood_paper=Wood and paper products", "petrol=Refined petroleum and coke",
  "chemicals=Chemicals", "pharma=Pharmaceuticals",
  "rbr_plast=Rubber and plastics", "othminprds=Other non-metallic mineral products",
  "steel=Iron and steel", "othnfmtl=Non-ferrous metals",
  "metalprds=Fabricated metal products", "comp_elceq=Computers and electronics",
  "elctrcleq=Electrical equipment", "ome=Other machinery and equipment",
  "autos=Motor vehicles and parts", "othtranseq=Other transport equipment",
  "othmfct=Other manufacturing", "electrcty=Electricity",
  "othutil=Gas, water and other utilities", "construct=Construction",
  "ret_whl=Wholesale and retail trade", "accom_rec=Accommodation, food and recreation",
  "transland=Land transport", "transwa=Water and air transport",
  "warehouse=Warehousing and transport support", "ict=Information and communication",
  "busserv=Business and financial services",
  "govserv=Public administration, education and health",
  "dwellings=Dwellings (imputed housing services)",
  ## Standard 65-sector GTAP codes
  "pdr=Paddy rice", "wht=Wheat", "gro=Cereal grains nec",
  "v_f=Vegetables, fruit and nuts", "osd=Oil seeds",
  "c_b=Sugar cane and sugar beet", "pfb=Plant-based fibres", "ocr=Crops nec",
  "ctl=Cattle, sheep, goats and horses", "oap=Animal products nec",
  "rmk=Raw milk", "wol=Wool and silk-worm cocoons", "frs=Forestry",
  "fsh=Fishing", "coa=Coal", "oil=Crude oil", "gas=Natural gas",
  "oxt=Other extraction", "cmt=Bovine meat products", "omt=Meat products nec",
  "vol=Vegetable oils and fats", "mil=Dairy products", "pcr=Processed rice",
  "sgr=Sugar", "ofd=Food products nec", "b_t=Beverages and tobacco",
  "tex=Textiles", "wap=Wearing apparel", "lea=Leather products",
  "lum=Wood products", "ppp=Paper products and publishing",
  "p_c=Petroleum and coal products", "chm=Chemical products",
  "bph=Basic pharmaceutical products", "rpp=Rubber and plastic products",
  "nmm=Non-metallic mineral products", "i_s=Ferrous metals",
  "nfm=Metals nec", "fmp=Metal products",
  "ele=Computer, electronic and optical products", "eeq=Electrical equipment",
  "mvh=Motor vehicles and parts", "otn=Transport equipment nec",
  "omf=Manufactures nec", "ely=Electricity",
  "gdt=Gas manufacture and distribution", "wtr=Water", "cns=Construction",
  "trd=Trade", "afs=Accommodation and food services", "otp=Land transport",
  "wtp=Water transport", "atp=Air transport",
  "whs=Warehousing and support activities", "cmn=Communication",
  "ofi=Financial services nec", "ins=Insurance", "rsa=Real estate activities",
  "obs=Business services nec", "ros=Recreation and other services",
  "osg=Public administration and defence", "edu=Education",
  "hht=Human health and social work", "dwe=Dwellings"
))

.factor_map <- kv(c(
  "land=Land", "unsklab=Unskilled labour", "sklab=Skilled labour",
  "capital=Capital", "natres=Natural resources", "natlres=Natural resources",
  "lab=Labour", "labour=Labour", "labor=Labour",
  "tech_aspros=Technicians and associate professionals", "clerks=Clerks",
  "service_shop=Service and shop workers",
  "off_mgr_pros=Officials, managers and professionals",
  "ag_othlowsk=Agricultural and other low-skilled workers"
))

.misc_map <- kv(c(
  "adv=Ad valorem duty", "spe=Specific duty", "domestic=Domestic",
  "imported=Imported", "total=Total", "mobile=Perfectly mobile",
  "sluggish=Sluggish (CET allocated)", "specific=Sector specific"
))

## Generic tidy-up for codes that are not in any lookup table.
prettify_code <- function(x) {
  y <- gsub("^[ca]_", "", x)
  y <- gsub("[_.]+", " ", y)
  y <- trimws(y)
  ifelse(nzchar(y),
         paste0(toupper(substr(y, 1, 1)), substr(y, 2, nchar(y))),
         x)
}

## Map a vector of set element codes to readable names, given the role of the
## dimension (Region, Commodity, Activity, Endowment, ...).
pretty_elems <- function(x, role = "") {
  x <- as.character(x)
  key <- tolower(gsub("^[ca]_", "", x))
  role <- tolower(role)
  tbl <- if (grepl("region|exporter|importer|destination|^reg|^src|^dst|^r$|^s$", role)) {
    .region_map
  } else if (grepl("commodity|activity|sector|margin|^comm|^acts|^marg|^trad|^prod|^i$|^j$", role)) {
    .sector_map
  } else if (grepl("endowment|factor|labour|labor|^endw|^endm|^endl", role)) {
    .factor_map
  } else {
    c(.misc_map, .sector_map, .region_map, .factor_map)
  }
  out <- unname(tbl[key])
  ## fall back through the other tables, then to a tidy version of the code
  miss <- is.na(out)
  if (any(miss)) {
    alt <- unname(c(.region_map, .sector_map, .factor_map, .misc_map)[key[miss]])
    out[miss] <- alt
  }
  miss <- is.na(out)
  out[miss] <- prettify_code(x[miss])
  out
}
