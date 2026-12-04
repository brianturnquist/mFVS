!=================!
!   pg : ecnget   !
!=================!
! PG $Id$
! AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT,
! UT, WC, WS implementation of ECNGET (SP08 + MOD14), renamed ECNGET_PG. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/execon_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ECNGET_PG_MOD
  implicit none
  private
  public :: ECNGET_PG

contains

  subroutine ECNGET_PG (WK3,IPNT,ILIMIT)
    use VARCFG_MOD, only: CFG_MAXSP
    use PUTGETSP_MOD, only: BFRDSP,IFRDSP,LFRDSP
    use PUTGETTR_MOD, only: BFRDTR
    use PUTGETSUBS_MOD, only: IFREAD, LFREAD, BFREAD
    use ECNCOM_MOD, only: MAX_KEYWORDS, MAX_LOGS, MAX_PLANT_COSTS, MAX_RATES, MAX_REV_UNITS, &
         &TPA, FT3_100, ANNCOSTCNT, ANNREVCNT, ECONSTARTYEAR, FIXHRVCNT, FIXPCTCNT, &
         &PCTMINUNITS, PLNTCOSTCNT, VARHRVCNT, VARPCTCNT, VARHRVUNITS, VARPCTUNITS, &
         &PLNTCOSTUNITS, HRVREVCNT, HRVREVDIAINDX, DOSEV, NOLOGSTOCKTABLE, NOOUTPUTTABLES, &
         &ISECONTOBE, ISFIRSTECON, HASREVAMT, BURNCOSTAMT, DBHSQ, DISCOUNTRATE, MECHCOSTAMT, &
         &PCTMINDBH, PCTMINVOLUME, SEVINPUT, LBSFT3AMT, HARVEST, ANNCOSTAMT, ANNREVAMT, &
         &FIXHRVAMT, FIXPCTAMT, HRVCOSTBF, HRVCOSTFT3, HRVCOSTTPA, PCTBF, PCTFT3, PCTTPA, &
         &VARHRVAMT, VARHRVDBHLO, VARHRVDBHHI, VARPCTAMT, VARPCTDBHLO, VARPCTDBHHI, &
         &PLNTCOSTAMT, BURNCOSTDUR, MECHCOSTDUR, BURNCOSTRATE, MECHCOSTRATE, ANNCOSTDUR, &
         &ANNREVDUR, FIXHRVDUR, FIXPCTDUR, VARHRVDUR, VARPCTDUR, PLNTCOSTDUR, ANNCOSTRATE, &
         &ANNREVRATE, FIXHRVRATE, FIXPCTRATE, VARHRVRATE, VARPCTRATE, PLNTCOSTRATE, &
         &HRVREVPRICE, HRVREVDIA, REVVOLUME, HRVREVDUR, HRVREVRATE, LOGBFVOL, LOGDIBBF, &
         &LOGFT3VOL, LOGDIBFT3
    use ECNCOMSAVES_MOD, only: MAX_YEARS, MAX_COSTS, BURNCNT, HRVCSTCNT, HRVRVNCNT, LOGTABLEID, &
         &MECHCNT, STARTYEAR, SPECCSTCNT, SPECRVNCNT, SUMTABLEID, COSTDISC, COSTUNDISC, RATE, &
         &REVDISC, REVUNDISC, SEVANNCST, SEVANNRVN, UNDISCCOST, UNDISCREV, HRVCSTKEYWD, &
         &HRVCSTTIME, HRVCSTTYP, HRVRVNKEYWD, HRVRVNSP, HRVRVNTIME, HRVRVNUNITS, HRVCSTAMT, &
         &HRVRVNAMT, ISPRETENDACTIVE, PRETENDSTARTYEAR, PRETENDENDYEAR
    use CONTRL_MOD, only: ITRN
    implicit none

    !     STORE THE ECONOMIC DATA FOR A GIVEN STAND.

    !     PART OF THE PARALLEL PROCESSING EXTENSION TO PROGNOSIS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: MXL,MXI,MXR

    parameter (MXL = 6,MXI = 20,MXR = 14)
    integer :: ILIMIT,IPNT,I,NHRVSP
    logical :: LOGICS(MXL)
    real    :: WK3 (MAXTRE)
    integer :: INTS (MXI)
    real    :: REALS (MXR)

    !  GET THE INTEGER SCALARS.

    !  THE HARVEST-REVENUE LISTS HOLD MAX_HARVESTS ENTRIES, A CAPACITY DERIVED
    !  FROM THE SPECIES STORAGE. THE RESTART TRANSFERS THE SAME CAPACITY
    !  DERIVED FROM THE ACTIVE SPECIES COUNT (SP05); THE LISTS FILL FROM 1.
    NHRVSP = INT(0.5 * (MAXCYC * CFG_MAXSP + 1))

    call IFREAD (WK3, IPNT, ILIMIT, INTS, MXI, 2)
    annCostCnt = INTS( 1)
    annRevCnt = INTS( 2)
    econStartYear = INTS( 3)
    fixHrvCnt = INTS( 4)
    fixPctCnt = INTS( 5)
    pctMinUnits = INTS( 6)
    plntCostCnt = INTS( 7)
    varHrvCnt = INTS( 8)
    varPctCnt = INTS( 9)
    burnCnt = INTS(10)
    hrvCstCnt = INTS(11)
    hrvRvnCnt = INTS(12)
    logTableId = INTS(13)
    mechCnt = INTS(14)
    startYear = INTS(15)
    specCstCnt = INTS(16)
    specRvnCnt = INTS(17)
    sumTableId = INTS(18)
    pretendStartYear = INTS(19)
    pretendEndYear = INTS(20)

    !  GET THE INTEGER ARRAYS
    !  ONE DIMENSIONAL

    call IFREAD (WK3,IPNT,ILIMIT, varHrvUnits, MAX_KEYWORDS,        2)
    call IFREAD (WK3,IPNT,ILIMIT, varPctUnits, MAX_KEYWORDS,        2)
    call IFREAD (WK3,IPNT,ILIMIT, plntCostUnits, MAX_PLANT_COSTS,   2)
    call IFRDSP (WK3,IPNT,ILIMIT,hrvRevCnt,MAX_REV_UNITS,2)
    call IFRDSP (WK3,IPNT,ILIMIT,hrvRevDiaIndx,MAX_REV_UNITS*MAX_KEYWORDS,2)
    call IFREAD (WK3,IPNT,ILIMIT, burnCostDur, MAX_RATES,           2)
    call IFREAD (WK3,IPNT,ILIMIT, mechCostDur, MAX_RATES,           2)
    call IFREAD (WK3,IPNT,ILIMIT, annCostDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFREAD (WK3,IPNT,ILIMIT, annRevDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFREAD (WK3,IPNT,ILIMIT, fixHrvDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFREAD (WK3,IPNT,ILIMIT, fixPctDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFREAD (WK3,IPNT,ILIMIT, varHrvDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFREAD (WK3,IPNT,ILIMIT, varPctDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFREAD (WK3,IPNT,ILIMIT, plntCostDur,&
         &MAX_PLANT_COSTS*MAX_RATES,                         2)
    call IFRDSP (WK3,IPNT,ILIMIT,hrvRevDur,MAX_REV_UNITS*MAX_KEYWORDS*MAX_RATES,2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvCstKeywd, MAX_COSTS,           2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvCstTime,  MAX_COSTS,           2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvCstTyp,   MAX_COSTS,           2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvRvnKeywd, NHRVSP,              2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvRvnSp,    NHRVSP,              2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvRvnTime,  NHRVSP,              2)
    call IFREAD (WK3,IPNT,ILIMIT, hrvRvnUnits, NHRVSP,              2)

    !  GET THE LOGICAL SCALARS.

    call LFREAD (WK3, IPNT, ILIMIT, LOGICS, MXL, 2)
    noLogStockTable = LOGICS ( 1)
    noOutputTables = LOGICS ( 2)
    isFirstEcon = LOGICS ( 3)
    doSev = LOGICS ( 4)
    isEconToBe = LOGICS ( 5)
    isPretendActive = LOGICS ( 6)

    !  LOGICAL ARRAYS

    call LFRDSP (WK3,IPNT,ILIMIT,hasRevAmt,MAX_REV_UNITS,2)

    !  GET THE REAL SCALARS.

    call BFREAD (WK3, IPNT, ILIMIT, REALS, MXR,                     2)
    burnCostAmt = REALS ( 1)
    dbhSq = REALS ( 2)
    discountRate = REALS ( 3)
    mechCostAmt = REALS ( 4)
    pctMinDbh = REALS ( 5)
    pctMinVolume = REALS ( 6)
    sevInput = REALS ( 7)
    costDisc = REALS ( 8)
    costUndisc = REALS ( 9)
    rate = REALS (10)
    revDisc = REALS (11)
    revUndisc = REALS (12)
    sevAnnCst = REALS (13)
    sevAnnRvn = REALS (14)

    !  REAL ARRYS

    call BFREAD (WK3,IPNT,ILIMIT, hrvCostBf, MAX_KEYWORDS,          2)
    call BFREAD (WK3,IPNT,ILIMIT, hrvCostFt3, MAX_KEYWORDS,         2)
    call BFREAD (WK3,IPNT,ILIMIT, hrvCostTpa, MAX_KEYWORDS,         2)
    call BFREAD (WK3,IPNT,ILIMIT,lbsFt3Amt,CFG_MAXSP,                   2)
    do I = TPA,FT3_100
       call BFREAD (WK3,IPNT,ILIMIT,harvest(I),1,                      2)
    end do
    call BFREAD (WK3,IPNT,ILIMIT,annCostAmt,MAX_KEYWORDS,           2)
    call BFREAD (WK3,IPNT,ILIMIT,annRevAmt,MAX_KEYWORDS,            2)
    call BFREAD (WK3,IPNT,ILIMIT,fixHrvAmt,MAX_KEYWORDS,            2)
    call BFREAD (WK3,IPNT,ILIMIT,fixPctAmt,MAX_KEYWORDS,            2)
    call BFREAD (WK3,IPNT,ILIMIT,pctBf,MAX_KEYWORDS,                2)
    call BFREAD (WK3,IPNT,ILIMIT,pctFt3,MAX_KEYWORDS,               2)
    call BFREAD (WK3,IPNT,ILIMIT,pctTpa,MAX_KEYWORDS,               2)
    call BFREAD (WK3,IPNT,ILIMIT,varHrvAmt,MAX_KEYWORDS,            2)
    call BFREAD (WK3,IPNT,ILIMIT,varHrvDbhLo,MAX_KEYWORDS,          2)
    call BFREAD (WK3,IPNT,ILIMIT,varHrvDbhHi,MAX_KEYWORDS,          2)
    call BFREAD (WK3,IPNT,ILIMIT,varPctAmt,MAX_KEYWORDS,            2)
    call BFREAD (WK3,IPNT,ILIMIT,varPctDbhLo,MAX_KEYWORDS,          2)
    call BFREAD (WK3,IPNT,ILIMIT,varPctDbhHi,MAX_KEYWORDS,          2)

    call BFREAD (WK3,IPNT,ILIMIT,plntCostAmt,MAX_PLANT_COSTS,       2)

    call BFREAD (WK3,IPNT,ILIMIT,burnCostRate,MAX_RATES,            2)
    call BFREAD (WK3,IPNT,ILIMIT,mechCostRate,MAX_RATES,            2)

    call BFREAD (WK3,IPNT,ILIMIT,annCostRate,MAX_KEYWORDS&
         &*MAX_RATES, 2)
    call BFREAD (WK3,IPNT,ILIMIT,annRevRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFREAD (WK3,IPNT,ILIMIT,fixHrvRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFREAD (WK3,IPNT,ILIMIT,fixPctRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFREAD (WK3,IPNT,ILIMIT,varHrvRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFREAD (WK3,IPNT,ILIMIT,varPctRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFREAD (WK3,IPNT,ILIMIT,plntCostRate,MAX_PLANT_COSTS*&
         &MAX_RATES, 2)

    call BFRDSP (WK3,IPNT,ILIMIT,hrvRevPrice,MAX_REV_UNITS*MAX_KEYWORDS,2)
    call BFRDSP (WK3,IPNT,ILIMIT,hrvRevDia,MAX_REV_UNITS*MAX_KEYWORDS,2)
    call BFRDSP (WK3,IPNT,ILIMIT,revVolume,MAX_REV_UNITS*MAX_KEYWORDS,2)

    call BFRDSP (WK3,IPNT,ILIMIT,hrvRevRate,MAX_REV_UNITS*MAX_KEYWORDS*MAX_RATES,2)

    !  SEE ECNPUT: SAME WORDS AS BEFORE AT ANY STORAGE SIZE (SP06); BUG 72.
    call BFRDTR (WK3,IPNT,ILIMIT,logBfVol,ITRN*MAX_LOGS,         2)
    call BFRDTR (WK3,IPNT,ILIMIT,logDibBf, ITRN*MAX_LOGS,        2)
    call BFRDTR (WK3,IPNT,ILIMIT,logFt3Vol,ITRN*MAX_LOGS,        2)
    call BFRDTR (WK3,IPNT,ILIMIT,logDibFt3,ITRN*MAX_LOGS,        2)
    call BFREAD (WK3,IPNT,ILIMIT,hrvCstAmt,    MAX_COSTS,        2)
    call BFREAD (WK3,IPNT,ILIMIT,hrvRvnAmt,    NHRVSP,           2)
    call BFREAD (WK3,IPNT,ILIMIT,undiscCost,   MAX_YEARS,        2)
    call BFREAD (WK3,IPNT,ILIMIT,undiscRev,    MAX_YEARS,        2)
    return
  end subroutine ECNGET_PG

end module ECNGET_PG_MOD
