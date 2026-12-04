!=================!
!   pg : ecnput   !
!=================!
! PG $Id$
! AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT,
! UT, WC, WS implementation of ECNPUT (SP08 + MOD14), renamed ECNPUT_PG. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/execon_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ECNPUT_PG_MOD
  implicit none
  private
  public :: ECNPUT_PG

contains

  subroutine ECNPUT_PG (WK3,IPNT,ILIMIT)
    use VARCFG_MOD, only: CFG_MAXSP
    use PUTGETSP_MOD, only: BFWRSP,IFWRSP,LFWRSP
    use PUTGETTR_MOD, only: BFWRTR
    use PUTGETSUBS_MOD, only: IFWRIT, LFWRIT, BFWRIT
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

    !  PUT THE INTEGER SCALARS.

    !  THE HARVEST-REVENUE LISTS HOLD MAX_HARVESTS ENTRIES, A CAPACITY DERIVED
    !  FROM THE SPECIES STORAGE. THE RESTART TRANSFERS THE SAME CAPACITY
    !  DERIVED FROM THE ACTIVE SPECIES COUNT (SP05); THE LISTS FILL FROM 1.
    NHRVSP = INT(0.5 * (MAXCYC * CFG_MAXSP + 1))

    INTS( 1) = annCostCnt
    INTS( 2) = annRevCnt
    INTS( 3) = econStartYear
    INTS( 4) = fixHrvCnt
    INTS( 5) = fixPctCnt
    INTS( 6) = pctMinUnits
    INTS( 7) = plntCostCnt
    INTS( 8) = varHrvCnt
    INTS( 9) = varPctCnt
    INTS(10) = burnCnt
    INTS(11) = hrvCstCnt
    INTS(12) = hrvRvnCnt
    INTS(13) = logTableId
    INTS(14) = mechCnt
    INTS(15) = startYear
    INTS(16) = specCstCnt
    INTS(17) = specRvnCnt
    INTS(18) = sumTableId
    INTS(19) = pretendStartYear
    INTS(20) = pretendEndYear
    call IFWRIT (WK3, IPNT, ILIMIT, INTS, MXI, 2)

    !  PUT THE INTEGER ARRAYS
    !  ONE DIMENSIONAL

    call IFWRIT (WK3,IPNT,ILIMIT, varHrvUnits, MAX_KEYWORDS,        2)
    call IFWRIT (WK3,IPNT,ILIMIT, varPctUnits, MAX_KEYWORDS,        2)
    call IFWRIT (WK3,IPNT,ILIMIT, plntCostUnits, MAX_PLANT_COSTS,   2)
    call IFWRSP (WK3,IPNT,ILIMIT,hrvRevCnt,MAX_REV_UNITS,2)
    call IFWRSP (WK3,IPNT,ILIMIT,hrvRevDiaIndx,MAX_REV_UNITS*MAX_KEYWORDS,2)
    call IFWRIT (WK3,IPNT,ILIMIT, burnCostDur, MAX_RATES,           2)
    call IFWRIT (WK3,IPNT,ILIMIT, mechCostDur, MAX_RATES,           2)
    call IFWRIT (WK3,IPNT,ILIMIT, annCostDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFWRIT (WK3,IPNT,ILIMIT, annRevDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFWRIT (WK3,IPNT,ILIMIT, fixHrvDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFWRIT (WK3,IPNT,ILIMIT, fixPctDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFWRIT (WK3,IPNT,ILIMIT, varHrvDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFWRIT (WK3,IPNT,ILIMIT, varPctDur,&
         &MAX_KEYWORDS*MAX_RATES,                            2)
    call IFWRIT (WK3,IPNT,ILIMIT, plntCostDur,&
         &MAX_PLANT_COSTS*MAX_RATES,                         2)
    call IFWRSP (WK3,IPNT,ILIMIT,hrvRevDur,MAX_REV_UNITS*MAX_KEYWORDS*MAX_RATES,2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvCstKeywd, MAX_COSTS,           2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvCstTime,  MAX_COSTS,           2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvCstTyp,   MAX_COSTS,           2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvRvnKeywd, NHRVSP,              2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvRvnSp,    NHRVSP,              2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvRvnTime,  NHRVSP,              2)
    call IFWRIT (WK3,IPNT,ILIMIT, hrvRvnUnits, NHRVSP,              2)

    !  PUT THE LOGICAL SCALARS.

    LOGICS ( 1) = noLogStockTable
    LOGICS ( 2) = noOutputTables
    LOGICS ( 3) = isFirstEcon
    LOGICS ( 4) = doSev
    LOGICS ( 5) = isEconToBe
    LOGICS ( 6) = isPretendActive
    call LFWRIT (WK3, IPNT, ILIMIT, LOGICS, MXL, 2)

    !  LOGICAL ARRAYS

    call LFWRSP (WK3,IPNT,ILIMIT,hasRevAmt,MAX_REV_UNITS,2)

    !  PUT THE REAL SCALARS.

    REALS ( 1) = burnCostAmt
    REALS ( 2) = dbhSq
    REALS ( 3) = discountRate
    REALS ( 4) = mechCostAmt
    REALS ( 5) = pctMinDbh
    REALS ( 6) = pctMinVolume
    REALS ( 7) = sevInput
    REALS ( 8) = costDisc
    REALS ( 9) = costUndisc
    REALS (10) = rate
    REALS (11) = revDisc
    REALS (12) = revUndisc
    REALS (13) = sevAnnCst
    REALS (14) = sevAnnRvn
    call BFWRIT (WK3, IPNT, ILIMIT, REALS, MXR,                     2)

    !  REAL ARRYS

    call BFWRIT (WK3,IPNT,ILIMIT, hrvCostBf, MAX_KEYWORDS,          2)
    call BFWRIT (WK3,IPNT,ILIMIT, hrvCostFt3, MAX_KEYWORDS,         2)
    call BFWRIT (WK3,IPNT,ILIMIT, hrvCostTpa, MAX_KEYWORDS,         2)
    call BFWRIT (WK3,IPNT,ILIMIT,lbsFt3Amt,CFG_MAXSP,                   2)
    do I = TPA,FT3_100
       call BFWRIT (WK3,IPNT,ILIMIT,harvest(I),1,                    2)
    end do
    call BFWRIT (WK3,IPNT,ILIMIT,annCostAmt,MAX_KEYWORDS,           2)
    call BFWRIT (WK3,IPNT,ILIMIT,annRevAmt,MAX_KEYWORDS,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,fixHrvAmt,MAX_KEYWORDS,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,fixPctAmt,MAX_KEYWORDS,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,pctBf,MAX_KEYWORDS,                2)
    call BFWRIT (WK3,IPNT,ILIMIT,pctFt3,MAX_KEYWORDS,               2)
    call BFWRIT (WK3,IPNT,ILIMIT,pctTpa,MAX_KEYWORDS,               2)
    call BFWRIT (WK3,IPNT,ILIMIT,varHrvAmt,MAX_KEYWORDS,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,varHrvDbhLo,MAX_KEYWORDS,          2)
    call BFWRIT (WK3,IPNT,ILIMIT,varHrvDbhHi,MAX_KEYWORDS,          2)
    call BFWRIT (WK3,IPNT,ILIMIT,varPctAmt,MAX_KEYWORDS,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,varPctDbhLo,MAX_KEYWORDS,          2)
    call BFWRIT (WK3,IPNT,ILIMIT,varPctDbhHi,MAX_KEYWORDS,          2)

    call BFWRIT (WK3,IPNT,ILIMIT,plntCostAmt,MAX_PLANT_COSTS,       2)

    call BFWRIT (WK3,IPNT,ILIMIT,burnCostRate,MAX_RATES,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,mechCostRate,MAX_RATES,            2)

    call BFWRIT (WK3,IPNT,ILIMIT,annCostRate,MAX_KEYWORDS&
         &*MAX_RATES, 2)
    call BFWRIT (WK3,IPNT,ILIMIT,annRevRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFWRIT (WK3,IPNT,ILIMIT,fixHrvRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFWRIT (WK3,IPNT,ILIMIT,fixPctRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFWRIT (WK3,IPNT,ILIMIT,varHrvRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFWRIT (WK3,IPNT,ILIMIT,varPctRate,MAX_KEYWORDS*MAX_RATES, 2)
    call BFWRIT (WK3,IPNT,ILIMIT,plntCostRate,MAX_PLANT_COSTS*&
         &MAX_RATES, 2)

    call BFWRSP (WK3,IPNT,ILIMIT,hrvRevPrice,MAX_REV_UNITS*MAX_KEYWORDS,2)
    call BFWRSP (WK3,IPNT,ILIMIT,hrvRevDia,MAX_REV_UNITS*MAX_KEYWORDS,2)
    call BFWRSP (WK3,IPNT,ILIMIT,revVolume,MAX_REV_UNITS*MAX_KEYWORDS,2)

    call BFWRSP (WK3,IPNT,ILIMIT,hrvRevRate,MAX_REV_UNITS*MAX_KEYWORDS*MAX_RATES,2)

    !  THE LOG ARRAYS ARE (MAXTRE,MAX_LOGS); BFWRTR MOVES THE SAME WORDS AS
    !  BEFORE WHATEVER THE STORAGE SIZE (SP06). WHICH WORDS THOSE ARE IS
    !  BUG 72.
    call BFWRTR (WK3,IPNT,ILIMIT,logBfVol,ITRN*MAX_LOGS,          2)
    call BFWRTR (WK3,IPNT,ILIMIT,logDibBf, ITRN*MAX_LOGS,         2)
    call BFWRTR (WK3,IPNT,ILIMIT,logFt3Vol,ITRN*MAX_LOGS,         2)
    call BFWRTR (WK3,IPNT,ILIMIT,logDibFt3,ITRN*MAX_LOGS,         2)
    call BFWRIT (WK3,IPNT,ILIMIT,hrvCstAmt,    MAX_COSTS,         2)
    call BFWRIT (WK3,IPNT,ILIMIT,hrvRvnAmt,    NHRVSP,            2)
    call BFWRIT (WK3,IPNT,ILIMIT,undiscCost,   MAX_YEARS,         2)
    call BFWRIT (WK3,IPNT,ILIMIT,undiscRev,    MAX_YEARS,         2)
    return
  end subroutine ECNPUT_PG

end module ECNPUT_PG_MOD
