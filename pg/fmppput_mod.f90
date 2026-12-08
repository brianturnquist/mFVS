!==================!
!   pg : fmppput   !
!==================!
! PG $Id$
! Checked home of FMPPPUT (MOD13g). Internal callers import it from this
! module, so the compiler checks its arguments; pg/fmppput.f90 keeps the legacy
! external procedure.
module FMPPPUT_MOD
  implicit none
  private
  public :: FMPPPUT

contains

  subroutine FMPPPUT (WK3, IPNT, ILIMIT)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTRE
    use PUTGETSP_MOD, only: BFWRSP
    use PUTGETTR_MOD, only: BFWRTR
    use PUTGETSUBS_MOD, only: IFWRIT, LFWRIT, BFWRIT
    use SVS_STATE_MOD, only: MXSVOB, NSVOBJ
    use FMCFIM_BC_MOD, only: CFIM_DEBUG_FILE
    use FMCOM_MOD, only: ALLDWN, BURNYR, CANMHT, CBHCUT, COVTYP, CRBURN, CROWNW, CURKIL, CWD, &
         &CWD2B, CWD2B2, CWDVOL, CWDCOV, CWDCUT, CWDNEW, DBHS, DECAYX, DENIH, DENIS, DEND, DKR, &
         &DKRCLS, DKRDEF, DSPDBH, FALLX, FIRKIL, FOLMC, FMICR, FMKOD, FLIVE, FMPROB, FMTBA, &
         &FMSLOP, NFMSVPX, FTREAT, FUAREA, GROW, HARD, HARTYP, HARVYR, HTDEAD, HTIH, HTIS, &
         &HTR1, HTR2, HTX, HTXSFT, ICANSP, ICBHMT, IFMYR1, IFMYR2, IFTYR, ISALVC, ISALVS, &
         &ISNGSM, JCOUT, JFROUT, JLOUT, LANHED, LEAFLF, LFMON, LFMON2, LFROUT, LIMBRK, LSHEAD, &
         &LDHEAD, LDYNFM, LVWEST, LREMT, MAXHT, MINHT, NSNAG, NYRS, OLDCOVTYP, OLDICT, OLDICT2, &
         &OLDICTWT, NZERO, OLDCRL, OLDHT, OLDCRW, PBFRIH, PBFRIS, PBSCOR, PBSOFT, PBSIZE, &
         &PBSMAL, PBTIME, PBURNYR, PERCOV, PRDUFF, PRPILE, PRSNAG, PSOFT, SALVSPA, SCCF, &
         &SETDECAY, SNGNEW, SNPRCL, SPS, TCWD, TCWD2, TFALL, TODUFF, TONRMC, TONRMS, TONRMH, &
         &TOTACR, V2T, YRDEAD, SPSSALV, NSNAGSALV, DBHSSALV, HTIHSALV, HTISSALV, HTDEADSALV, &
         &HARDSALV, PREMST, PREMCR, ISPCC, DBHC, HTC, CROWNWC, ICYCRM, ITRNL
    use FMFCOM_MOD, only: ACTCBH, ATEMP, BURNSEAS, BURNED, BURNLV, BURNCR, CANCLS, CORFAC, CCCHNG, &
         &CCCRIT, CBD, DEPTH, DPMOD, EXPOSR, FIRACR, FIRTYPE, FLAG, FM89YR, FMACRE, FMDEP, FMDUSR, &
         &FMLOAD, FMOD, FWG, FWIND, FWT, FWTUSR, IFLOGIC, IFMSET, IFUELMON, IDBRN, IDFUL, IDMRT, &
         &IDFLAL, IDPFLM, IDSHEAT, IBRPAS, IFLPAS, IMRPAS, IFAPAS, IPFPAS, ISNAGB, ISNAGE, IDWPAS, &
         &IDCPAS, IDDWRP, IDDWCV, IDRYB, IDRYE, JSNOUT, LARGE, SMALL, OLARGE, OSMALL, LHEAD, &
         &LFLBRN, LUSRFM, LATFUEL, LATSHRB, LPRV89, LSW, LOWDBH, MEXT, MINSOL, MOIS, MOISEX, MPS, &
         &ND, NL, NFMODS, PBRNCR, PFLACR, PFLAM, PLSIZ, POTSEAS, POTTYP, POTPAB, POTEMP, POTKIL, &
         &POTVOL, POTFSR, POTRINT, PRESVL, PRV8, PRV9, PREWND, RFINAL, SCH, SLCHNG, SLCRIT, &
         &SOILTP, SURFVL, SMOKE, SCBE, SFRATE, SIRXI, SPHIS, SRHOBQ, SSIGMA, SXIR, TCLOAD, USAV, &
         &UBD, ULHV, IDCRPT, ICRPAS, IDCHRV, ICHPAS, ICMETH, ICMETRC, ICHABT, CRDCAY, CDBRK, &
         &BIOCON, BIOLIVE, BIOREM, BIOSNAG, BIODDW, BIOFLR, BIOSHRB, BIOROOT, FATE, CARBVAL, &
         &CFIM_ON, CFIM_BD, CFIM_DC, CFIM_INPUT, POTCONS
    use FMSVCM_MOD, only: NFLPTS, FMY1, FMY2, OFFSET, CATCHUP, FLPART, FLAMEHT, IFMTYP, &
         &IOBJTPTMP, IS2FTMP
    use CONTRL_MOD, only: ITRN
    implicit none

    !  Purpose:
    !     Put (write) the Fire Model data for a given stand to DA file.

    !  Call list definitions:
    !     ILIMIT: (I)  Size of buffer WK3.
    !     IPNT:   (IO) Pointer to curent element in print buffer WK3.
    !     WK3:    (IO) Work array used as a buffer.

    !     INTS:   Array of length MXI to hold integer values.
    !     LOGICS: Array of length MXL to hold logical values.
    !     REALS:  Array of length XMR to hold real values.

    !     Parameter statements.

    ! Variables
    integer :: MXL,MXR,MXI
    parameter (MXL = 15,MXR = 56,MXI = 86)

    !     Parameter and other include files that are not stored here

    ! Common blocks
    include 'PRGPRM.f90'

    !     Include files that are stored here

    include 'FMPARM.f90'

    logical :: LOGICS(MXL)
    integer :: INTS(MXI),I,ILIMIT,IPNT,NSNAGZ
    real    :: REALS(MXR),WK3(*)

    INTS(  1) = IFMTYP
    INTS(  2) = ACTCBH
    INTS(  3) = ATEMP
    INTS(  4) = BURNYR
    INTS(  5) = COVTYP
    INTS(  6) = FIRTYPE
    INTS(  7) = FMKOD
    INTS(  8) = FTREAT
    INTS(  9) = HARTYP
    INTS( 10) = HARVYR
    INTS( 11) = IBRPAS
    INTS( 12) = IDBRN
    INTS( 13) = IDFLAL
    INTS( 14) = IDFUL
    INTS( 15) = IDMRT
    INTS( 16) = IDPFLM
    INTS( 17) = IDRYB
    INTS( 18) = IDRYE
    INTS( 19) = IFAPAS
    INTS( 20) = 0 ! NOT USED
    INTS( 21) = 0 ! NOT USED
    INTS( 22) = IFLPAS
    INTS( 23) = 0 ! NOT USED
    INTS( 24) = 0 ! NOT USED
    INTS( 25) = 0 ! NOT USED
    INTS( 26) = 0 ! NOT USED
    INTS( 27) = 0 ! NOT USED
    INTS( 28) = 0 ! NOT USED
    INTS( 29) = IFMYR1
    INTS( 30) = IFMYR2
    INTS( 31) = IFTYR
    INTS( 32) = IMRPAS
    INTS( 33) = 0 ! NOT USED
    INTS( 34) = 0 ! NOT USED
    INTS( 35) = IPFPAS
    INTS( 36) = ISALVC
    INTS( 37) = ISALVS
    INTS( 38) = ISNAGB
    INTS( 39) = ISNAGE
    INTS( 40) = ISNGSM
    INTS( 41) = JCOUT
    INTS( 42) = JSNOUT
    INTS( 43) = ND
    INTS( 44) = NFMODS
    INTS( 45) = NFMSVPX
    INTS( 46) = NL
    INTS( 47) = NSNAG
    INTS( 48) = OLDCOVTYP
    INTS( 49) = OLDICT
    INTS( 50) = OLDICT2
    INTS( 51) = PBURNYR
    INTS( 52) = FM89YR
    INTS( 53) = ICBHMT
    INTS( 54) = ICANSP
    INTS( 55) = BURNSEAS
    INTS( 56) = IDSHEAT
    INTS( 57) = 0 ! NOT USED
    INTS( 58) = 0 ! NOT USED
    INTS( 59) = SOILTP
    INTS( 60) = 0 ! NOT USED
    INTS( 61) = 0 ! NOT USED
    INTS( 62) = NSNAGSALV
    INTS( 63) = NYRS
    !------- Carbon reporting INTEGER variables --------
    INTS( 64) = ICHABT
    INTS( 65) = ICHPAS
    INTS( 66) = 0 ! NOT USED
    INTS( 67) = 0 ! NOT USED
    INTS( 68) = ICMETRC
    INTS( 69) = ICMETH
    INTS( 70) = ICRPAS
    INTS( 71) = 0 ! NOT USED
    INTS( 72) = 0 ! NOT USED
    INTS( 73) = IDCHRV
    INTS( 74) = IDCRPT
    !------- new FFE INTEGER variables --------
    INTS( 75) = IFLOGIC
    INTS( 76) = IFMSET
    INTS( 77) = ICYCRM
    INTS( 78) = ITRNL
    !------- new FFE INTEGER variables for down wood reports --------
    INTS( 79) = IDWPAS
    INTS( 80) = 0 ! NOT USED
    INTS( 81) = 0 ! NOT USED
    INTS( 82) = IDCPAS
    INTS( 83) = 0 ! NOT USED
    INTS( 84) = 0 ! NOT USED
    INTS( 85) = IDDWRP
    INTS( 86) = IDDWCV

    call IFWRIT (WK3, IPNT, ILIMIT, INTS, MXI, 2)

    NSNAGZ = MAX(NSNAG,1)
    call IFWRIT (WK3, IPNT, ILIMIT, DKRCLS, CFG_MAXSP       , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, FLAG, 3             , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, FMDUSR, 4           , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, FMOD, MXFMOD        , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, GROW,  ITRN         , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, IOBJTPTMP, NSVOBJ   , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, IS2FTMP,   NSVOBJ   , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, JFROUT, 3           , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, JLOUT,  3           , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, MPS,    8           , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, PLSIZ,  2           , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, POTSEAS, 2          , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, POTTYP, 2           , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, SPS,    NSNAGZ      , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, SPSSALV, NSNAGZ     , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, SURFVL, MXDFMD*2*4  , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, YRDEAD, NSNAGZ      , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, FMICR, CFG_MAXTRE       , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, IFUELMON, MXDFMD    , 2)
    call IFWRIT (WK3, IPNT, ILIMIT, ISPCC, CFG_MAXTRE       , 2)

    LOGICS ( 1) = LANHED
    LOGICS ( 2) = LATFUEL
    LOGICS ( 3) = LDHEAD
    LOGICS ( 4) = LDYNFM
    LOGICS ( 5) = LFLBRN
    LOGICS ( 6) = LFMON
    LOGICS ( 7) = LFMON2
    LOGICS ( 8) = LHEAD
    LOGICS ( 9) = LREMT
    LOGICS (10) = LSHEAD
    LOGICS (11) = LUSRFM
    LOGICS (12) = LATSHRB
    LOGICS (13) = LVWEST
    LOGICS (14) = LPRV89
    LOGICS (15) = CFIM_ON
    if (CFIM_ON) call CFIM_DEBUG_FILE
    call LFWRIT (WK3, IPNT, ILIMIT, LOGICS,   MXL, 2)

    call LFWRIT (WK3, IPNT, ILIMIT, HARD, NSNAGZ,     2)
    call LFWRIT (WK3, IPNT, ILIMIT, HARDSALV, NSNAGZ, 2)
    call LFWRIT (WK3, IPNT, ILIMIT, LFROUT, 3,        2)
    call LFWRIT (WK3, IPNT, ILIMIT, LSW, CFG_MAXSP,       2)

    REALS (  1) = BURNCR
    REALS (  2) = CBD
    REALS (  3) = CRBURN
    REALS (  4) = CWDCUT
    REALS (  5) = DEPTH
    REALS (  6) = DPMOD
    REALS (  7) = EXPOSR
    REALS (  8) = FLAMEHT
    REALS (  9) = FLPART
    REALS ( 10) = FMSLOP
    REALS ( 11) = FWIND
    REALS ( 12) = HTR1
    REALS ( 13) = HTR2
    REALS ( 14) = HTXSFT
    REALS ( 15) = LARGE
    REALS ( 16) = LIMBRK
    REALS ( 17) = MINSOL
    REALS ( 18) = NZERO
    REALS ( 19) = OLARGE
    REALS ( 20) = OSMALL
    REALS ( 21) = PBRNCR
    REALS ( 22) = PBSCOR
    REALS ( 23) = PBSIZE
    REALS ( 24) = PBSMAL
    REALS ( 25) = PBSOFT
    REALS ( 26) = PBTIME
    REALS ( 27) = PERCOV
    REALS ( 28) = PRSNAG
    REALS ( 29) = RFINAL
    REALS ( 30) = SCCF
    REALS ( 31) = SCH
    REALS ( 32) = SLCHNG
    REALS ( 33) = SLCRIT
    REALS ( 34) = SMALL
    REALS ( 35) = TCLOAD
    REALS ( 36) = TONRMC
    REALS ( 37) = TONRMH
    REALS ( 38) = TONRMS
    REALS ( 39) = TOTACR
    REALS ( 40) = CCCHNG
    REALS ( 41) = CCCRIT
    REALS ( 42) = PRV8
    REALS ( 43) = PRV9
    REALS ( 44) = CANMHT
    REALS ( 45) = CBHCUT
    !------- Carbon reporting REAL variables --------
    REALS ( 46) = CRDCAY
    REALS ( 47) = BIOLIVE
    REALS ( 48) = BIOSNAG
    REALS ( 49) = BIODDW
    REALS ( 50) = BIOFLR
    REALS ( 51) = BIOSHRB
    REALS ( 52) = BIOROOT
    !-------new FFE REAL variables --------
    REALS ( 53) = ULHV
    REALS ( 54) = FOLMC
    !-------new CFIM variables --------
    REALS ( 55) = CFIM_BD
    REALS ( 56) = CFIM_DC

    call BFWRIT (WK3, IPNT, ILIMIT, REALS, MXR, 2)

    call BFWRIT (WK3, IPNT, ILIMIT, ALLDWN,       CFG_MAXSP  , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CANCLS,        4     , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CATCHUP,      NFLPTS , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CORFAC,        4     , 2)
    do I = 0,5
       call BFWRIT (WK3, IPNT, ILIMIT, CROWNW(1,I), ITRN , 2)
       call BFWRIT (WK3, IPNT, ILIMIT, OLDCRW(1,I), CFG_MAXTRE, 2)
    end do
    call BFWRIT (WK3, IPNT, ILIMIT, CURKIL, ITRN         , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CWD, 3*MXFLCL*2*5    , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CWD2B,   4*6*TFMAX   , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CWD2B2,  4*6*TFMAX   , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CWDNEW,    2*MXFLCL  , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DBHS,    NSNAGZ      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DBHSSALV, NSNAGZ     , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DECAYX,  CFG_MAXSP       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DEND ,   NSNAGZ      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DENIH,   NSNAGZ      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DENIS,   NSNAGZ      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DKR,   MXFLCL*4      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DKRDEF, 4            , 2)
    call BFWRSP (WK3,IPNT,ILIMIT,DSPDBH,19,2)
    call BFWRIT (WK3, IPNT, ILIMIT, FALLX, CFG_MAXSP         , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FIRACR, 2            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FLIVE, 2             , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMACRE, 14           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMDEP, MXDFMD        , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMLOAD, MXDFMD*2*7   , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMTBA, CFG_MAXSP         , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMY1,  NFLPTS        , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMY2,  NFLPTS        , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FUAREA, 5*4          , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FWG, 2*7             , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FWT, MXFMOD          , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FWTUSR, 4            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTDEAD, NSNAGZ       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTDEADSALV, NSNAGZ   , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTIH,   NSNAGZ       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTIHSALV, NSNAGZ     , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTIS,   NSNAGZ       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTISSALV, NSNAGZ     , 2)
    call BFWRSP (WK3,IPNT,ILIMIT,HTX,4,2)
    call BFWRIT (WK3, IPNT, ILIMIT, LEAFLF, CFG_MAXSP        , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, LOWDBH, 7            , 2)
    call BFWRSP (WK3,IPNT,ILIMIT,MAXHT,19,2)
    call BFWRIT (WK3, IPNT, ILIMIT, MEXT, 3              , 2)
    call BFWRSP (WK3,IPNT,ILIMIT,MINHT,19,2)
    call BFWRIT (WK3, IPNT, ILIMIT, MOIS, 2*5            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, MOISEX, MXDFMD       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, OFFSET, NFLPTS       , 2)
    ! Trees established later start with the old crown left in their record
    ! (bug 127), so all records are kept.
    call BFWRIT (WK3, IPNT, ILIMIT, OLDCRL, CFG_MAXTRE   , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, OLDHT,  CFG_MAXTRE   , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PBFRIH, NSNAGZ       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PBFRIS, NSNAGZ       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PFLACR, 4*3          , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PFLAM, 4             , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTEMP, 2            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTFSR, 4            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTKIL, 4            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTPAB, 2            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTRINT, 2           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTVOL, 2            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PRDUFF, MXFLCL*4     , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PRESVL, 2*8          , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PREWND, 2            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PRPILE, MXFLCL       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PSOFT, CFG_MAXSP         , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SALVSPA, NSNAGZ*2    , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SCBE, 3              , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SFRATE, 3            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SIRXI,  3            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SMOKE,  2            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SNGNEW, NSNAGZ       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SNPRCL, 6            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SPHIS, 3             , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SRHOBQ, 3            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SSIGMA, 3            , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SXIR, 3              , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, TCWD,  6             , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, TCWD2, 6             , 2)
    call BFWRSP (WK3,IPNT,ILIMIT,TFALL,6,2)
    call BFWRIT (WK3, IPNT, ILIMIT, TODUFF,  MXFLCL*4    , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, V2T,     CFG_MAXSP       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, BURNED,  3*MXFLCL    , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, BURNLV,  2           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FIRKIL,  CFG_MAXTRE      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FMPROB,  CFG_MAXTRE      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, OLDICTWT,2           , 2)
    !------- Carbon reporting REAL variables --------
    call BFWRIT (WK3, IPNT, ILIMIT, CDBRK,   2           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, BIOCON,  2           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, BIOREM,  2           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, FATE,    2*2*MAXCYC  , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CARBVAL, 17          , 2)
    !------- new FFE REAL variables --------
    call BFWRIT (WK3, IPNT, ILIMIT, USAV,    3           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, UBD,     2           , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CWDVOL, 3*10*2*5     , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CWDCOV, 3*10*2*5     , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PREMST,  CFG_MAXTRE      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PREMCR,  CFG_MAXTRE      , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, DBHC,  CFG_MAXTRE        , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTC,  CFG_MAXTRE         , 2)
    call BFWRTR (WK3, IPNT, ILIMIT, CROWNWC,  CFG_MAXTRE*6, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SETDECAY, MXFLCL*4   , 2)
    !------- new CFIM variables --------
    call BFWRIT (WK3, IPNT, ILIMIT, CFIM_INPUT, 26       , 2)
    call BFWRIT (WK3, IPNT, ILIMIT, POTCONS, 3*3         , 2)

    return
  end subroutine FMPPPUT

end module FMPPPUT_MOD
