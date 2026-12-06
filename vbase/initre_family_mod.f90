!====================================!
!   Keyword and stand initialization   !
!====================================!
! MRG03 provenance, last reconciled upstream c2105365.
! INITRE_VBASE vbase/initre.f AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS
! INITRE_BC canada/bc/initre.f BC
! INITRE_ON metric/vbase/initre.f ON | metric/vbase/initre_on_mod.f90
module INITRE_FAMILY_MOD
  implicit none
  private
  public :: INITRE_FAMILY

  integer, parameter :: SCHEMA_US = 1, SCHEMA_BC = 2, SCHEMA_ON = 3

contains

  subroutine INITRE_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    implicit none

    select case(CFG_VARIANTCD)
    case('BC')
       call READ_STAND_KEYWORDS(SCHEMA_BC)
    case('ON')
       call READ_STAND_KEYWORDS(SCHEMA_ON)
    case default
       call READ_STAND_KEYWORDS(SCHEMA_US)
    end select
  end subroutine INITRE_FAMILY

  subroutine READ_STAND_KEYWORDS(SCHEMA)
    use EVTACT_MOD, only: EVTHEN, EVALSO, EVEND
    use EXBM_MOD, only: BMIN
    use CMDLINE_MOD, only: fvsGetRtnCode, fvsSetRtnCode
    use DBSCASE_MOD, only: DBSCASE
    use DBSINIT_MOD, only: DBSINIT
    use DBSIN_MOD, only: DBSIN
    use INTREE_MOD, only: INTREE
    use KEYDMP_MOD, only: KEYDMP
    use KEYOPN_MOD, only: KEYOPN
    use KEYRDR_MOD, only: KEYRDR
    use EVIF_MOD, only: EVIF
    use EVUSRV_MOD, only: EVUSRV
    use FNDKEY_MOD, only: FNDKEY
    use UPCASE_MOD, only: UPCASE
    use VARCFG_MOD, only: CFG_MAXPLT, CFG_MAXTRE, CFG_MAXSP
    use INITDESIGN_MOD, only: INITDESIGN
    use INITREKEYS_MOD, only: &
         &INKTIMEINT, INKNUMCYCLE, INKTREELIST, INKDEBUG, INKADDFILE, INKTHINAUTO, INKNOCALIB, INKNOHTDREG, &
         &INKCHEAPO, INKCOMPRESS, INKCALBSTAT, INKDELOTAB, INKCUTLIST, INKRESETAGE, INKMANAGED, INKFVSSTAND, &
         &INKPOINTREF, INKECHO, INKCYCLEAT, INKATRTLIST, INKORGANON
    use INITREVOL_MOD, only: INVVOLEQNUM, INVMCFDLN, INVBFFDLN, INVMCDEFECT, INVBFDEFECT
    use RANN_MOD, only: RANSED
    use DUNN_MOD, only: DUNN
    use FORKOD_MOD, only: FORKOD
    use GRINIT_MOD, only: GRINIT
    use HABTYP_MOD, only: HABTYP
    use SITSET_MOD, only: SITSET
    use NVB_REGION_CHECK_MOD, only: NVB_REGION_CHECK
    use FMIN_MOD, only: FMIN
    use FMINIT_MOD, only: FMINIT
    use EXCLIM_MOD, only: CLINIT, CLIN
    use EXCOV_MOD, only: CVINIT, CVIN
    use EXECON_MOD, only: ECINIT, ECIN
    use EXFERT_MOD, only: FFIN
    use EXRD_MOD, only: RDINIT, RDATV, RDESIN, RDIN
    use EXMIST_MOD, only: MISIN0, MISINT, MISIN
    use ESINIT_MOD, only: ESINIT, ESEZCR
    use ESPLT2_MOD, only: ESPLT2
    use ESIN_MOD, only: ESIN, ESNOAU
    use EXMPB_MOD, only: MPBINT, MPBIN
    use EXDFB_MOD, only: DFBINT, DFBIN
    use EXDFTM_MOD, only: TMINIT, DFTMIN
    use EXBUDL_MOD, only: BWEINT, BWEIN
    use EXBRUS_MOD, only: BRINIT, BRIN
    use ERRGRO_MOD, only: ERRGRO
    use DBINIT_MOD, only: DBINIT
    use GETSED_MOD, only: GETSED
    use OPINIT_MOD, only: OPINIT
    use LBDSET_MOD, only: LBDSET
    use OPNEWC_MOD, only: OPNEWC
    use OPNEW_MOD, only: OPNEW
    use LBSPLR_MOD, only: LBSPLR
    use LBAGLR_MOD, only: LBAGLR
    use DAMPRO_MOD, only: DAMPRO
    use SETCUBICDFLTS_MOD, only: SETCUBICDFLTS
    use TRNSLO_MOD, only: TRNSLO
    use TRNASP_MOD, only: TRNASP
    use SPDECD_MOD, only: SPDECD
    use FORTYP_MOD, only: FORTYP
    use PTGDECD_MOD, only: PTGDECD
    use SVINIT_MOD, only: SVINIT
    use SVKEY_MOD, only: SVKEY
    use ISSTAG_MOD, only: ISSTAG
    use TRESOR_MOD, only: TRESOR
    use KSSTAG_MOD, only: KSSTAG
    use SCREEN_MOD, only: JOSCRN, LSCRN
    use OUTCOM_MOD, only: ITITLE
    use CWDCOM_MOD, only: LSPCWE, CWDL0, CWDL1, CWDL2, CWDL3, CWDS0, CWDS1, CWDS2, CWDS3, CWTDBH
    use COEFFS_MOD, only: BJPHI, BJTHET, BFDEFT, CFDEFT, CFLA0, CFLA1, COR2
    use HTCAL_MOD, only: LHCOR2, IHTG, FINTH, HCOR2, IFINTH
    use VOLSTD_MOD, only: &
         &LSTATS, ALPHA, BFMIND, BFSTMP, BFTOPD, IBTRAN, ICTRAN, BFVEQL, &
         &BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
    use VARCOM_MOD, only: &
         &PCOM, LBAMAX, LFLAGV, MFLMSB, ISTAGF, MAXSDI, CEPMSB, DHIMSB, &
         &DLOMSB, EFFMSB, QMDMSB, SLPMSB
    use ARRAYS_MOD, only: DEFECT, WK6
    use KEYCOM_MOD, only: TABLE, ISIZE
    use PLOT_MOD, only: &
         &MGMID, ECOREG, CPVREF, NPLT, DBCN, FIAJSP, JSP, NSP, &
         &IAGE, IASPEC, ICNTY, IFORTP, IMODTY, IPTINV, ISISP, ISLOP, &
         &ISTATE, ITYPE, KODFOR, KODTYP, NONSTK, NSITET, ISTDORG, IPVEC, &
         &ASPECT, BAF, BRK, ELEV, FINT, FPA, GROSPC, PI, &
         &PMSDIL, PMSDIU, SAMWT, SLOPE, STNDSI, TFPA, TLAT, TLONG, &
         &SDIDEF, SITEAR, SITETR, IFINT
    use CONTRL_MOD, only: &
         &CFCTYPE, VARACD, CALCSDI, TREFMT, NAMGRP, PTGNAME, LBVOLS, LCVOLS, &
         &LDCOR2, LFLAG, LMORT, LRCOR2, LSITE, LSUMRY, LZEIDE, MORDAT, &
         &NOTRIP, LFIANVB, ICFLAG, ICL1, ICL4, ICL5, ICYC, IDG, &
         &IREAD, IREC1, IRECNT, ISTDAT, ITHNPA, ITHNPN, ITRN, JOSTND, &
         &JOSUM, LSTKNT, NPTGRP, NSPGRP, NSTKNT, IPTGRP, ISPGRP, IY, &
         &METHB, METHC, BAMAX, CCCOEF, DBHSTAGE, DBHZEIDE, DGSD, EFF, &
         &FINTM, DBHMIN, FRMCLS, RCOR2, SIZCAP, STMP, TOPD, SCFMIND, &
         &SCFTOPD, SCFSTMP
    use METRIC_MOD, only: &
         &CMTOIN, CMTOFT, MTOFT, INTOCM, FTTOCM, FTTOM, HATOACR, ACRTOHA, &
         &KGTOLB, M2PHATOFT2PACR, M3PHATOFT3PACR, FT2PACRTOM2PHA, FT3PACRTOM3PHA
    use BCPLOT_MOD, only: BEC
    use EXBGC_MOD, only: BGCINT, BGCIN
    implicit none
    include 'PRGPRM.f90'

    integer, intent(in) :: SCHEMA
    integer :: IKEXIT, IDUM1, IDUM2, IDUM3, IHAB, NEWYR, ISPEC, IFOREST
    integer :: INTDIST, IFORST, IFSP, IREGN, IRDUM, INUM, IDFLG, IDTYPE
    integer :: IXF, IXTMP, JJTAB, IACT, IRC, IDBCYC, NP, K
    integer :: I1, IGSP, IG, IULIM, IGRP, ISETQFA, ISPC, ILEN
    integer :: IS, IDT, JRECNT, ISDSP, IGNDEF, IPSI, KODE, IPRMPT
    integer :: NUMBER, IPTKNT, I, IISP, J, I2, ERRFLAG, IRTNCD
    integer :: POINTNO, IFLAG, IFIACODE, MRCHLMTS, ITB, ITC, ITOPD8
    real :: CAPHT, CAPFLG, CAPPRP, CAPDBH, DUM1, XTMP, X, XXG
    real :: TC, SDHI, SDLO, ARRAY(12), PRMS(10), TB, XBAF
    logical :: LTRERD, LFIRST, LNOTBK(12), LNOTRE, DEBUG, LOPEVN, LKECHO, RRGO
    logical :: RRT
    character(len=250) :: RECORD
    character(len=10) :: KARD(12), PVRDUM
    character(len=2) :: FORST, FORDUM, DIST, PROD
    character(len=3) :: ONOFF
    character(len=4) :: IEND
    character(len=8) :: KEYWRD, IAGERF, IPLTRF, TPCOM
    character(len=11) :: CTARGET
    character(len=20) :: KARD12

    ! Select the stand keyword conventions once for the current run.
    data IEND/'END '/

    !  KEYWRD= THE KEYWORD OF INTEREST
    !  NUMBER= OPTION NUMBER AS DETERMINED BY ORDER IN 'TABLE' VECTOR.
    !  ISIZE = THE TABLE SIZE
    !  IPTKNT= LSTKNT-1, THE NUMBER OR POINTS COUNTED BY **INTREE**
    !    ICL1= TEMPORARY STORAGE FOR REFERENCE NUMBER FOR PRIMARY
    !          KEYWORD FILE WHEN REFERENCE NUMBER FOR SECONDARY KEYWORD
    !          FILE IS INPUT ON ADDFILE RECORD.
    !  NONSTK= NUMBER OF NON-STOCKABLE POINTS
    !  LFIRST= TRUE IF NO KEYWORDS HAVE BEEN READ FOR THIS STAND
    !  LTRERD= TRUE IF TREEFMT CARD WAS READ.
    !  LECON = TRUE IF OUTPUTS FOR CHEAPO ANALYSIS ARE DESIRED
    !  LKECHO= TRUE IF KEYWORDS AND PARAMETER VALUES ARE ECHOED
    !          TO THE MAIN OUTPUT FILE. BY DEFAULT = .TRUE.
    !          CONTROLED WITH ECHOK AND NOECHO KEYWORDS.
    !  JOSUME= LOGICAL UNIT NUMBER FOR CHEAPO ANALYSIS OUTPUT
    !  LNOTBK= TRUE IF CORRESPONDING KEYWORD CARD NUMERIC FIELD IS
    !          NON-BLANK.
    !  ARRAY = HOLDS VALUES READ FROM KEYWORD CARD NUMERIC FIELDS.
    !  RECORD= HOLDS AN EIGHTY COLUMN RECORD.
    !  LNOTRE= TRUE IF NOTREES OPTION SPECIFIED.
    !    SDLO= LOWER DIAMETER LIMIT SCREEN FOR INPUT TREE RECORDS (ge)
    !    SDHI= UPPER DIAMETER LIMIT SCREEN FOR INPUT TREE RECORDS (lt)
    !   ISDSP= SPECIES SCREEN FOR INPUT RECORDS

    !     **********          EXECUTION BEGINS          **********

    LKECHO = .true.
    JRECNT = 0
    DEBUG = .false.
    SDLO = 0.0
    select case(SCHEMA)
    case(SCHEMA_US)
       SDHI = 999.0
    case(SCHEMA_BC,SCHEMA_ON)
       SDHI = 999.0*CMtoIN
    end select
    ISDSP = 0
    IGNDEF = 0

    !  READ KEYWORDS

    LFIRST = .true.
    IPSI = 0
    10 continue
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    call KEYRDR (IREAD,JOSTND,DEBUG,KEYWRD,LNOTBK,&
         &ARRAY,IRECNT,KODE,KARD,LFLAG,LKECHO)

    !  RETURN KODES 0=NO ERROR,1=COLUMN 1 BLANK OR ANOTHER ERROR,2=EOF
    !               LESS THAN ZERO...USE OF PARMS STATEMENT IS PRESENT.

    if (KODE.lt.0) then
       IPRMPT = -KODE
    else
       IPRMPT = 0
    end if
    if (KODE.eq.3) then
       call fvsSetRtnCode (2)
       return
    end if
    if (KODE.le.0) go to 30
    if (KODE.ne.2) goto 20
    !     NO STOP KEYWORD, BUT EOF WAS REACHED.
    if (ICL1.eq.0) then
       call ERRGRO(.false.,2)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    IREAD = ICL1
    ICL1 = 0
    goto 10
    20 continue
    call ERRGRO (.true.,6)
    goto 10
    30 continue
    call FNDKEY (NUMBER,KEYWRD,TABLE,ISIZE,KODE,DEBUG,JOSTND)

    !  RETURN KODES 0=NO ERROR,1=KEYWORD NOT FOUND

    if (KODE .eq.1) then
       call ERRGRO (.true.,1)
       goto 10
    end if

    !  IF VARIABLES ARE INITIALIZED FOR THE CURRENT STAND, THEN:
    !  BRANCH TO OPTION PROCESSING

    if (.not.LFIRST) go to 90
    LFIRST = .false.

    !  ELSE: INITIALIZE VARIABLES AND, IF LFLAG IS TRUE,
    !  WRITE A HEADER.

    LNOTRE = .false.
    call GRINIT
    call OPINIT
    call RANSED(.false.,WK6(1))
    call ESINIT
    call MPBINT
    call DFBINT
    call TMINIT
    call BWEINT
    call CVINIT
    call RDINIT
    call MISIN0
    call MISINT
    call BRINIT
    call ISSTAG
    call FMINIT
    call SVINIT
    if (SCHEMA_ON == SCHEMA) then
       call BGCINT
    end if
    call ECINIT
    call DBSINIT
    call CLINIT

    !     CALL TO ROOT DISEASE MODEL SUBROUTINE TO CHANGE DEFAULT
    !     VALUE OF MINREP WHEN ROOT DISEASE ACTIVE

    call RDATV (RRGO,RRT)
    if (RRGO) call RDESIN

    !  INITIALIZE INTERNAL VARIABLES

    ITITLE = ' '
    LTRERD = .false.
    go to 90

    !  SPECIAL END-OF-FILE TARGET

    80 continue
    call ERRGRO(.false.,2)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    90 continue
    select case(SCHEMA)
    case(SCHEMA_US)

       !  PROCESS OPTIONS

       go to(  100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 1900, 2000,&
            &2100, 2200, 2300, 2400, 2500, 2600, 2700, 2800, 2900, 3000,&
            &3100, 3200, 3300, 3400, 3500, 3600, 3700, 3800, 3900, 4000,&
            &4010, 4020, 4030, 4040, 4050, 4060, 4070, 4080, 4100, 4200,&
            &4300, 4400, 4500, 4600, 4700, 4800, 4900, 5000, 5100, 5200,&
            &5300, 5400, 5500, 5600, 5700, 5800, 5900, 6000, 6100, 6200,&
            &6300, 6400, 6500, 6600, 6700, 6800, 6900, 7000, 7100, 7200,&
            &7300, 7400, 7500, 7600, 7700, 7800, 7900, 8000, 8100, 8200,&
            &8300, 8400, 8500, 8600, 8700, 8800, 8900, 9000, 9100, 9200,&
            &9300, 9400, 9500, 9600, 9700, 9800, 9900, 9950, 9975, 9985,&
            &9995,10000,10100,10200,10300,10400,10500,10600,10900,11000,&
            &11100,11200,11300,11400,11500,11600,11700,11800,11900,12000,&
            &12100,12200,12300,12400,12500,12600,12700,12800,12900,13000,&
            &13100,13200,13300,13400,13500,13600,13700,13800,13900,14000,&
            &14100,14200,14300,14400,14500,14600,14700)&
            &, NUMBER
    case(SCHEMA_BC)

       !  PROCESS OPTIONS

       go to(100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 1900, 2000,&
            &2100, 2200, 2300, 2400, 2500, 2600, 2700, 2800, 2900, 3000,&
            &3100, 3200, 3300, 3400, 3500, 3600, 3700, 3800, 3900, 4000,&
            &4010, 4020, 4030, 4040, 4050, 4060, 4070, 4080, 4100, 4200,&
            &4300, 4400, 4500, 4600, 4700, 4800, 4900, 5000, 5100, 5200,&
            &5300, 5400, 5500, 5600, 5700, 5800, 5900, 6000, 6100, 6200,&
            &6300, 6400, 6500, 6600, 6700, 6800, 6900, 7000, 7100, 7200,&
            &7300, 7400, 7500, 7600, 7700, 7800, 7900, 8000, 8100, 8200,&
            &8300, 8400, 8500, 8600, 8700, 8800, 8900, 9000, 9100, 9200,&
            &9300, 9400, 9500, 9600, 9700, 9800, 9900, 9950, 9975, 9985,&
            &9995,10000,10100,10200,10300,10400,10500,10600,10900,11000,&
            &11100,11200,11300,11400,11500,11600,11700,11800,11900,12000,&
            &12100,12200,12300,12400,12500,12600,12700,12800,12900,13000,&
            &13100,13200,13300,13400,13500,13600,13700,13800,13900,14000,&
            &14100,14200,14300,14400,14500,14600)&
            &, NUMBER
    case(SCHEMA_ON)

       !  PROCESS OPTIONS

       go to(100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 1900, 2000,&
            &2100, 2200, 2300, 2400, 2500, 2600, 2700, 2800, 2900, 3000,&
            &3100, 3200, 3300, 3400, 3500, 3600, 3700, 3800, 3900, 4000,&
            &4010, 4020, 4030, 4040, 4050, 4060, 4070, 4080, 4100, 4200,&
            &4300, 4400, 4500, 4600, 4700, 4800, 4900, 5000, 5100, 5200,&
            &5300, 5400, 5500, 5600, 5700, 5800, 5900, 6000, 6100, 6200,&
            &6300, 6400, 6500, 6600, 6700, 6800, 6900, 7000, 7100, 7200,&
            &7300, 7400, 7500, 7600, 7700, 7800, 7900, 8000, 8100, 8200,&
            &8300, 8400, 8500, 8600, 8700, 8800, 8900, 9000, 9100, 9200,&
            &9300, 9400, 9500, 9600, 9700, 9800, 9900, 9950, 9975, 9985,&
            &9995,10000,10100,10200,10300,10400,10500,10600,10900,11000,&
            &11100,11200,11300,11400,11500,11600,11700,11800,11900,12000,&
            &12100,12200,12300,12400,12500,12600,12700,12800,12900,13000,&
            &13100,13200,13300,13400,13500,13600,13700,13800,13900,14000,&
            &14100,14200,14300,14400,14500)&
            &, NUMBER
    end select

    !  ==========  OPTION NUMBER 1: PROCESS  ============================PROCESS

    100 continue
    if (.not.LKECHO) then
       if (IRECNT.gt.JRECNT) then
          JRECNT = IRECNT-JRECNT-1
       else
          JRECNT = IRECNT
       end if
    end if
    if (.not.LKECHO)write(JOSTND,95)JRECNT
    write(JOSTND,105) KEYWRD

    !  MAKE SURE THAT NO EVENTS WERE LEFT OPEN

    IPRMPT = -1
    call EVEND (DEBUG,JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,&
         &LKECHO)

    !  IF TREES ARE NOT EXPECTED, AND IF NO TREE RECORDS WERE READ,
    !  THEN SET THE POINT COUNTS EQUAL TO 0.

    if (.not.MORDAT .and. LNOTRE) then
       LSTKNT = 1
       NSTKNT = 0
       MORDAT = .true.
    end if

    !  ENSURE INTREE WAS CALLED AT LEAST ONCE

    if (.not.MORDAT) then
       call INTREE (RECORD,0,ISDSP,SDLO,SDHI,LKECHO)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
       MORDAT = .true.
    end if

    !  ENSURE THAT GT 1 PROJECTABLE TREE RECORD HAS BEEN READ.

    if (IREC1.lt.1.and..not.LNOTRE) then

       !        TOO FEW PROJECTABLE TREES; THEN: WRITE WARNING MSG,
       !        SET LNOTRE ON, CONTINUE PROCESSING.

       call ERRGRO (.true.,8)
       write(JOSTND,106)
       LNOTRE = .true.
       call ESEZCR(JOSTND,LKECHO)
       IREC1 = 0
       ITRN = 0
       LSTKNT = 1
       NSTKNT = 0
    end if

    !  PROCESS DAMAGE CODES STORED AT READING OF INPUT TREE DATA.

    call DAMPRO

    !     CALL TRESOR TO MATCH TREE ID NUMBERS WITH TREE INDEX NUMBERS
    !     ASSIGNED IN INTREE. THIS IS NEEDED TO INSURE THAT TREE DATA
    !     NEEDED BY ANY EXTENSIONS THAT MAY BE ACTIVE ARE MAPPED TO THE
    !     APPROPRIATE TREE RECORDS.

    call TRESOR

    !     IF DATA CONFLICTS ARE PRESENT CONCERNING PLOT COUNTS
    !     ASSUME THAT THE DESIGN CARD IS CORRECT AND WRITE A WARNING

    !  ADDITIONAL TESTING AND VALIDATION OF PLOT COUNTS SPECIFIED ON DESIGN
    !  KEYWORD OR NUM_PLOTS OF INPUT DATABASE STANDINIT TABLE TO ENSURE THAT
    !  TREE RECORD PLOT ID CAN BE USED IN PROCESSES UTILITZING PLOT LEVEL
    !  VARIABLES, SUCH AS DENSITIES, CAN BE USED AND TPA EXPANSIONS ARE CORRECT:
    !    1 - IF NUM_PLOTS IS 1 ALL TREE RECORD PLOT IDS WILL BE SET TO 1.
    !        (THIS IS HANDLED IN SUBROUTINE INTREE.F)
    !    2 - IF NUM_PLOTS IS >1 AND COUNTED TREE RECORD PLOT IDS IS LESS THAN
    !        THAT VALUE, PRESENCE OF NONSTOCKED PLOTS IS ASSUMED.
    !        (THIS IS A DEFAULT BEHAVIOR)
    !    3   IF NUM_PLOTS IS >1 AND COUNTED TREE RECORD PLOT IDS IS GREATER THAN
    !        THAT VALUE, THE RUN WILL BE TERMINATED BECAUSE ACCURATE TPA VALUES
    !        CAN NOT BE CALCULATED.

    IPTKNT = LSTKNT - 1
    if ( IPTINV .eq. -9999 ) IPTINV = IPTKNT
    if ( NONSTK .eq. -9999 ) NONSTK = NSTKNT
    if (IPTINV.le.0) IPTINV = 1
    if (IPTINV.gt.CFG_MAXPLT) IPTINV = IPTKNT
    if (SCHEMA_US == SCHEMA) then

       !     MORE THAN 1 PLOT SPECIFIED, BUT ADDITIONAL PLOTS FOUND IN TREEDATA
       if (IPTINV.gt.1.and. IPTINV.lt.IPTKNT)&
            &call ERRGRO (.false.,38)
    end if

    if ((IPTINV.ne.IPTKNT.or.NONSTK.ne.NSTKNT).and..not.LNOTRE)&
         &call ERRGRO (.true.,9)

    PI = FLOAT ( IPTINV )
    if (SAMWT .lt.0.) SAMWT = FLOAT(IPTINV)
    if (SCHEMA_US == SCHEMA) then

       !     SAMPLING WEIGHT AND STAND LABEL SET (GROUPS) FOR STAND HAS BEEN
       !     SET. FVS_CASES OUTPUT DATABASE RECORD WILL BE UPDATED IF IT EXISTS.

       call DBSCASE(2)
    end if

    !  SET UP A STAND DENSITY AMPLIFIER. GROSPC IS USED TO ADJUST STAND
    !  DENSITY ESTIMATES BY REMOVING THE AREA ASSOCIATED WITH NON-STOCKABLE
    !  PLOTS FROM THE STAND AREA ESTIMATES.  FOR FIXED AREA PLOTS, THE NON-
    !  STOCKABLE AREA SHOULD BE REMOVED FROM THE STAND AREA ESTIMATE PRIOR
    !  TO INPUT.  IF GROSPC IS LT 0, COMPUTE IT HERE...ELSE ITS READ IN.

    if (GROSPC.lt.0.0) then
       GROSPC = (PI-FLOAT(NONSTK))/PI
       if (GROSPC.gt.1.0) GROSPC = 1.0
       if ((PI-FLOAT(NONSTK)).le.0.) then
          GROSPC = 1.
          call ERRGRO (.true.,35)
       end if
    end if

    !     WRITE THE END DELIMITER TO THE INPUT OPTIONS TABLE

    write(JOSTND,120)

    !     WRITE THE STATUS OF THE DEFAULT OPTIONS.

    write(JOSTND,130)
    select case(SCHEMA)
    case(SCHEMA_US)
       if (.not.LTRERD)write(JOSTND,133) TREFMT(1:80),&
            &TREFMT(81:160)
       write(JOSTND,2010) 'DESIGN',BAF,FPA,BRK,IPTINV,NONSTK,&
            &SAMWT,GROSPC
       if (GROSPC.ne.1.0)write(JOSTND,134) GROSPC
    case(SCHEMA_BC)
       if (.not.LTRERD)write(JOSTND,133) TREFMT(1:80),&
            &TREFMT(81:160)
       if (BAF .lt.0.0) then
          XBAF = BAF / ACRtoHA
       else
          XBAF = BAF * FT2pACRtoM2pHA
       end if
       write(JOSTND,2010) 'DESIGN',XBAF,FPA/ACRtoHA,&
            &BRK*INtoCM,IPTINV,NONSTK,SAMWT,GROSPC
       if (GROSPC.ne.1.0)write(JOSTND,60001) GROSPC
    case(SCHEMA_ON)
       if (.not.LTRERD)write(JOSTND,60000) TREFMT(1:80),&
            &TREFMT(81:160)
       if (BAF .lt.0.0) then
          XBAF = BAF / ACRtoHA
       else
          XBAF = BAF * FT2pACRtoM2pHA
       end if
       write(JOSTND,2010) 'DESIGN',XBAF,FPA/ACRtoHA,&
            &BRK*INtoCM,IPTINV,NONSTK,SAMWT,GROSPC
       if (GROSPC.ne.1.0)write(JOSTND,60002) GROSPC
    end select

    !     ACTUALLY, WE DIVIDE THE STATISTICS BY THE INVERSE!...

    GROSPC = 1./GROSPC
    if (SCHEMA_BC == SCHEMA) then

       KODFOR = 0
    end if

    if (KODFOR .eq.0)call FORKOD
    if (KODTYP .eq.0) then
       ARRAY(2) = 0
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_ON)
          KARD(2) = '          '
          call HABTYP (KARD(2),ARRAY(2))
       case(SCHEMA_BC)
          KARD12 = '                    '
          if (VARACD .ne. 'BC')&
               &call HABTYP (KARD12,ARRAY(2))
       end select
    end if
    select case(SCHEMA)
    case(SCHEMA_US)

       select case (VARACD)

       case ('CR','UT','TT','WS')
          write (JOSTND,139) KODFOR,KARD(2),KODTYP,IAGE,&
               &ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF),ADJUSTL(ECOREG)

       case ('AK')
          write (JOSTND,131) KODFOR,KODTYP,IAGE,ASPECT,&
               &SLOPE,ELEV,ADJUSTL(CPVREF), ADJUSTL(ECOREG)

       case ('SN')
          write(JOSTND,135) KODFOR,PCOM,IAGE,ASPECT,SLOPE,ELEV,&
               &ADJUSTL(CPVREF),ADJUSTL(ECOREG)

       case default
          write (JOSTND,138) KODFOR,KODTYP,IAGE,ASPECT,SLOPE,ELEV,&
               &ADJUSTL(CPVREF),ADJUSTL(ECOREG)

       end select
    case(SCHEMA_BC)

       select case (VARACD)
       case('CR','UT','TT','WS')
          write (JOSTND,60003) KODFOR,KARD(2),KODTYP,IAGE,&
               &ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF)
       case('AK')
          write (JOSTND,60005) KODFOR,KODTYP,IAGE,ASPECT,&
               &SLOPE,ELEV,ADJUSTL(CPVREF)
       case ('SN')
          write(JOSTND,60007) KODFOR,PCOM,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF)

       case ('BC')
          write (JOSTND,132) BEC%PrettyName,IAGE,ASPECT,SLOPE,&
               &ELEV*100.*FTtoM, ADJUSTL(CPVREF)
       case default
          write (JOSTND,60009) KODFOR,KODTYP,IAGE,ASPECT,&
               &SLOPE,ELEV,ADJUSTL(CPVREF)

       end select
    case(SCHEMA_ON)

       select case (VARACD)

       case ('CR','UT','TT','WS')
          write (JOSTND,60004) KODFOR,KARD(2),KODTYP,IAGE,&
               &ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case ('AK')
          write (JOSTND,60006) KODFOR,KODTYP,IAGE,ASPECT,&
               &SLOPE,ELEV*10.*FTtoM,ADJUSTL(CPVREF)

       case ('SN')
          write (JOSTND,60008) KODFOR,PCOM,&
               &IAGE,ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case ('ON','BC')
          write (JOSTND,136) KODFOR,KODTYP,IAGE,ASPECT,&
               &SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case default
          write (JOSTND,60010) KODFOR,KODTYP,IAGE,ASPECT,&
               &SLOPE,ELEV*100.0*FTtoM,ADJUSTL(CPVREF)

       end select
    end select

    !     SAVE INPUT SLOPE AND ASPECT VALUES IN NON-DECODED VALUES.

    IASPEC = IFIX(ASPECT)
    ISLOP = IFIX(SLOPE)
    if (SCHEMA_US == SCHEMA) then

       !     TEST OUTPUT NEW LOCATION OF FIA MERCH SPEC SETTING
       if (LFIANVB) then
          select case (MRCHLMTS)
          case(0)
             do ISPC = 1,CFG_MAXSP
                read(FIAJSP(ISPC), '(I3)') IFIACODE
                ! Minimum merch for both softwood and hardwood
                if (IFIACODE.gt.0.or.&
                     &(VARACD.eq.'AK'.and.JSP(ISPC).eq.'LS')) then
                   if (DBHMIN(ISPC) .le.0.0) DBHMIN(ISPC) = 5
                   if (TOPD(ISPC) .le.0.0) TOPD(ISPC) = 4
                   if (STMP(ISPC) .le.0.0) STMP(ISPC) = 1
                   if (SCFSTMP(ISPC) .le.0.0) SCFSTMP(ISPC) = 1
                   if (IFIACODE.lt.300) then ! Softwood sawlog
                      if (SCFMIND(ISPC) .le.0.0) SCFMIND(ISPC) = 9
                      if (SCFTOPD(ISPC) .le.0.0) SCFTOPD(ISPC) = 7
                   else ! Hardwood sawlog
                      if (SCFMIND(ISPC) .le.0.0) SCFMIND(ISPC) = 11
                      if (SCFTOPD(ISPC) .le.0.0) SCFTOPD(ISPC) = 9
                   end if
                end if
             end do
          case(1)
             call SETCUBICDFLTS
          end select
       end if
    end if

    !   CALL SITSET TO SET CONTROLLING VALUES THAT HAVE NOT BEEN SET
    !   USING KEYWORDS.  THEN DUMP SITE INDEX ARRAY.

    call SITSET
    if (ISISP.gt.0.and. ISISP.le.CFG_MAXSP) then
       STNDSI = SITEAR(ISISP)
    else
       STNDSI = 0.
    end if

    !  WIPE OUT DEFECT PERCENTAGES READ ON INPUT DATA IF REQUESTED.

    if (IGNDEF .gt.0) then
       do I = 1,CFG_MAXTRE
          DEFECT(I) = 0
          209 continue
       end do
    end if

    !  WRITE SITE INDEX CROSS REFERENCE TABLE

    if (IPSI.gt.0.or. ISISP.gt.0) then
       select case(SCHEMA)
       case(SCHEMA_US)
          write(JOSTND,210) TABLE(94)
          write(JOSTND,211) (NSP(I,1)(1:2),real(NINT(SITEAR(I))),I = 1,CFG_MAXSP)
       case(SCHEMA_BC)
          write(JOSTND,60011) TABLE(94)
          write(JOSTND,60012) (NSP(I,1)(1:2),FTtoM*SITEAR(I),I = 1,CFG_MAXSP)
       case(SCHEMA_ON)
          write(JOSTND,210) TABLE(94)
          write(JOSTND,211) (NSP(I,1)(1:2),FTtoM*SITEAR(I),I = 1,CFG_MAXSP)
       end select
       if (ISISP.gt.0) then
          write(JOSTND,212) NSP(ISISP,1)(1:2),ISISP
       else
          write(JOSTND,213) ISISP
       end if
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_ON)
          if (VARACD.eq.'NI' .or. VARACD.eq.'KT') then
             write(JOSTND,214)
          end if
       case(SCHEMA_BC)
          if (VARACD.eq.'NI' .or. VARACD.eq.'KT'&
               &.or. VARACD.eq.'BC') then
             write(JOSTND,214)
          end if
       end select
       if (NSITET.gt.0) then
          select case(SCHEMA)
          case(SCHEMA_US,SCHEMA_ON)
             write(JOSTND,2141)
          case(SCHEMA_BC)
             write(JOSTND,60013)
          end select
          do I = 1,NSITET
             IAGERF = '        '
             IPLTRF = '        '
             if (SITETR(I,5).eq.1)IAGERF = '   TOTAL'
             if (SITETR(I,5).eq.2)IAGERF = '  BREAST'
             if (SITETR(I,6).eq.1)IPLTRF = '      ON'
             if (SITETR(I,6).eq.2)IPLTRF = '     OFF'
             IISP = INT(SITETR(I,1))
             select case(SCHEMA)
             case(SCHEMA_US)
                write(JOSTND,2142)IISP,NSP(IISP,1)(1:2),(SITETR(I,J),J = 2,4),&
                     &IAGERF,IPLTRF
             case(SCHEMA_BC,SCHEMA_ON)
                write(JOSTND,60014)IISP,NSP(IISP,1)(1:2),&
                     &SITETR(I,2) * INtoCM,&
                     &SITETR(I,3) * FTtoM,&
                     &SITETR(I,4),&
                     &IAGERF,IPLTRF
             end select
             2143 continue
          end do
       end if
    end if
    select case(SCHEMA)
    case(SCHEMA_US)

       !  WRITE INVENTORY POINT CROSS REFERENCE TABLE

       write(JOSTND,215)
    case(SCHEMA_BC,SCHEMA_ON)

       !  WRITE INVENTORY POINT CROSS REFERENCE TABLE

       write(JOSTND,60015)
    end select
    write(JOSTND,216) (I,IPVEC(I),I = 1,IPTINV)

    !     WRITE THE END DELIMITER TO THE DEFAULT OPTIONS TABLE

    call LBDSET (JOSTND,LKECHO)
    if (LKECHO)write(JOSTND,120)

    !  CALL TRNSLO TO TRANSFORM SLOPE CODE TO A RATIO.

    call TRNSLO

    !  CALL TRNASP TO TRANSFORM ASPECT TO RADIANS.

    call TRNASP
    !C----------
    !C  CALL SDICAL TO CALCULATE MAX SDI FOR STAND AND PLOTS
    !C     RECENT MORTALITY IS INCLUDED FOR THIS ONE.
    !C----------
    !      CALL SDICAL(1,SDIMAX)

    !     CALL ESTAB PLOT-SPECIFIC PROCESSING.

    call ESPLT2 (IPTKNT)
    return

    !  ==========  OPTION NUMBER 2: TIMEINT  ============================TIMEINT

    1200 continue
    call INKTIMEINT(I2,LNOTBK,ARRAY,I,KEYWRD,KARD,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 3: FIXCW     =============================FIXCW

    1300 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(4) = ARRAY(4) * CMtoIN
       ARRAY(5) = ARRAY(5) * CMtoIN
    end if
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,90,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
    else

       !        SPECIES CODE PROCESSING.

       call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (IS.eq.-999) goto 10
       if (.not.LNOTBK(3))ARRAY(3) = 1.
       if (.not.LNOTBK(4))ARRAY(4) = 0.
       select case(SCHEMA)
       case(SCHEMA_US)
          if (.not.LNOTBK(5))ARRAY(5) = 999.
       case(SCHEMA_BC,SCHEMA_ON)
          if (.not.LNOTBK(5))ARRAY(5) = 999.*CMtoIN
       end select
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,1330) KEYWRD,IDT,KARD(2)(1:ILEN),&
               &IS,ARRAY(3),ARRAY(4),ARRAY(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60016) KEYWRD,IDT,&
               &KARD(2)(1:ILEN),IS,ARRAY(3),ARRAY(4)*INtoCM,&
               &ARRAY(5)*INtoCM
       end select
       call OPNEW (KODE,IDT,90,4,ARRAY(2))
       if (KODE.gt.0) goto 10
    end if
    goto 10

    !  ==========  OPTION NUMBER 4: TREEDATA  ===========================TREEDATA

    1400 continue
    if ( LNOTBK(1) ) ISTDAT = IFIX (ARRAY(1))
    I = 0
    if (LNOTBK(2)) I = 1
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(3)) SDLO = ARRAY(3)
       if (LNOTBK(4)) SDHI = ARRAY(4)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LNOTBK(3)) SDLO = ARRAY(3)*CMtoIN
       if (LNOTBK(4)) SDHI = ARRAY(4)*CMtoIN
    end select

    !       SPECIES CODE PROCESSING.

    IS = 0
    if (LNOTBK(5)) then
       call SPDECD (5,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (IS.eq.-999) goto 10
       ISDSP = IS
    end if

    if (LKECHO)write(JOSTND,1410) KEYWRD,ISTDAT
    if (IS.ne.0) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       if (LKECHO .and. LNOTBK(5))write(JOSTND,1411) 'SPECIES= ',&
            &KARD(5)(1:ILEN),IS,'IS'
    else
       if (LKECHO .and. LNOTBK(5))write(JOSTND,1411) 'ALL',' SPECIES',&
            &IS,'ARE'
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if ((LNOTBK(3) .or. LNOTBK(4)).and.LKECHO)&
            &write(JOSTND,1405)SDLO,SDHI
    case(SCHEMA_BC)
       if ((LNOTBK(3) .or. LNOTBK(4)).and.LKECHO)&
            &write(JOSTND,60017) SDLO*INtoCM,SDHI*INtoCM
    case(SCHEMA_ON)
       if ((LNOTBK(3) .or. LNOTBK(4)).and.LKECHO)&
            &write(JOSTND,60018) SDLO*INtoCM,SDHI*INtoCM
    end select
    if ((I.eq.1).and.LKECHO)write(JOSTND,1420)
    call INTREE (RECORD,I,ISDSP,SDLO,SDHI,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    MORDAT = .true.
    go to 10

    !  ==========  OPTION NUMBER 5: TREEFMT  ============================TREEFMT

    1500 continue
    LTRERD = .true.
    if (LKECHO)write(JOSTND,9999) KEYWRD
    read (IREAD,1550,end = 80) TREFMT(1:80),TREFMT(81:160)
    IRECNT = IRECNT + 2
    if (LKECHO)write(JOSTND,1560) TREFMT (1:80), TREFMT (81:160)
    if (MORDAT) call ERRGRO (.true.,7)
    go to 10

    !  ==========  OPTION NUMBER 6: MPB  ================================MPB

    1600 continue
    if (LKECHO)write(JOSTND,1610) KEYWRD
    call MPBIN (KEYWRD,ARRAY,LNOTBK,LKECHO)
    go to 10

    !  ==========  OPTION NUMBER 7: DFTM  ===============================DFTM

    1700 continue
    if (LKECHO)write(JOSTND,1710) KEYWRD
    call DFTMIN(LKECHO)
    go to 10

    !  ==========  OPTION NUMBER 8: WSBW  ===============================WSBW

    1800 continue
    if (LKECHO)write(JOSTND,1810) KEYWRD

    !     IF BUDLITE MODEL IS BEING RUN, THE FOLLOWING CALL IS USED

    call BWEIN(LKECHO)
    go to 10

    !  ==========  OPTION NUMBER 9: CWEQN  ============================CWEQN

    1900 continue

    !     READ COEFFICIENTS FROM A SUPPLEMENTAL RECORD.

    read(IREAD,1905,end = 80) (WK6(I),I = 1,8)
    IRECNT = IRECNT+1

    !   SPECIES CODE PROCESSING.

    call SPDECD (1,ISPC,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (ISPC.eq.-999) go to 10
    select case(SCHEMA)
    case(SCHEMA_US)
       TC = ARRAY(2)
    case(SCHEMA_BC,SCHEMA_ON)
       TC = ARRAY(2)*CMtoIN
    end select

    !     IF (ISPC<0) CHANGE ALL SPECIES IN THE GROUP

    if (ISPC .lt.0) then
       IGRP = -ISPC
       IULIM = ISPGRP(IGRP,1)+1
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          LSPCWE(IGSP) = .true.
          CWTDBH(IGSP) = TC
          CWDS0(IGSP) = WK6(1)
          CWDS1(IGSP) = WK6(2)
          CWDS2(IGSP) = WK6(3)
          CWDS3(IGSP) = WK6(4)
          CWDL0(IGSP) = WK6(5)
          CWDL1(IGSP) = WK6(6)
          CWDL2(IGSP) = WK6(7)
          CWDL3(IGSP) = WK6(8)
          1906 continue
       end do
       ILEN = ISPGRP(-ISPC,92)
       if (LKECHO)write(JOSTND,1918) KEYWRD,KARD(1)(1:ILEN),ISPC

       !     IF (ISPC=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (ISPC .eq.0) then
       do I = 1,CFG_MAXSP
          LSPCWE(I) = .true.
          CWTDBH(I) = TC
          CWDS0(I) = WK6(1)
          CWDS1(I) = WK6(2)
          CWDS2(I) = WK6(3)
          CWDS3(I) = WK6(4)
          CWDL0(I) = WK6(5)
          CWDL1(I) = WK6(6)
          CWDL2(I) = WK6(7)
          CWDL3(I) = WK6(8)
          1907 continue
       end do
       if (LKECHO)write(JOSTND,1908) KEYWRD

       !     SPECIES CODE IS SPECIFIED (IS>0).

    else
       LSPCWE(ISPC) = .true.
       CWTDBH(ISPC) = TC
       CWDS0(ISPC) = WK6(1)
       CWDS1(ISPC) = WK6(2)
       CWDS2(ISPC) = WK6(3)
       CWDS3(ISPC) = WK6(4)
       CWDL0(ISPC) = WK6(5)
       CWDL1(ISPC) = WK6(6)
       CWDL2(ISPC) = WK6(7)
       CWDL3(ISPC) = WK6(8)
       ILEN = 3
       if (LKECHO)write(JOSTND,1918) KEYWRD,KARD(1)(1:ILEN),ISPC
    end if
    select case(SCHEMA)
    case(SCHEMA_US)

       if (LKECHO)write(JOSTND,1925) TC,(WK6(I),I = 1,8)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,60019) TC*INtoCM,(WK6(I),I = 1,8)
    end select
    go to 10

    !  ==========  OPTION NUMBER 10: DESIGN  ============================DESIGN

    2000 continue
    call INITDESIGN(ARRAY,LNOTBK,KEYWRD,LKECHO)
    go to 10

    !  ==========  OPTION NUMBER 11: NUMCYCLE  ==========================NUMCYCLE

    2100 continue
    call INKNUMCYCLE(ARRAY,KEYWRD,KARD,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 12: TFIXAREA  ==========================TFIXAREA

    2200 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(1) = ARRAY(1) * HAtoACR
    end if
    if ( LNOTBK(1) ) TFPA = ARRAY(1)
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,2210) KEYWRD,TFPA
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,2210) KEYWRD,TFPA*ACRtoHA
    end select
    go to 10

    !  ==========  OPTION NUMBER 13: GROWTH  ============================GROWTH

    2300 continue
    if (LNOTBK(1)) IDG = IFIX(ARRAY(1))
    select case(SCHEMA)
    case(SCHEMA_US)

       !      IF(LNOTBK(2).AND.ARRAY(2).GT.0.) IFINT = IFIX(ARRAY(2))
       !      FINT = FLOAT(IFINT)
       if (LNOTBK(2).and.ARRAY(2).gt.0.) FINT = ARRAY(2)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LNOTBK(2).and.ARRAY(2).gt.0.) IFINT = IFIX(ARRAY(2))
       FINT = FLOAT(IFINT)
    end select

    if (LNOTBK(3)) IHTG = IFIX(ARRAY(3))
    select case(SCHEMA)
    case(SCHEMA_US)
       !      IF(LNOTBK(4).AND.ARRAY(4).GT.0.) IFINTH = IFIX(ARRAY(4))
       !      FINTH = FLOAT(IFINTH)
       if (LNOTBK(4).and.ARRAY(4).gt.0.) FINTH = ARRAY(4)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LNOTBK(4).and.ARRAY(4).gt.0.) IFINTH = IFIX(ARRAY(4))
       FINTH = FLOAT(IFINTH)
    end select

    !      IF(LNOTBK(5).AND.ARRAY(5).GT.0.) FINTM=ARRAY(5)
    !      I=IFIX(FINTM)

    if (LNOTBK(5).and.ARRAY(5).gt.0.) FINTM = ARRAY(5)
    select case(SCHEMA)
    case(SCHEMA_US)

       !      IF(LKECHO)WRITE(JOSTND,2310) KEYWRD,IDG,IFINT,IHTG,IFINTH,I
       ! 2310 FORMAT (/A8,'   DIAMETER GROWTH DATA TYPE CODE= ',I1,
       !     >        ', ',I3,' YEAR MEASUREMENT PERIOD;' /
       !     >        T12,'HEIGHT GROWTH DATA TYPE CODE  = ',I1,
       !     >        ', ',I3,' YEAR MEASUREMENT PERIOD;'/
       !     >        T12,'MORTALITY MEASUREMENT PERIOD  =',I2)
       if (LKECHO)write(JOSTND,2310) KEYWRD,IDG,FINT,IHTG,FINTH,FINTM
    case(SCHEMA_BC,SCHEMA_ON)
       I = IFIX(FINTM)
       if (LKECHO)write(JOSTND,60020) KEYWRD,IDG,IFINT,IHTG,IFINTH,I
    end select
    go to 10

    !  ==========  OPTION NUMBER 14: STDINFO  ===========================STDINFO

    2400 continue
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(1)) then
          KODFOR = IFIX(ARRAY(1))
          call FORKOD
       end if
    case(SCHEMA_BC)

       ARRAY(6) = ARRAY(6) * MtoFT / 100.

       KODFOR = IFIX(ARRAY(1))
       call FORKOD
    case(SCHEMA_ON)
       KODFOR = IFIX(ARRAY(1))
       call FORKOD
       ARRAY(6) = ARRAY(6) * MtoFT / 100.
    end select
    if ( LNOTBK(7) ) then
       write(CPVREF,'(I10)')IFIX(ARRAY(7))
    else
       CPVREF = '          '
    end if
    if (lnotbk(2)) then
       KODTYP = IFIX(ARRAY(2))
       ICL5 = KODTYP
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_ON)
          call HABTYP (KARD(2),ARRAY(2))
       case(SCHEMA_BC)
          ! concat fld1+2 to accommodate long BEC strings
          KARD12 = KARD(1)//KARD(2)
          call HABTYP(KARD12,ARRAY(2))
       end select
       if (ICL5.le.0) ICL5 = KODTYP
    end if
    if ( LNOTBK(3) ) IAGE = IFIX( ARRAY(3) )
    if ( LNOTBK(4) ) ASPECT = ARRAY(4)
    if ( LNOTBK(5) ) SLOPE = ARRAY(5)
    if ( LNOTBK(6) .and. ARRAY(6).gt.0) ELEV = ARRAY(6)
    select case(SCHEMA)
    case(SCHEMA_US)
       if ( LNOTBK(8) ) then
          KARD(8) = ADJUSTL(KARD(8))
          ECOREG = KARD(8)(:4)
          call NVB_REGION_CHECK
       end if
       if ( LNOTBK(9) ) then
          ISTDORG = IFIX(ARRAY(9))
          if (ISTDORG.gt.1.or. ISTDORG.lt.0) then
             call ERRGRO(.true.,42)
             write(JOSTND,2401) ISTDORG
             ISTDORG = 0
          end if
       end if

       select case (VARACD)

       case ('CR','UT','TT','WS')
          if (LKECHO)write (JOSTND,2411) KEYWRD,KODFOR,KARD(2),KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF),&
               &ADJUSTL(ECOREG),ISTDORG

       case ('AK')
          if (LKECHO)write (JOSTND,2412) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF),&
               &ADJUSTL(ECOREG),ISTDORG

       case ('SN')
          if ( LNOTBK(2) .and..not. LNOTBK(8) ) then
             KARD(2) = ADJUSTL(KARD(2))
             ECOREG = KARD(2)(:4)
          end if
          if (LKECHO)write(JOSTND,2413) KEYWRD,KODFOR,PCOM,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF),&
               &ADJUSTL(ECOREG),ISTDORG

       case default
          if (LKECHO)write (JOSTND,2410) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF),&
               &ADJUSTL(ECOREG),ISTDORG

       end select
    case(SCHEMA_BC)

       select case (VARACD)

       case ('CR','UT','TT','WS')
          if (LKECHO)write (JOSTND,60021) KEYWRD,KODFOR,KARD(2),KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF)

       case ('AK')
          if (LKECHO)write (JOSTND,60023) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF)

       case ('SN')
          if (LKECHO)write(JOSTND,60025) KEYWRD,KODFOR,PCOM,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF)

       case('BC')
          if (LKECHO)write(JOSTND,24101) KEYWRD,BEC%PrettyName,IAGE,&
               &ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case default
          if (LKECHO)write (JOSTND,60027) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV,ADJUSTL(CPVREF)

       end select
    case(SCHEMA_ON)

       select case (VARACD)

       case ('CR','UT','TT','WS')
          if (LKECHO)write (JOSTND,60022) KEYWRD,KODFOR,KARD(2),KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case ('AK')
          if (LKECHO)write (JOSTND,60024) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV*10.*FTtoM,ADJUSTL(CPVREF)

       case ('SN')
          if (LKECHO) write (JOSTND,60026) KEYWRD,KODFOR,PCOM,&
               &IAGE,ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case ('BC','ON')
          if (LKECHO)write (JOSTND,2414) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       case default
          if (LKECHO)write (JOSTND,60028) KEYWRD,KODFOR,KODTYP,&
               &IAGE,ASPECT,SLOPE,ELEV*100.*FTtoM,ADJUSTL(CPVREF)

       end select
    end select
    go to 10

    !  ==========  OPTION NUMBER 15: STDIDENT  ==========================STDIDENT

    2500 continue
    if (LKECHO)write(JOSTND,9999) KEYWRD
    read (IREAD,'(A)',end = 80) RECORD
    I1 = 0
    do K = 1,26
       if (RECORD(K:K).ne.' ') then
          I1 = K
          go to 2505
       end if
    end do
    2505 continue
    I2 = 26
    if (I1.gt.0) then
       do K = I1,26
          if (RECORD(K:K).eq.' ') then
             I2 = K
             go to 2506
          end if
       end do
       2506 continue
       NPLT = RECORD(I1:I2)
    else
       NPLT = ' '
    end if
    ITITLE = RECORD(I2+1:)
    IRECNT = IRECNT + 1
    if (LKECHO)write(JOSTND,2510) NPLT,ITITLE
    go to 10

    !  ==========  OPTION NUMBER 16: INVYEAR  ===========================INVYEAR

    2600 continue
    if ( LNOTBK(1) ) IY(1) = IFIX(ARRAY(1))
    if (LKECHO)write(JOSTND,2610) KEYWRD,IY(1)
    go to 10

    !  ==========  OPTION NUMBER 17: TREELIST  ==========================TREELIST

    2700 continue
    call INKTREELIST(IDT,LNOTBK,ARRAY,NP,KODE,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 18: REWIND  ============================REWIND

    2800 continue
    I = ISTDAT
    if ( ARRAY(1) .ge.1. ) I = IFIX ( ARRAY(1) )
    if (LKECHO)write(JOSTND,1410) KEYWRD,I
    rewind I
    go to 10

    !  ==========  OPTION NUMBER 19: NOSUM  =============================NOSUM

    2900 continue
    if (LKECHO)write(JOSTND,2910) KEYWRD
    LSUMRY = .false.
    go to 10

    !  ==========  OPTION NUMBER 20: DEBUG  =============================DEBUG

    3000 continue
    call INKDEBUG(LNOTBK,ARRAY,IDBCYC,LKECHO,KEYWRD,RECORD,IRC,DEBUG,IKEXIT)
    if (IKEXIT .eq. 80) goto 80
    goto 10

    !  ==========  OPTION NUMBER 21: ECHOSUM  ===========================ECHOSUM

    3100 continue
    LSUMRY = .true.
    if (ARRAY(1) .ge.1.) JOSUM = IFIX(ARRAY(1))
    if (LKECHO)write(JOSTND,3110) KEYWRD,JOSUM
    go to 10

    !  ==========  OPTION NUMBER 22: ADDFILE  ===========================ADDFILE

    3200 continue
    call INKADDFILE(LNOTBK,KEYWRD,ARRAY,KARD,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 23: THINAUTO  ==========================THINAUTO

    3300 continue
    call INKTHINAUTO(IDT,LNOTBK,ARRAY,IPRMPT,KEYWRD,KARD,KODE,IRTNCD,PRMS,&
         &LKECHO,I,IKEXIT)
    if (IKEXIT .lt. 0) return
    goto 10

    !  ==========  OPTION NUMBER 24: THINBTA  ===========================THINBTA

    3400 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)/HAtoACR
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
       ARRAY(6) = ARRAY(6)*MtoFT
       ARRAY(7) = ARRAY(7)*MtoFT
    end if
    ICFLAG = 223
    go to 4090

    !  ==========  OPTION NUMBER 25: THINATA  ===========================THINATA

    3500 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)/HAtoACR
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
       ARRAY(6) = ARRAY(6)*MtoFT
       ARRAY(7) = ARRAY(7)*MtoFT
    end if
    ICFLAG = 224
    go to 4090

    !  ==========  OPTION NUMBER 26: THINBBA  ===========================THINBBA

    3600 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)*M2pHAtoFT2pACR
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
       ARRAY(6) = ARRAY(6)*MtoFT
       ARRAY(7) = ARRAY(7)*MtoFT
    end if
    ICFLAG = 225
    go to 4090

    !  ==========  OPTION NUMBER 27: THINABA  ===========================THINABA

    3700 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)*M2pHAtoFT2pACR
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
       ARRAY(6) = ARRAY(6)*MtoFT
       ARRAY(7) = ARRAY(7)*MtoFT
    end if
    ICFLAG = 226
    go to 4090

    !  ==========  OPTION NUMBER 28: THINPRSC  ==========================THINPRSC

    3800 continue
    ICFLAG = 227
    3805 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if
    PRMS(1) = EFF
    if (LNOTBK(2)) PRMS(1) = ARRAY(2)
    if (SCHEMA_US == SCHEMA .or. SCHEMA_BC == SCHEMA) then
       if (PRMS(1).lt.0.) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          goto 10
       end if
    end if
    if (LNOTBK(3)) then
       PRMS(2) = ARRAY(3)
       I = 2
    else
       I = 1
    end if
    call OPNEW (KODE,IDT,ICFLAG,I,PRMS)
    if (KODE.gt.0) goto 10
    if (LKECHO)write(JOSTND,3810) KEYWRD,IDT,PRMS(1)
    if ((I.eq.2).and.LKECHO)write(JOSTND,3820) IFIX(PRMS(2))
    go to 10

    !  ==========  OPTION NUMBER 29: THINDBH  ===========================THINDBH

    3900 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)*CMtoIN
       ARRAY(3) = ARRAY(3)*CMtoIN
       ARRAY(6) = ARRAY(6)/HAtoACR
       ARRAY(7) = ARRAY(7)*M2pHAtoFT2pACR
    end if
    ICFLAG = 228
    3901 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       if (.not.LNOTBK(3)) ARRAY(3) = 999.
    case(SCHEMA_ON)
       if (.not.LNOTBK(3)) ARRAY(3) = 999.*CMtoIN
    end select
    if (.not.LNOTBK(4)) ARRAY(4) = EFF

    !     SPECIES CODE PROCESSING.

    call SPDECD (5,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    if (ARRAY(7).lt.0.0.or. ARRAY(6).gt.0.0) ARRAY(7) = 0.0
    if (ARRAY(6).lt.0.0) ARRAY(6) = 0.0
    call OPNEW(KODE,IDT,ICFLAG,6,ARRAY(2))
    if (KODE.gt.0) goto 10
    if (ICFLAG.eq.228) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,3910)KEYWRD,IDT,'DBH=',ARRAY(2),'DBH=',&
               &ARRAY(3),ARRAY(4)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,3910)KEYWRD,IDT,&
               &'DBH=',ARRAY(2)*INtoCM,&
               &'DBH=',ARRAY(3)*INtoCM,&
               &ARRAY(4)
       end select
    else
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,3910)KEYWRD,IDT,'HEIGHT=',ARRAY(2),&
               &'HEIGHT=',ARRAY(3),ARRAY(4)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,3910)KEYWRD,IDT,&
               &'HEIGHT=',ARRAY(2)*FTtoM,&
               &'HEIGHT=',ARRAY(3)*FTtoM,&
               &ARRAY(4)
       end select
    end if
    if (IS.ne.0) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       if (LKECHO)write(JOSTND,3920) 'SPECIES= ',KARD(5)(1:ILEN),&
            &IS,'IS'
    else
       if (LKECHO)write(JOSTND,3920) 'ALL',' SPECIES',IS,'ARE'
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if (((ARRAY(6).gt.0.0).or.(ARRAY(7).gt.0.0))&
            &.and.LKECHO)write(JOSTND,3930) ARRAY(6), ARRAY(7)
    case(SCHEMA_BC,SCHEMA_ON)
       if (((ARRAY(6).gt.0.0).or.(ARRAY(7).gt.0.0))&
            &.and.LKECHO)write(JOSTND,60029) ARRAY(6)/ACRtoHA,&
            &ARRAY(7)*FT2pACRtoM2pHA
    end select
    goto 10

    !  ==========  OPTION NUMBER 30: xSALVAGE  ===========================xSALVAGE
    ! Taken out of service to avoid accidental use as same keyword in FFE extension
    4000 continue
    ICFLAG = 229
    go to 3805

    !  ==========  OPTION NUMBER 31:  SPLABEL ===========================SPLABEL

    4010 continue
    call LBSPLR (KEYWRD,JOSTND,IREAD,IRECNT,RECORD,KODE,LKECHO)
    if (KODE.ge.1) goto 80
    go to 10

    !  ==========  OPTION NUMBER 32:  AGPLABEL ==========================AGPLABEL

    4020 continue
    call LBAGLR (KEYWRD,JOSTND,IREAD,IRECNT,RECORD,KODE)
    if (KODE.ge.1) goto 80
    go to 10

    !  ==========  OPTION NUMBER 33:  COMPUTE   =========================COMPUTE

    4030 continue
    call EVUSRV (RECORD,KEYWRD,ARRAY,LNOTBK,IREAD,JOSTND,&
         &DEBUG,IRECNT)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    goto 10

    !  ==========  OPTION NUMBER 34:  FERTILIZE  ========================FERTILIZE

    4040 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)*KGtoLB/HAtoACR
       ARRAY(3) = ARRAY(3)*KGtoLB/HAtoACR
       ARRAY(4) = ARRAY(4)*KGtoLB/HAtoACR
    end if
    call FFIN (JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,&
         &ICYC,IREAD,LKECHO)
    go to 10

    !  ==========  OPTION NUMBER 35:  THINHT  ===========================THINHT

    4050 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)*CMtoIN
       ARRAY(3) = ARRAY(3)*CMtoIN
       ARRAY(6) = ARRAY(6)/HAtoACR
       ARRAY(7) = ARRAY(7)*M2pHAtoFT2pACR
    end if
    ICFLAG = 232
    goto 3901

    !  ==========  OPTION NUMBER 36:  STATS =============================STATS

    4060 continue
    LSTATS = .true.
    if (LNOTBK(1))   ALPHA = ARRAY(1)
    if (ALPHA.le.0.0.or.ALPHA.ge.1.0) go to 4068
    4067 if (LKECHO)write(JOSTND,4062) KEYWRD,ALPHA
    go to 10
    4068 continue
    ALPHA = 0.05
    if (LKECHO)write(JOSTND,4069)
    go to 4067

    !  ==========  OPTION NUMBER 37:  TOPKILL  ==========================TOPKILL

    4070 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(3) = ARRAY(3)*MtoFT
       ARRAY(4) = ARRAY(4)*MtoFT
    end if
    IACT = 111
    goto 4081

    !  ==========  OPTION NUMBER 38:  HTGSTOP   =========================HTGSTOP

    4080 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(3) = ARRAY(3)*MtoFT
       ARRAY(4) = ARRAY(4)*MtoFT
    end if
    IACT = 110
    4081 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,IACT,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
    else

       !        SPECIES CODE PROCESSING.

       call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (IS.eq.-999) go to 10

       !        SPECIAL CASE FOR FIELD 6 AND HTGSTOP.

       if (IACT.eq.110.and..not.LNOTBK(6)) ARRAY(6) = 1.0

       !        LOAD THE ACTIVITY CODE.

       call OPNEW (KODE,IDT,IACT,6,ARRAY(2))
       if (KODE.gt.0) goto 10

       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,4082)KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
               &(ARRAY(I),I = 3,4),KEYWRD,ARRAY(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,4082)KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
               &ARRAY(3)*FTtoM,&
               &ARRAY(4)*FTtoM,&
               &KEYWRD,ARRAY(5)
       end select
       if ((IACT.ge.110).and.LKECHO)write(JOSTND,4083) 'HEIGHT GROWTH',&
            &ARRAY(6),ARRAY(7)
       if ((IACT.ge.111).and.LKECHO)write(JOSTND,4083) 'HEIGHT',&
            &ARRAY(6),ARRAY(7)
    end if
    goto 10

    !     STANDARD THINNING PROCESSING SECTION:

    4090 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 4091
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    4091 continue
    if (LNOTBK(2)) then
       PRMS(1) = ARRAY(2)
    else

       !        REQUIRED RESIDUAL IS MISSING.

       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if
    PRMS(2) = EFF
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)
    PRMS(3) = 0.0
    if (LNOTBK(4)) PRMS(3) = ARRAY(4)
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       PRMS(4) = 999.0
    case(SCHEMA_ON)
       PRMS(4) = 999.0*CMtoIN
    end select
    if (LNOTBK(5)) PRMS(4) = ARRAY(5)
    PRMS(5) = 0.0
    if (LNOTBK(6)) PRMS(5) = ARRAY(6)
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       PRMS(6) = 999.0
    case(SCHEMA_ON)
       PRMS(6) = 999.0*MtoFT
    end select
    if (LNOTBK(7)) PRMS(6) = ARRAY(7)
    call OPNEW (KODE,IDT,ICFLAG,6,PRMS)
    if (KODE.gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,4095) KEYWRD,IDT,(PRMS(I),I = 1,6)
    case(SCHEMA_BC,SCHEMA_ON)
       if (ICFLAG .eq.223.or. ICFLAG .eq.224) then
          select case(SCHEMA)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,60030) KEYWRD,IDT,&
                  &PRMS(1)/ACRtoHA,&
                  &PRMS(2),&
                  &PRMS(3)*INtoCM,&
                  &PRMS(4)*INtoCM,&
                  &PRMS(5)*FTtoM,&
                  &PRMS(6)*FTtoM
          case(SCHEMA_ON)
             if (LKECHO)write(JOSTND,60031) KEYWRD,IDT,&
                  &PRMS(1)/ACRtoHA,&
                  &PRMS(2),&
                  &PRMS(3)*INtoCM,&
                  &PRMS(4)*INtoCM,&
                  &PRMS(5)*FTtoM,&
                  &PRMS(6)*FTtoM
          end select
       else
          select case(SCHEMA)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,60030) KEYWRD,IDT,&
                  &PRMS(1)*FT2pACRtoM2pHA,&
                  &PRMS(2),&
                  &PRMS(3)*INtoCM,&
                  &PRMS(4)*INtoCM,&
                  &PRMS(5)*FTtoM,&
                  &PRMS(6)*FTtoM
          case(SCHEMA_ON)
             if (LKECHO)write(JOSTND,60031) KEYWRD,IDT,&
                  &PRMS(1)*FT2pACRtoM2pHA,&
                  &PRMS(2),&
                  &PRMS(3)*INtoCM,&
                  &PRMS(4)*INtoCM,&
                  &PRMS(5)*FTtoM,&
                  &PRMS(6)*FTtoM
          end select
       end if
    end select
    go to 10

    !  ==========  OPTION NUMBER 39: MCFDLN  ============================MCFDLN

    4100 continue
    call INVMCFDLN(ARRAY,IS,LNOTBK,LKECHO,KARD,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 40: BFFDLN  ============================BFFDLN

    4200 continue
    call INVBFFDLN(ARRAY,IS,LNOTBK,LKECHO,KARD,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 41:  MCDEFECT  =========================MCDEFECT

    4300 continue
    call INVMCDEFECT(ARRAY,IGSP,IG,IULIM,IGRP,ILEN,IS,IPRMPT,I,IRTNCD,LNOTBK,LOPEVN,LKECHO,&
         &KARD,KEYWRD,IKEXIT)
    if (IKEXIT .lt. 0) return
    goto 10

    !  ==========  OPTION NUMBER 42:  BFDEFECT  =========================BFDEFECT

    4400 continue
    call INVBFDEFECT(ARRAY,IGSP,IG,IULIM,IGRP,ILEN,IS,IPRMPT,I,IRTNCD,LNOTBK,LOPEVN,LKECHO,&
         &KARD,KEYWRD,IKEXIT)
    if (IKEXIT .lt. 0) return
    goto 10

    !  ==========  OPTION NUMBER 43:  VOLUME  ===========================VOLUME

    4500 continue
    if (SCHEMA_US == SCHEMA) then
       if (LFIANVB) then
          if (LKECHO)write(JOSTND,4531) KEYWRD
          call ERRGRO(.true., 49)
          goto 10
       end if

       select case (INT(ARRAY(7)))
       case (1,2,3,4,7,8)
          if (LKECHO)write(JOSTND,4532) KEYWRD,INT(ARRAY(7))
          ARRAY(7) = 6
          call ERRGRO(.true., 48)
       case default
       end select
    end if

    LCVOLS = .true.
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then

       ARRAY(3) = ARRAY(3)*CMtoIN
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoFT

       !  SET ITOPD8=1 TO DISSALLOW MODIFICATION OF TOP MERCH. SPEC.
       !  IN R8 VARIANTS

       select case (VARACD)

       case ('SN')
          ITOPD8 = 1

       case default
          ITOPD8 = 0

       end select
    end if

    !     PREVIOUS VERSIONS HAD A FIXED TOP HEIGHT FOR REGION 8,
    !     INDICATED BY A 'FLAG' OF ITOPD8=1, THIS IS NO LONGER
    !     NECESSARY AND ALL REFERENCES TO ITOPD8 HAVE BEEN REMOVED

    !     SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    !     IF THE DATE WAS NOT SPECIFIED (LNOTBK(1)=F), OR = 0;
    !     THEN: CHANGE THE DEFAULT STANDARDS (DO NOT 'SCHEDULE' THE
    !     REQUEST TO CHANGE THE STANDARDS).

    if (LNOTBK(1) .and. ARRAY(1).gt.0.) goto 4540

    !     IF (IS<0) CHANGE ALL SPECIES IN THE GROUP

    if (IS .lt.0) then
       IGRP = -IS
       IULIM = ISPGRP(IGRP,1)+1
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          if (LNOTBK(3)) DBHMIN(IGSP) = ARRAY(3)
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LNOTBK(4)) TOPD(IGSP) = ARRAY(4)
          case(SCHEMA_BC)
             if (LNOTBK(4).and.(ITOPD8.le.0)) then
                TOPD(IGSP) = ARRAY(4)
             end if
          case(SCHEMA_ON)
             if (LNOTBK(4).and.(ITOPD8.le.0.)) then
                TOPD(IGSP) = ARRAY(4)
             end if
          end select
          if (LNOTBK(5)) STMP(IGSP) = ARRAY(5)
          if (LNOTBK(6)) FRMCLS(IGSP) = ARRAY(6)
          if (LNOTBK(7)) METHC(IGSP) = INT(ARRAY(7))
          if (SCHEMA_US == SCHEMA) then
             if (VARACD.eq.'CS' .or. VARACD.eq.'LS'&
                  &.or. VARACD.eq.'NE' .or. VARACD.eq.'SN') then
                if (LNOTBK(8)) SCFMIND(IGSP) = ARRAY(8)
                if (LNOTBK(9)) SCFTOPD(IGSP) = ARRAY(9)
                if (LNOTBK(10)) SCFSTMP(IGSP) = ARRAY(10)
             end if
          end if
          ILEN = ISPGRP(IGRP,92)
          select case(SCHEMA)
          case(SCHEMA_US)
             if (VARACD .eq. 'AK') then
                if (LKECHO)write(JOSTND,4534) KEYWRD,KARD(2)(1:ILEN),&
                     &IGSP,DBHMIN(IGSP),TOPD(IGSP),STMP(IGSP),FRMCLS(IGSP)
             else if (VARACD.eq.'CS' .or. VARACD.eq.'LS' .or.&
                  &VARACD.eq.'NE' .or. VARACD.eq.'SN') then
                if (LKECHO)write(JOSTND,4535) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                     &DBHMIN(IGSP),TOPD(IGSP),STMP(IGSP),FRMCLS(IGSP),&
                     &SCFMIND(IGSP),SCFTOPD(IGSP),SCFSTMP(IGSP)
             else
                if (LKECHO)write(JOSTND,4537) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                     &DBHMIN(IGSP),TOPD(IGSP),STMP(IGSP),FRMCLS(IGSP)
             end if
          case(SCHEMA_BC,SCHEMA_ON)
             if (VARACD .eq. 'AK') then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   if (LKECHO)write(JOSTND,4534) KEYWRD,KARD(2)(1:ILEN),&
                        &IGSP,DBHMIN(IGSP),TOPD(IGSP),STMP(IGSP),FRMCLS(IGSP)
                case(SCHEMA_ON)
                   if (LKECHO)write(JOSTND,4534) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &DBHMIN(IGSP)*INtoCM,&
                        &TOPD(IGSP)*INtoCM,&
                        &STMP(IGSP)*FTtoCM,&
                        &FRMCLS(IGSP)
                end select
             else if (ITOPD8.gt.0) then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   write(JOSTND,60035) KEYWRD,KARD(2)(1:ILEN),&
                        &IGSP,DBHMIN(IGSP)*INtoCM,STMP(IGSP)*FTtoCM,&
                        &FRMCLS(IGSP)
                case(SCHEMA_ON)
                   write(JOSTND,60036) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &DBHMIN(IGSP)*INtoCM,&
                        &STMP(IGSP)*FTtoCM,&
                        &FRMCLS(IGSP)
                end select
             else
                if (LKECHO)write(JOSTND,60034) KEYWRD,KARD(2)(1:ILEN),&
                     &IGSP,DBHMIN(IGSP)*INtoCM,TOPD(IGSP)*INtoCM,&
                     &STMP(IGSP)*FTtoCM,FRMCLS(IGSP)
             end if
          end select
          if (LNOTBK(7).and.LKECHO)write(JOSTND,4536)METHC(IGSP)
          4505 continue
       end do
       goto 10

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (IS .eq.0) then
       do IS = 1,CFG_MAXSP
          if (LNOTBK(3)) DBHMIN(IS) = ARRAY(3)
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LNOTBK(4))TOPD(IS) = ARRAY(4)
          case(SCHEMA_BC)
             if (LNOTBK(4).and.(ITOPD8.le.0))&
                  &TOPD(IS) = ARRAY(4)
          case(SCHEMA_ON)
             if (LNOTBK(4).and.(ITOPD8.le.0.)) TOPD(IS) = ARRAY(4)
          end select
          if (LNOTBK(5)) STMP(IS) = ARRAY(5)
          if (LNOTBK(6)) FRMCLS(IS) = ARRAY(6)
          if (LNOTBK(7)) METHC(IS) = INT(ARRAY(7))
          if (SCHEMA_US == SCHEMA) then
             if (VARACD.eq.'CS' .or. VARACD.eq.'LS'&
                  &.or. VARACD.eq.'NE' .or. VARACD.eq.'SN') then
                if (LNOTBK(8)) SCFMIND(IS) = ARRAY(8)
                if (LNOTBK(9)) SCFTOPD(IS) = ARRAY(9)
                if (LNOTBK(10)) SCFSTMP(IS) = ARRAY(10)
             end if
          end if
          4510 continue
       end do
       if (LKECHO)write(JOSTND,4520) KEYWRD
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LNOTBK(3).and.LKECHO)write(JOSTND,4521) ARRAY(3)
          if (LNOTBK(4).and.LKECHO) write(JOSTND,4522) ARRAY(4)
          if (LNOTBK(5).and.LKECHO)write(JOSTND,4523) ARRAY(5)
       case(SCHEMA_BC)
          if (LNOTBK(3).and.LKECHO)write(JOSTND,4521) ARRAY(3)*INtoCM
          if (ITOPD8.gt.0) then
             write(JOSTND,60032)
          else if (LNOTBK(4).and.LKECHO) then
             write(JOSTND,60033)
          else if (LNOTBK(4).and.LKECHO) then
             write(JOSTND,4522) ARRAY(4)*INtoCM
          end if
          if (LNOTBK(5).and.LKECHO)write(JOSTND,4523) ARRAY(5)*FTtoCM
       case(SCHEMA_ON)
          if (LNOTBK(3).and.LKECHO)write(JOSTND,4521) ARRAY(3)*INtoCM
          if (ITOPD8.gt.0) then
             write(JOSTND,60032)
          else if (LNOTBK(4).and.LKECHO) then
             write(JOSTND,4522) ARRAY(4)*INtoCM
          end if
          if (LNOTBK(5).and.LKECHO)write(JOSTND,4523) ARRAY(5)*FTtoCM
       end select
       if (LNOTBK(6)) then

          select case (VARACD)

          case ('AK')
             if (LKECHO)write(JOSTND,4526)ARRAY(6)

          case default
             if (LKECHO)write(JOSTND,4524) ARRAY(6)

          end select
       end if
       if (LNOTBK(7).and.LKECHO)write(JOSTND,4525) ARRAY(7)
       if (SCHEMA_US == SCHEMA) then
          if (VARACD.eq.'CS' .or. VARACD.eq.'LS'&
               &.or. VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (LNOTBK(8).and.LKECHO)write(JOSTND,4527) ARRAY(8)
             if (LNOTBK(9).and.LKECHO)write(JOSTND,4528) ARRAY(9)
             if (LNOTBK(10).and.LKECHO)write(JOSTND,4529) ARRAY(10)
          end if
       end if
       goto 10
    else

       !     SPECIES CODE IS SPECIFIED (IS>0).

       if (LNOTBK(3)) DBHMIN(IS) = ARRAY(3)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LNOTBK(4)) TOPD(IS) = ARRAY(4)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.le.0)) then
             TOPD(IS) = ARRAY(4)
          end if
       case(SCHEMA_ON)
          if (LNOTBK(4).and.(ITOPD8.le.0.)) then
             TOPD(IS) = ARRAY(4)
          end if
       end select
       if (LNOTBK(5)) STMP(IS) = ARRAY(5)
       if (LNOTBK(6)) FRMCLS(IS) = ARRAY(6)
       if (LNOTBK(7)) METHC(IS) = INT(ARRAY(7))
       if (SCHEMA_US == SCHEMA) then
          if (VARACD.eq.'CS' .or. VARACD.eq.'LS'&
               &.or. VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (LNOTBK(8)) SCFMIND(IS) = ARRAY(8)
             if (LNOTBK(9)) SCFTOPD(IS) = ARRAY(9)
             if (LNOTBK(10)) SCFSTMP(IS) = ARRAY(10)
          end if
       end if
       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD .eq. 'AK') then
             if (LKECHO)write(JOSTND,4534) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &DBHMIN(IS),TOPD(IS),STMP(IS),FRMCLS(IS)
          else if (VARACD.eq.'CS' .or. VARACD.eq.'LS'&
               &.or. VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (LKECHO)write(JOSTND,4535) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &DBHMIN(IS),TOPD(IS),STMP(IS),FRMCLS(IS), SCFMIND(IS),&
                  &SCFTOPD(IS),SCFSTMP(IS)
          else
             if (LKECHO)write(JOSTND,4535) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &DBHMIN(IS),TOPD(IS),STMP(IS),FRMCLS(IS)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD .eq. 'AK') then
             if (LKECHO)write(JOSTND,4534) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &DBHMIN(IS),TOPD(IS),STMP(IS),FRMCLS(IS)
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,60035) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,DBHMIN(IS)*INtoCM,STMP(IS)*FTtoCM,FRMCLS(IS)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,60036) KEYWRD,KARD(2)(1:ILEN),IS,&
                     &DBHMIN(IS)*INtoCM,&
                     &STMP(IS)*FTtoCM,&
                     &FRMCLS(IS)
             end select
          else
             if (LKECHO)write(JOSTND,60034) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &DBHMIN(IS)*INtoCM,&
                  &TOPD(IS)*INtoCM,&
                  &STMP(IS)*FTtoCM,&
                  &FRMCLS(IS)
          end if
       end select
       if (LNOTBK(7).and.LKECHO)write(JOSTND,4536)METHC(IS)
       goto 10
    end if

    !     DATE WAS SPECIFIED;  SCHEDULE THE CHANGING OF MERCH-
    !     ABILITY STANDARDS.

    4540 continue
    IDT = IFIX(ARRAY(1))

    !     IF (IS<0) SCHEDULE CHANGE FOR THE SPECIES GROUP

    !     SET DEFAULTS TO THOSE FOR THE FIRST SPECIES IN THE GROUP

    if (IS .lt.0) then
       IGRP = -IS
       IFSP = ISPGRP(IGRP,2)
       if (.not.LNOTBK(3)) ARRAY(3) = DBHMIN(IFSP)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (.not.LNOTBK(4)) ARRAY(4) = TOPD(IFSP)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.gt.0))&
               &ARRAY(4) = TOPD(IFSP)
       case(SCHEMA_ON)
          if (.not.LNOTBK(4)) ARRAY(4) = TOPD(IFSP)
          if (LNOTBK(4).and.(ITOPD8.gt.0.))&
               &ARRAY(4) = TOPD(IFSP)
       end select
       if (.not.LNOTBK(5)) ARRAY(5) = STMP(IFSP)
       if (.not.LNOTBK(6)) ARRAY(6) = FRMCLS(IFSP)
       if (.not.LNOTBK(7)) ARRAY(7) = METHC(IFSP)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD.eq.'CS' .or. VARACD.eq.'LS' .or.&
               &VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (.not.LNOTBK(8)) ARRAY(8) = SCFMIND(IFSP)
             if (.not.LNOTBK(9)) ARRAY(9) = SCFTOPD(IFSP)
             if (.not.LNOTBK(10)) ARRAY(10) = SCFSTMP(IFSP)
          end if
          call OPNEW(KODE,IDT,217,9,ARRAY(2))
       case(SCHEMA_BC,SCHEMA_ON)
          call OPNEW(KODE,IDT,217,6,ARRAY(2))
       end select
       if (KODE.gt.0) goto 10
       ILEN = ISPGRP(IGRP,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD .eq. 'AK') then
             if (LKECHO)write(JOSTND,4544) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,10)
          else
             if (LKECHO)write(JOSTND,4545) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,10)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD .eq. 'AK') then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,4544) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM, ARRAY(4)*INtoCM, ARRAY(5)*FTtoCM,&
                     &(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,4544) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(4)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM, ARRAY(5)*FTtoCM,(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,60038) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,ARRAY(4)*INtoCM,ARRAY(5)*FTtoCM,&
                     &(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,60038) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(4)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          end if
       end select

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

       !     SPECIES CODE IS BLANK; SET ALL SPECIES DEFAULTS TO DEFAULT
       !     WHICH IS CURRENTLY IN FORCE FOR SPECIES 1.

    else if (IS .eq.0) then
       if (.not.LNOTBK(3)) ARRAY(3) = DBHMIN(1)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (.not.LNOTBK(4)) ARRAY(4) = TOPD(1)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.gt.0))&
               &ARRAY(4) = TOPD(1)
       case(SCHEMA_ON)
          if (.not.LNOTBK(4)) ARRAY(4) = TOPD(1)
          if (LNOTBK(4).and.(ITOPD8.gt.0.))&
               &ARRAY(4) = TOPD(1)
       end select
       if (.not.LNOTBK(5)) ARRAY(5) = STMP(1)
       if (.not.LNOTBK(6)) ARRAY(6) = FRMCLS(1)
       if (.not.LNOTBK(7)) ARRAY(7) = METHC(1)
       if (SCHEMA_US == SCHEMA) then
          if (VARACD.eq.'CS' .or. VARACD.eq.'LS' .or.&
               &VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (.not.LNOTBK(8)) ARRAY(8) = SCFMIND(1)
             if (.not.LNOTBK(9)) ARRAY(9) = SCFTOPD(1)
             if (.not.LNOTBK(10)) ARRAY(10) = SCFSTMP(1)
          end if
       end if
       ARRAY(2) = 0.
       select case(SCHEMA)
       case(SCHEMA_US)
          call OPNEW(KODE,IDT,217,9,ARRAY(2))
       case(SCHEMA_BC,SCHEMA_ON)
          call OPNEW(KODE,IDT,217,6,ARRAY(2))
       end select
       if (KODE.gt.0) goto 10
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4574) KEYWRD,IDT,(ARRAY(I),I = 3,7)
          else if (VARACD.eq.'CS' .or. VARACD.eq.'LS' .or.&
               &VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (LKECHO)write(JOSTND,4575) KEYWRD,IDT,(ARRAY(I),I = 3,10)
          else
             if (LKECHO)write(JOSTND,4576) KEYWRD,IDT,(ARRAY(I),I = 3,7)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4574) KEYWRD,IDT,(ARRAY(I),I = 3,7)
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM, ARRAY(5)*FTtoCM,(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,60037) KEYWRD,IDT,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(4)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,60037) KEYWRD,IDT,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(4)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          end if
       end select
    else

       !     SPECIES CODE IS SPECIFIED (IS>0).

       if (.not.LNOTBK(3)) ARRAY(3) = DBHMIN(IS)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (.not.LNOTBK(4)) ARRAY(4) = TOPD(IS)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.gt.0))&
               &ARRAY(4) = TOPD(IS)
       case(SCHEMA_ON)
          if (.not.LNOTBK(4)) ARRAY(4) = TOPD(IS)
          if (LNOTBK(4).and.(ITOPD8.gt.0.))&
               &ARRAY(4) = TOPD(IS)
       end select
       if (.not.LNOTBK(5)) ARRAY(5) = STMP(IS)
       if (.not.LNOTBK(6)) ARRAY(6) = FRMCLS(IS)
       if (.not.LNOTBK(7)) ARRAY(7) = METHC(IS)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD.eq.'CS' .or. VARACD.eq.'LS' .or.&
               &VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (.not.LNOTBK(8)) ARRAY(8) = SCFMIND(IS)
             if (.not.LNOTBK(9)) ARRAY(9) = SCFTOPD(IS)
             if (.not.LNOTBK(10)) ARRAY(10) = SCFSTMP(IS)
          end if
          call OPNEW(KODE,IDT,217,9,ARRAY(2))
       case(SCHEMA_BC,SCHEMA_ON)
          call OPNEW(KODE,IDT,217,6,ARRAY(2))
       end select
       if (KODE.gt.0) goto 10
       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD .eq. 'AK') then
             if (LKECHO)write(JOSTND,4544) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          else if (VARACD.eq.'CS' .or. VARACD.eq.'LS' .or.&
               &VARACD.eq.'NE' .or. VARACD.eq.'SN') then
             if (LKECHO)write(JOSTND,4545) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,10)
          else
             if (LKECHO)write(JOSTND,4546) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD .eq. 'AK') then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,4544) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &(ARRAY(I),I = 3,7)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,4544) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(4)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM, ARRAY(5)*FTtoCM,(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else
             if (LKECHO)write(JOSTND,60038) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &ARRAY(3)*INtoCM,&
                  &ARRAY(4)*INtoCM,&
                  &ARRAY(5)*FTtoCM,&
                  &ARRAY(6),ARRAY(7)
          end if
       end select
    end if
    goto 10

    !  ==========  OPTION NUMBER 44: BFVOLUME ===========================BFVOLUME

    4600 continue
    if (SCHEMA_US == SCHEMA) then

       select case (INT(ARRAY(7)))
       case (1,2,3,4,7,8)
          if (LKECHO)write(JOSTND,4601) KEYWRD,INT(ARRAY(7))
          ARRAY(7) = 6
          call ERRGRO(.true., 47)
       case default
       end select
    end if
    LBVOLS = .true.
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then

       ARRAY(3) = ARRAY(3)*CMtoIN
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoFT

       !  SET ITOPD8=1 TO DISSALLOW MODIFICATION OF TOP MERCH. SPEC.
       !  IN R8 VARIANTS RESPECTIVELY

       select case (VARACD)

       case ('SN')
          ITOPD8 = 1

       case default
          ITOPD8 = 0

       end select
    end if

    !     PREVIOUS VERSIONS HAD A FIXED TOP HEIGHT FOR REGION 8,
    !     INDICATED BY A 'FLAG' OF ITOPD8=1, THIS IS NO LONGER
    !     NECESSARY AND ALL REFERENCES TO ITOPD8 HAVE BEEN REMOVED

    !     SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    !     IF THE DATE WAS NOT SPECIFIED (LNOTBK(1)=F), OR = 0;
    !     THEN: CHANGE THE DEFAULT STANDARDS (DO NOT 'SCHEDULE' THE
    !     REQUEST TO CHANGE THE STANDARDS).

    if (LNOTBK(1) .and. ARRAY(1).gt.0.) goto 4640

    !     IF (IS<0) CHANGE ALL SPECIES IN THE GROUP

    if (IS .lt.0) then
       IGRP = -IS
       IULIM = ISPGRP(IGRP,1)+1
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          if (LNOTBK(3)) BFMIND(IGSP) = ARRAY(3)
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LNOTBK(4)) BFTOPD(IGSP) = ARRAY(4)
          case(SCHEMA_BC)
             if (LNOTBK(4).and.(ITOPD8.le.0)) then
                BFTOPD(IGSP) = ARRAY(4)
             end if
          case(SCHEMA_ON)
             if (LNOTBK(4).and.(ITOPD8.le.0.)) then
                BFTOPD(IGSP) = ARRAY(4)
             end if
          end select
          if (LNOTBK(5)) BFSTMP(IGSP) = ARRAY(5)
          if (LNOTBK(6)) FRMCLS(IGSP) = ARRAY(6)
          if (LNOTBK(7)) METHB(IGSP) = INT(ARRAY(7))
          ILEN = ISPGRP(IGRP,92)
          select case(SCHEMA)
          case(SCHEMA_US)
             if (VARACD .eq. 'AK') then
                if (LKECHO)write(JOSTND,4634) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                     &BFMIND(IGSP),BFTOPD(IGSP),BFSTMP(IGSP),FRMCLS(IGSP)
             else
                if (LKECHO)write(JOSTND,4635) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                     &BFMIND(IGSP),BFTOPD(IGSP),BFSTMP(IGSP),FRMCLS(IGSP)
             end if
          case(SCHEMA_BC,SCHEMA_ON)
             if (VARACD .eq. 'AK') then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   if (LKECHO)write(JOSTND,4634) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &BFMIND(IGSP),BFTOPD(IGSP),BFSTMP(IGSP),FRMCLS(IGSP)
                case(SCHEMA_ON)
                   if (LKECHO)write(JOSTND,4634) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &BFMIND(IGSP)*INtoCM,&
                        &BFTOPD(IGSP)*INtoCM,&
                        &BFSTMP(IGSP)*FTtoCM,&
                        &FRMCLS(IGSP)
                end select
             else if (ITOPD8.gt.0) then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   write(JOSTND,60035) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &BFMIND(IGSP)*INtoCM,BFSTMP(IGSP)*FTtoCM,FRMCLS(IGSP)
                case(SCHEMA_ON)
                   write(JOSTND,60036) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &BFMIND(IGSP)*INtoCM,&
                        &BFSTMP(IGSP)*FTtoCM,&
                        &FRMCLS(IGSP)
                end select
             else
                select case(SCHEMA)
                case(SCHEMA_BC)
                   if (LKECHO)write(JOSTND,4635) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &BFMIND(IGSP),BFTOPD(IGSP),BFSTMP(IGSP),FRMCLS(IGSP)
                case(SCHEMA_ON)
                   if (LKECHO)write(JOSTND,4635) KEYWRD,KARD(2)(1:ILEN),IGSP,&
                        &BFMIND(IGSP)*INtoCM,&
                        &BFTOPD(IGSP)*INtoCM,&
                        &BFSTMP(IGSP)*FTtoCM,&
                        &FRMCLS(IGSP)
                end select
             end if
          end select
          if (LNOTBK(7).and.LKECHO)write(JOSTND,4536)METHB(IGSP)
          4605 continue
       end do
       goto 10

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (IS .eq.0) then
       do IS = 1,CFG_MAXSP
          if (LNOTBK(3)) BFMIND(IS) = ARRAY(3)
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LNOTBK(4)) BFTOPD(IS) = ARRAY(4)
          case(SCHEMA_BC)
             if (LNOTBK(4).and.(ITOPD8.le.0))&
                  &BFTOPD(IS) = ARRAY(4)
          case(SCHEMA_ON)
             if (LNOTBK(4).and.(ITOPD8.le.0.))&
                  &BFTOPD(IS) = ARRAY(4)
          end select
          if (LNOTBK(5)) BFSTMP(IS) = ARRAY(5)
          if (LNOTBK(6)) FRMCLS(IS) = ARRAY(6)
          if (LNOTBK(7)) METHB(IS) = INT(ARRAY(7))
          4615 continue
       end do
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,4620) KEYWRD
          if (LNOTBK(3).and.LKECHO)write(JOSTND,4621) ARRAY(3)
          if (LNOTBK(4).and.LKECHO) then
             write(JOSTND,4522) ARRAY(4)
          end if
          if (LNOTBK(5).and.LKECHO)write(JOSTND,4623) ARRAY(5)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60039) KEYWRD
          if (LNOTBK(3).and.LKECHO)write(JOSTND,4621) ARRAY(3)*INtoCM
          if (LNOTBK(4).and.(ITOPD8.gt.0)) then
             write(JOSTND,60032)
          else if (LNOTBK(4).and.LKECHO) then
             write(JOSTND,4522) ARRAY(4)*INtoCM
          end if
          if (LNOTBK(5).and.LKECHO)write(JOSTND,4623) ARRAY(5)*FTtoCM
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,4620) KEYWRD
          if (LNOTBK(3).and.LKECHO)write(JOSTND,4621) ARRAY(3)*INtoCM
          if (ITOPD8.gt.0) then
             write(JOSTND,60032)
          else if (LNOTBK(4).and.LKECHO) then
             write(JOSTND,4522) ARRAY(4)*INtoCM
          end if
          if (LNOTBK(5).and.LKECHO)write(JOSTND,4623) ARRAY(5)*FTtoCM
       end select
       if (LNOTBK(6)) then
          if (VARACD .eq. 'AK') then
             if (LKECHO)write(JOSTND,4626) ARRAY(6)
          else
             if (LKECHO)write(JOSTND,4624) ARRAY(6)
          end if
       end if
       if (LNOTBK(7).and.LKECHO)write(JOSTND,4625) ARRAY(7)
       goto 10
    else

       !     SPECIES CODE IS SPECIFIED (IS>0).

       if (LNOTBK(3)) BFMIND(IS) = ARRAY(3)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LNOTBK(4)) BFTOPD(IS) = ARRAY(4)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.le.0)) then
             BFTOPD(IS) = ARRAY(4)
          end if
       case(SCHEMA_ON)
          if (LNOTBK(4).and.(ITOPD8.le.0.)) then
             BFTOPD(IS) = ARRAY(4)
          end if
       end select
       if (LNOTBK(5)) BFSTMP(IS) = ARRAY(5)
       if (LNOTBK(6)) FRMCLS(IS) = ARRAY(6)
       if (LNOTBK(7)) METHB(IS) = INT(ARRAY(7))
       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD .eq. 'AK') then
             if (LKECHO)write(JOSTND,4634) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &BFMIND(IS),BFTOPD(IS),BFSTMP(IS),FRMCLS(IS)
          else
             if (LKECHO)write(JOSTND,4635) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &BFMIND(IS),BFTOPD(IS),BFSTMP(IS),FRMCLS(IS)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD .eq. 'AK') then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,4634) KEYWRD,KARD(2)(1:ILEN),IS,&
                     &BFMIND(IS),BFTOPD(IS),BFSTMP(IS),FRMCLS(IS)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,4634) KEYWRD,KARD(2)(1:ILEN),IS,&
                     &BFMIND(IS)*INtoCM,&
                     &BFTOPD(IS)*INtoCM,&
                     &BFSTMP(IS)*FTtoCM,&
                     &FRMCLS(IS)
             end select
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,60035) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,BFMIND(IS)*INtoCM,STMP(IS)*FTtoCM,FRMCLS(IS)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,60036) KEYWRD,KARD(2)(1:ILEN),&
                     &BFMIND(IS)*INtoCM,&
                     &BFSTMP(IS)*FTtoCM,&
                     &FRMCLS(IS)
             end select
          else
             if (LKECHO)write(JOSTND,4635) KEYWRD,KARD(2)(1:ILEN),IS,&
                  &BFMIND(IS)*INtoCM,&
                  &BFTOPD(IS)*INtoCM,&
                  &BFSTMP(IS)*FTtoCM,&
                  &FRMCLS(IS)
          end if
       end select
       if (LNOTBK(7).and.LKECHO)write(JOSTND,4536)METHB(IS)
       goto 10
    end if

    !     DATE WAS SPECIFIED;  SCHEDULE THE CHANGING OF MERCH-
    !     ABILITY STANDARDS.

    4640 continue
    IDT = IFIX(ARRAY(1))

    !     IF (IS<0) SCHEDULE CHANGE FOR THE SPECIES GROUP

    !     SET DEFAULTS TO THOSE FOR THE FIRST SPECIES IN THE GROUP

    if (IS .lt.0) then
       IGRP = -IS
       IFSP = ISPGRP(IGRP,2)
       if (.not.LNOTBK(3)) ARRAY(3) = BFMIND(IFSP)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (.not.LNOTBK(4)) ARRAY(4) = BFTOPD(IFSP)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.gt.0))&
               &ARRAY(4) = BFTOPD(IFSP)
       case(SCHEMA_ON)
          if (.not.LNOTBK(4)) ARRAY(4) = BFTOPD(IFSP)
          if (LNOTBK(4).and.(ITOPD8.gt.0.))&
               &ARRAY(4) = BFTOPD(IFSP)
       end select
       if (.not.LNOTBK(5)) ARRAY(5) = BFSTMP(IFSP)
       if (.not.LNOTBK(6)) ARRAY(6) = FRMCLS(IFSP)
       if (.not.LNOTBK(7)) ARRAY(7) = METHB (IFSP)
       call OPNEW(KODE,IDT,218,6,ARRAY(2))
       if (KODE.gt.0) goto 10
       ILEN = ISPGRP(IGRP,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4645) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          else
             if (LKECHO)write(JOSTND,4646) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD.eq.'AK') then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,4645) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &(ARRAY(I),I = 3,7)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,4645) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(4)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,ARRAY(5)*FTtoCM,(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else
             if (LKECHO)write(JOSTND,4646) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          end if
       end select

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

       !     SPECIES CODE IS BLANK; SET ALL SPECIES DEFAULTS TO DEFAULT
       !     WHICH IS CURRENTLY IN FORCE FOR SPECIES 1.

    else if (IS .eq.0) then
       if (.not.LNOTBK(3)) ARRAY(3) = BFMIND(1)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (.not.LNOTBK(4)) ARRAY(4) = BFTOPD(1)
       case(SCHEMA_BC)
          if (LNOTBK(4).and.(ITOPD8.gt.0))&
               &ARRAY(4) = BFTOPD(1)
       case(SCHEMA_ON)
          if (.not.LNOTBK(4)) ARRAY(4) = BFTOPD(1)
          if (LNOTBK(4).and.(ITOPD8.gt.0.))&
               &ARRAY(4) = BFTOPD(1)
       end select
       if (.not.LNOTBK(5)) ARRAY(5) = BFSTMP(1)
       if (.not.LNOTBK(6)) ARRAY(6) = FRMCLS(1)
       if (.not.LNOTBK(7)) ARRAY(7) = METHB(1)
       ARRAY(2) = 0.
       call OPNEW(KODE,IDT,218,6,ARRAY(2))
       if (KODE.gt.0) goto 10
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4674) KEYWRD,IDT,(ARRAY(I),I = 3,7)
          else
             if (LKECHO)write(JOSTND,4675) KEYWRD,IDT,(ARRAY(I),I = 3,7)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4674) KEYWRD,IDT,(ARRAY(I),I = 3,7)
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,ARRAY(5)*FTtoCM,(ARRAY(I),I = 6,7)
             case(SCHEMA_ON)
                write(JOSTND,4547) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                     &ARRAY(3)*INtoCM,&
                     &ARRAY(5)*FTtoCM,&
                     &ARRAY(6),ARRAY(7)
             end select
          else
             if (LKECHO)write(JOSTND,4675) KEYWRD,IDT,&
                  &ARRAY(3)*INtoCM,&
                  &ARRAY(4)*INtoCM,&
                  &ARRAY(5)*FTtoCM,&
                  &ARRAY(6),ARRAY(7)
          end if
       end select
    else

       !     SPECIES CODE IS SPECIFIED (IS>0).

       if (.not.LNOTBK(3)) ARRAY(3) = BFMIND(IS)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LNOTBK(4)) BFTOPD(IS) = ARRAY(4)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LNOTBK(4).and.(ITOPD8.le.0.)) then
             BFTOPD(IS) = ARRAY(4)
          end if
       end select
       if (.not.LNOTBK(5)) ARRAY(5) = BFSTMP(IS)
       if (.not.LNOTBK(6)) ARRAY(6) = FRMCLS(IS)
       if (.not.LNOTBK(7)) ARRAY(7) = METHB (IS)
       call OPNEW(KODE,IDT,218,6,ARRAY(2))
       if (KODE.gt.0) goto 10
       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4645) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          else
             if (LKECHO)write(JOSTND,4646) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (VARACD.eq.'AK') then
             if (LKECHO)write(JOSTND,4645) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &(ARRAY(I),I = 3,7)
          else if (ITOPD8.gt.0) then
             select case(SCHEMA)
             case(SCHEMA_BC)
                if (LKECHO)write(JOSTND,60035) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,BFMIND(IS)*INtoCM,STMP(IS)*FTtoCM,FRMCLS(IS)
             case(SCHEMA_ON)
                if (LKECHO)write(JOSTND,60036) KEYWRD,KARD(2)(1:ILEN),IS,&
                     &BFMIND(IS)*INtoCM,&
                     &STMP(IS)*FTtoCM,&
                     &FRMCLS(IS)
             end select
          else
             if (LKECHO)write(JOSTND,4646) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
                  &ARRAY(3)*INtoCM,&
                  &ARRAY(4)*INtoCM,&
                  &ARRAY(5)*FTtoCM,&
                  &ARRAY(6),ARRAY(7)
          end if
       end select
    end if
    goto 10

    !  ==========  OPTION NUMBER 45: REGDMULT ===========================REGDMULT

    4700 continue
    I = 96
    goto 6005

    !  ==========  OPTION NUMBER 46:  COVER =============================COVER

    4800 continue
    call CVIN  (KEYWRD,ARRAY,LNOTBK,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    go to 10

    !  ==========  OPTION NUMBER 47:  ESTAB  ============================ESTAB

    4900 continue
    if (LKECHO)write(JOSTND,4910) KEYWRD
    call ESIN (KEYWRD,ARRAY,LNOTBK,KARD,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    go to 10

    !  ==========  OPTION NUMBER 48:   MINHARV  =========================MINHARV

    5000 continue
    select case(SCHEMA)
    case(SCHEMA_BC)
       ARRAY(2) = ARRAY(2)*M3pHAtoFT3pACR
       ARRAY(3) = 0.0 ! bd feet not used
       ARRAY(4) = ARRAY(4)*M2pHAtoFT2pACR
       ARRAY(5) = ARRAY(5)*M3pHAtoFT3pACR
    case(SCHEMA_ON)
       ARRAY(2) = ARRAY(2)*M3pHAtoFT3pACR
       ARRAY(4) = ARRAY(4)*M2pHAtoFT2pACR
       ARRAY(5) = ARRAY(5)*M3pHAtoFT3pACR
    end select
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,200,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       call OPNEW(KODE,IDT,200,5,ARRAY(2))
    case(SCHEMA_BC,SCHEMA_ON)
       call OPNEW(KODE,IDT,200,4,ARRAY(2))
    end select
    if (KODE.gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)

       if (LKECHO)write(JOSTND,5011) KEYWRD,IDT,(ARRAY(I),I = 2,6)
    case(SCHEMA_BC)

       select case (VARACD)

       case ('CS','LS','NE','SN','ON')
          if (LKECHO)write(JOSTND,5010) KEYWRD,IDT,&
               &ARRAY(2)*FT3pACRtoM3pHA,&
               &ARRAY(3),&
               &ARRAY(4)*FT2pACRtoM2pHA,&
               &ARRAY(5)*FT3pACRtoM3pHA

       case default
          if (LKECHO)write(JOSTND,60040) KEYWRD,IDT,&
               &ARRAY(2)*FT3pACRtoM3pHA,&
               &ARRAY(3),&
               &ARRAY(4)*FT2pACRtoM2pHA,&
               &ARRAY(5)*FT3pACRtoM3pHA
       end select
    case(SCHEMA_ON)

       select case (VARACD)

       case ('CS','LS','NE','SN')
          if (LKECHO)write(JOSTND,60090) KEYWRD,IDT,&
               &ARRAY(2)*FT3pACRtoM3pHA,&
               &ARRAY(3),&
               &ARRAY(4)*FT2pACRtoM2pHA,&
               &ARRAY(5)*FT3pACRtoM3pHA

       case ('ON')
          if (LKECHO)write(JOSTND,5012) KEYWRD,IDT,&
               &ARRAY(2)*FT3pACRtoM3pHA,&
               &ARRAY(4)*FT2pACRtoM2pHA,&
               &ARRAY(5)*FT3pACRtoM3pHA

       case default
          if (LKECHO)write(JOSTND,60041) KEYWRD,IDT,&
               &ARRAY(2)*FT3pACRtoM3pHA,&
               &ARRAY(3),&
               &ARRAY(4)*FT2pACRtoM2pHA,&
               &ARRAY(5)*FT3pACRtoM3pHA
       end select
    end select

    go to 10

    !  ==========  OPTION NUMBER 49: SPECPREF  ==========================SPECPREF

    5100 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,201,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if

    !     SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    !     IF THE SELECTION VALUE IS NOT PRESENT;
    !     THEN:  WRITE ERROR MSG AND SKIP PROCESSING KEYWORD CARD.

    if (.not.LNOTBK(3)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !     SCHEDULE THE ACTIVITY

    call OPNEW(KODE,IDT,201,2,ARRAY(2))
    if (KODE .gt.0) goto 10
    ILEN = 3
    if (IS.lt.0)ILEN = ISPGRP(-IS,92)
    if (LKECHO)write(JOSTND,5160) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
         &ARRAY(3)
    goto 10

    !  ==========  OPTION NUMBER 50: SPCODES  ===========================SPCODES

    5200 continue

    !     SPECIES CODE PROCESSING.

    call SPDECD (1,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.lt.0) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       go to 10
    end if
    if (IS.eq.0) then
       if (LKECHO)write(JOSTND,5210) KEYWRD,JSP(1:CFG_MAXSP)
       read (IREAD,5250,end = 80) JSP(1:CFG_MAXSP)
       IRECNT = IRECNT + 1
       if (LKECHO)write(JOSTND,5260) JSP(1:CFG_MAXSP)
       if (MORDAT) call ERRGRO (.true.,7)
       go to 10
    end if
    if (LKECHO)write(JOSTND,5275) KEYWRD,KARD(1)(1:3),IS,JSP(IS)
    read (IREAD,5250,end = 80) JSP(IS)
    IRECNT = IRECNT+1
    if (LKECHO)write(JOSTND,5280) KARD(1)(1:3),IS,JSP(IS)
    if (MORDAT) call ERRGRO (.true.,7)
    goto 10

    !  ==========  OPTION NUMBER 51: NODEBUG  ===========================NODEBUG

    5300 continue
    call DBINIT
    DEBUG = .false.
    if (LKECHO)write(JOSTND,9999) KEYWRD
    go to 10

    !  ==========  OPTION NUMBER 52: CUTEFF  ============================CUTEFF

    5400 continue
    if ( LNOTBK(1) ) EFF = ARRAY(1)
    if (LKECHO)write(JOSTND,5410) KEYWRD,EFF
    go to 10

    !  ==========  OPTION NUMBER 53: NOTRIPLE  ==========================NOTRIPLE

    5500 continue
    NOTRIP = .true.
    if (LKECHO)write(JOSTND,9999) KEYWRD
    go to 10

    !  ==========  OPTION NUMBER 54: READCORD  ==========================READCORD

    5600 continue
    LDCOR2 = .true.
    if (LKECHO)write(JOSTND,5610) KEYWRD
    read (IREAD,5650,end = 80) COR2(1:CFG_MAXSP)
    I = CFG_MAXSP/8
    if (MOD(CFG_MAXSP,8).gt.0) I = I+1
    IRECNT = IRECNT + I
    if (LKECHO)write(JOSTND,5660)
    if (LKECHO)write(JOSTND,5670) (NSP(I,1),COR2(I),I = 1,CFG_MAXSP)
    go to 10

    !  ==========  OPTION NUMBER 55: REUSCORD ===========================REUSCORD

    5700 continue
    if (LKECHO)write(JOSTND,5610) KEYWRD
    LDCOR2 = .true.
    go to 10

    !  ==========  OPTION NUMBER 56: NOCALIB  ===========================NOCALIB

    5800 continue

    call INKNOCALIB(IS,KEYWRD,ARRAY,KARD,IGRP,IULIM,IG,IGSP,ILEN,LKECHO,J)
    goto 10

    !  ==========  OPTION NUMBER 57: DGSTDEV  ===========================DGSTDEV

    5900 continue
    if ( LNOTBK(1) ) DGSD = ARRAY(1)
    if (LKECHO)write(JOSTND,5910) KEYWRD,DGSD
    if ((DGSD.lt.1.0).and.LKECHO)write(JOSTND,5920)
    go to 10

    !  ==========  OPTION NUMBER 58: BAIMULT  ===========================BAIMULT

    6000 continue
    I = 91
    6005 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 6010
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,I,KEYWRD,KARD,&
            &IPRMPT,IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    6010 continue
    if (.not.LNOTBK(3)) ARRAY(3) = 1.0

    !   SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    call OPNEW(KODE,IDT,I,2,ARRAY(2))
    if (KODE.gt.0) goto 10
    ILEN = 3
    if (IS.lt.0)ILEN = ISPGRP(-IS,92)
    if (LKECHO)write(JOSTND,6030) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
         &ARRAY(3)
    goto 10

    !  ==========  OPTION NUMBER 59: MORTMULT  ==========================MORTMULT

    6100 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
    end if
    LMORT = .true.
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,94,KEYWRD,KARD,IPRMPT,&
               &IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       go to 10
    end if

    !     SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10
    if (.not.LNOTBK(3)) ARRAY(3) = 1.0
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       if (.not.LNOTBK(5)) ARRAY(5) = 999.0
    case(SCHEMA_ON)
       if (.not.LNOTBK(5)) ARRAY(5) = 999.0*CMtoIN
    end select
    ARRAY(6) = 0.
    if (ARRAY(4).ge.ARRAY(5)) then
       call ERRGRO (.true.,4)
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
    else
       call OPNEW (KODE,IDT,94,4,ARRAY(2))
       if (KODE.gt.0) goto 10
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       if (LKECHO)write(JOSTND,6131) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
            &ARRAY(3)
       select case(SCHEMA)
       case(SCHEMA_US)
          if ((ARRAY(3).gt.0.0).and.LKECHO)write(JOSTND,6130)&
               &ARRAY(4),ARRAY(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if ((ARRAY(3) .gt.0.0).and.LKECHO)write(JOSTND,60042)&
               &ARRAY(4)*INtoCM,&
               &ARRAY(5)*INtoCM
       end select
    end if
    goto 10

    !  ==========  OPTION NUMBER 60: NOHTDREG ===========================NOHTDREG

    6200 continue

    call INKNOHTDREG(IS,KEYWRD,ARRAY,KARD,IGRP,IULIM,IG,IGSP,LNOTBK,ILEN,LKECHO,&
         &J)
    goto 10

    !  ==========  OPTION NUMBER 61: RANNSEED  ==========================RANNSEED

    6300 continue
    if (LNOTBK(1).and.ARRAY(1).eq.0.0) call GETSED (ARRAY(1))
    call RANSED (LNOTBK(1),ARRAY(1))
    if (LKECHO)write(JOSTND,6310) KEYWRD,ARRAY(1)
    go to 10

    !  ==========  OPTION NUMBER 62: HTGMULT  ===========================HTGMULT

    6400 continue
    I = 92
    goto 6005

    !  ==========  OPTION NUMBER 63: CHEAPO  ============================CHEAPO

    6500 continue
    call INKCHEAPO(LNOTBK,ARRAY,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 64: NUMTRIP  ===========================NUMTRIP

    6600 continue
    if (LNOTBK(1)) ICL4 = IFIX ( ARRAY(1) )
    if (LKECHO)write(JOSTND,6610) KEYWRD,ICL4
    go to 10

    !  ==========  OPTION NUMBER 65: ENDFILE  ===========================ENDFILE

    6700 continue
    I = JOSUM
    if ( ARRAY(1) .ge.1. ) I = IFIX ( ARRAY(1) )
    end FILE I
    if (LKECHO)write(JOSTND,1410) KEYWRD,I
    go to 10

    !  ==========  OPTION NUMBER 66: BAMAX  =============================BAMAX

    6800 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(1) = ARRAY(1)*M2pHAtoFT2pACR
    end if
    LMORT = .true.
    if (ARRAY(1).gt.0.0) then
       BAMAX = ARRAY(1)
       LBAMAX = .true.
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,6810) KEYWRD,BAMAX
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,6810) KEYWRD,BAMAX*FT2pACRtoM2pHA
    end select
    go to 10

    !  ==========  OPTION NUMBER 67: READCORH  ==========================READCORH

    6900 continue
    LHCOR2 = .true.
    if (LKECHO)write(JOSTND,6910) KEYWRD
    read (IREAD,5650,end = 80) HCOR2(1:CFG_MAXSP)
    I = CFG_MAXSP/8
    if (MOD(CFG_MAXSP,8).gt.0) I = I+1
    IRECNT = IRECNT + I
    if (LKECHO)write(JOSTND,6920)
    if (LKECHO)write(JOSTND,5670) (NSP(I,1),HCOR2(I),I = 1,CFG_MAXSP)
    go to 10

    !  ==========  OPTION NUMBER 68: REUSCORH  ==========================REUSCORH

    7000 continue
    LHCOR2 = .true.
    if (LKECHO)write(JOSTND,6910) KEYWRD
    go to 10

    !  ==========  OPTION NUMBER 69: MGMTID    ==========================MGMTID

    7100 continue
    if (LKECHO)write(JOSTND,9999) KEYWRD
    read (IREAD,7105,end = 80) MGMID
    IRECNT = IRECNT+1
    if (LKECHO)write(JOSTND,7110) MGMID
    go to 10

    !  ==========  OPTION NUMBER 70: REGHMULT  ==========================REGHMULT

    7200 continue
    I = 93
    goto 6005

    !  ==========  OPTION NUMBER 71: TCONDMLT  ==========================TCONDMLT

    7300 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,202,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if
    if (LNOTBK(2).or.LNOTBK(3).or.LNOTBK(4).or.LNOTBK(5).or.&
         &LNOTBK(6)) goto 7320
    call KEYDMP(JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
    call ERRGRO (.true.,4)
    goto 10
    7320 continue
    call OPNEW(KODE,IDT,202,5,ARRAY(2))
    if (KODE .gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,7330) KEYWRD,IDT,ARRAY(2),ARRAY(3),&
            &ARRAY(4),ARRAY(5),ARRAY(6)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,60043) KEYWRD,IDT,ARRAY(2),ARRAY(3),&
            &ARRAY(4),ARRAY(5),ARRAY(6)
    end select
    goto 10

    !  ==========  OPTION NUMBER 72: NOAUTOES  ==========================NOAUTOES

    7400 continue

    !     CALL ESNOAU (ENTRY IN ESIN) TO SET NO AUTOMATIC ESTAB.

    call ESNOAU (KEYWRD,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 73: READCORR  ==========================READCORR

    7500 continue
    LRCOR2 = .true.
    if (LKECHO)write(JOSTND,7510) KEYWRD
    read (IREAD,5650,end = 80) RCOR2(1:CFG_MAXSP)
    I = CFG_MAXSP/8
    if (MOD(CFG_MAXSP,8).gt.0) I = I+1
    IRECNT = IRECNT + I
    if (LKECHO)write(JOSTND,7520)
    if (LKECHO)write(JOSTND,5670) (NSP(I,1),RCOR2(I),I = 1,CFG_MAXSP)
    go to 10

    !  ==========  OPTION NUMBER 74: REUSCORR  ==========================REUSCORR

    7600 continue
    LRCOR2 = .true.
    if (LKECHO)write(JOSTND,7510) KEYWRD
    go to 10

    !  ==========  OPTION NUMBER 75: BRUST     ==========================BRUST

    7700 continue
    if (LKECHO)write(JOSTND,7710) KEYWRD
    call BRIN (KEYWRD,ARRAY,LNOTBK,LKECHO)
    go to 10

    !  ==========  OPTION NUMBER 76: IF        ==========================IF

    7800 continue
    call EVIF (KEYWRD,ARRAY,LNOTBK,IRECNT,IREAD,RECORD,KARD,&
         &JOSTND,DEBUG,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    go to 10

    !  ==========  OPTION NUMBER 77: SCREEN    ==========================SCREEN

    7900 continue
    LSCRN = .true.
    if (LNOTBK(1)) JOSCRN = INT(ARRAY(1))
    if (LKECHO)write(JOSTND,7910) KEYWRD,JOSCRN
    go to 10

    !  ==========  OPTION NUMBER 78: COMPRESS  ==========================COMPRESS

    8000 continue
    call INKCOMPRESS(LNOTBK,ARRAY,IDT,KODE,LKECHO,KEYWRD,I)
    goto 10

    !  ==========  OPTION NUMBER 79:  THEN     ==========================THEN

    8100 continue
    call EVTHEN (DEBUG,JOSTND,IREAD,IRECNT,KEYWRD,ARRAY,LNOTBK,&
         &KARD,IPRMPT,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    goto 10

    !  ==========  OPTION NUMBER 80:  ALSOTRY  ==========================ALSOTRY

    8200 continue
    call EVALSO (DEBUG,JOSTND,IREAD,IRECNT,KEYWRD,ARRAY,LNOTBK,&
         &KARD,IPRMPT,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 81:  ENDIF    ==========================ENDIF

    8300 continue
    IPRMPT = 0
    call EVEND  (DEBUG,JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,&
         &LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 82:  NOTREES  ==========================NOTREES

    8400 continue
    LNOTRE = .true.
    if (LKECHO)write(JOSTND,8410) KEYWRD
    call ESEZCR(JOSTND,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 83:  CALBSTAT ==========================CALBSTAT

    8500 continue
    call INKCALBSTAT(LNOTBK,ARRAY,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 84: OPEN      ==========================OPEN

    8600 continue

    !     WANT TO RESERVE THE INPUT UNIT NUMBER IREAD AND IT WILL BE RESTORED
    !     WITH FOLLOWING CLOSE KEYWORD.

    call KEYOPN (IREAD,RECORD,JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    goto 10

    !  ==========  OPTION NUMBER 85: CLOSE     ==========================CLOSE

    8700 continue
    if (ARRAY(1).gt.0.0) goto 8710
    call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
    call ERRGRO (.true.,4)
    goto 10
    8710 continue
    I = INT(ARRAY(1))
    select case(SCHEMA)
    case(SCHEMA_US)
       if (ARRAY(2).gt.0.0) then
          I2 = INT(ARRAY(2))
       else
          I2 = 15
       end if
       if (LKECHO)write(JOSTND,8720) KEYWRD,I,I2
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,60044) KEYWRD,I
    end select
    close (UNIT = I)
    if (SCHEMA_US == SCHEMA) then

       !     RETURN READING TO SPECIFIED UNIT, DEFAULT IS 15 MAIN KEYWORD FILE

       IREAD = I2
    end if
    goto 10

    !  ==========  OPTION NUMBER 86: NOSCREEN  ==========================NOSCREEN

    8800 continue
    LSCRN = .false.
    if (LKECHO)write(JOSTND,8810) KEYWRD
    goto 10

    !  ==========  OPTION NUMBER 87: RRIN      ==========================RRIN

    8900 continue
    if (LKECHO)write(JOSTND,8910) KEYWRD
    goto 10

    !  ==========  OPTION NUMBER 88:  FIXMORT  ==========================FIXMORT

    9000 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
    end if
    LMORT = .true.
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,97,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
    else

       !        SPECIES CODE PROCESSING.

       call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (IS.eq.-999) goto 10
       if (.not.LNOTBK(3))ARRAY(3) = 0.
       if (.not.LNOTBK(4))ARRAY(4) = 0.
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_BC)
          if (.not.LNOTBK(5))ARRAY(5) = 999.
       case(SCHEMA_ON)
          if (.not.LNOTBK(5))ARRAY(5) = 999.*CMtoIN
       end select
       if ((ARRAY(3) .gt.1) .and. (ARRAY(6) .lt.3)) ARRAY(3) = 1.0
       if ((ARRAY(3) .lt.0) .and. (ARRAY(6) .lt.3)) ARRAY(3) = 0.0
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,9030) KEYWRD,IDT,KARD(2)(1:ILEN),&
               &IS,ARRAY(3),ARRAY(4),ARRAY(5),ARRAY(6)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60045) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
               &ARRAY(3),&
               &ARRAY(4)*INtoCM,&
               &ARRAY(5)*INtoCM,&
               &ARRAY(6)
       end select
       if (LNOTBK(7).and.ARRAY(7).gt.0.) then
          if (ARRAY(7) .eq.1) then
             if (LKECHO)write(JOSTND,9032)ARRAY(7)
          else if (ARRAY(7).eq.10) then
             if (LKECHO)write(JOSTND,9033)ARRAY(7)
          else if (ARRAY(7).eq.11) then
             if (LKECHO)write(JOSTND,9034)ARRAY(7)
          else if (ARRAY(7).eq.20) then
             if (LKECHO)write(JOSTND,9035)ARRAY(7)
          else if (ARRAY(7).eq.21) then
             if (LKECHO)write(JOSTND,9036)ARRAY(7)
          else
             write(JOSTND,9037)ARRAY(7)
          end if
       end if
       call OPNEW (KODE,IDT,97,6,ARRAY(2))
       if (KODE.gt.0) goto 10
    end if
    goto 10

    !  ==========  OPTION NUMBER 89: SDIMAX    ==========================SDIMAX

    9100 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(2) = ARRAY(2)/HAtoACR
    end if

    !   SPECIES CODE PROCESSING.

    call SPDECD (1,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    LMORT = .true.
    if (LKECHO)write(JOSTND,9101) KEYWRD

    !   PROCESS MAX SDI IF NON-ZERO VALUE ENTERED.

    if (ARRAY(2) .gt.0.0) then

       !     IF (IS<0) CHANGE ALL SPECIES IN THE GROUP

       if (IS .lt.0) then
          IGRP = -IS
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             SDIDEF(IGSP) = ARRAY(2)
             MAXSDI(IGSP) = 1
             9102 continue
          end do
          ILEN = ISPGRP(-IS,92)
          select case(SCHEMA)
          case(SCHEMA_US,SCHEMA_ON)
             if (LKECHO)write(JOSTND,9108) KARD(1)(1:ILEN),IS,ARRAY(2)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,9108) KARD(1)(1:ILEN),IS,&
                  &ARRAY(2)/ACRtoHA
          end select

          !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

       else if (IS .eq.0) then
          do J = 1,CFG_MAXSP
             SDIDEF(J) = ARRAY(2)
             MAXSDI(J) = 1
             9103 continue
          end do
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LKECHO)write(JOSTND,9104) ARRAY(2)
          case(SCHEMA_BC,SCHEMA_ON)
             if (LKECHO)write(JOSTND,9104) ARRAY(2)/ACRtoHA
          end select

          !     SPECIES CODE IS SPECIFIED (IS>0).

       else
          SDIDEF(IS) = ARRAY(2)
          MAXSDI(IS) = 1
          ILEN = 3
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LKECHO)write(JOSTND,9108) KARD(1)(1:ILEN),IS,ARRAY(2)
          case(SCHEMA_BC,SCHEMA_ON)
             if (LKECHO)write(JOSTND,9108) KARD(1)(1:ILEN),IS,&
                  &ARRAY(2)/ACRtoHA
          end select
       end if
    end if

    !   PROCESS OTHER PARAMETER FIELDS. FIELDS 3 & 4 NO LONGER USED.

    if (LNOTBK(5)) PMSDIL = ARRAY(5)
    if (PMSDIL .lt.10.) PMSDIL = 10.
    if (LNOTBK(6)) PMSDIU = ARRAY(6)
    if (PMSDIU .gt.95.) PMSDIU = 95.

    if (LKECHO)write(JOSTND,9109) PMSDIL,PMSDIU

    !   PROCESS STAGNATION INDICATOR (CENTRAL ROCKIES VARIANT)

    select case (VARACD)

    case ('CR','TT','UT')

       if (LNOTBK(7)) then
          if (IS .lt.0) then
             IGRP = -IS
             IULIM = ISPGRP(IGRP,1)+1
             do IG = 2,IULIM
                IGSP = ISPGRP(IGRP,IG)
                ISTAGF(IGSP) = INT(ARRAY(7))
                9112 continue
             end do
             ILEN = ISPGRP(-IS,92)
             if (LKECHO)write(JOSTND,9117) KARD(1)(1:ILEN),IS,ARRAY(7)
          else if (IS .eq.0) then
             do J = 1,CFG_MAXSP
                ISTAGF(J) = INT(ARRAY(7))
                9115 continue
             end do
             if (LKECHO)write(JOSTND,9116) ARRAY(7)
          else

             !   ONLY ONE SPECIES GETS CHANGED

             ISTAGF(IS) = INT(ARRAY(7))
             ILEN = 3
             if (LKECHO)write(JOSTND,9117) KARD(1)(1:ILEN),IS,ARRAY(7)
          end if
       end if

    case default
       if (LNOTBK(7)) then
          if (LKECHO)write(JOSTND,9120)
       end if

    end select
    goto 10

    !  ==========  OPTION NUMBER 90: DELOTAB   ==========================DELOTAB

    9200 continue
    call INKDELOTAB(JJTAB,LNOTBK,ARRAY,I,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 91: SERLCORR  ==========================SERLCORR

    9300 continue
    if (LNOTBK(1)) BJPHI = ARRAY(1)
    if (LNOTBK(2)) BJTHET = ARRAY(2)
    if (LKECHO)write(JOSTND,9310) KEYWRD,BJPHI,BJTHET
    goto 10

    !  ==========  OPTION NUMBER 92: CUTLIST   ==========================CUTLIST

    9400 continue
    call INKCUTLIST(IDT,LNOTBK,ARRAY,NP,KODE,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 93: RESETAGE  ==========================RESETAGE

    9500 continue
    call INKRESETAGE(IDT,IPRMPT,KEYWRD,ARRAY,KARD,KODE,IRTNCD,LNOTBK,LKECHO,&
         &IKEXIT)
    if (IKEXIT .lt. 0) return
    goto 10

    !  ==========  OPTION NUMBER 94: SITECODE  ==========================SITECODE

    9600 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then

       !   SITE SPECIES IS OBTAINED FROM THE FIRST SITECODE CARD WHICH
       !   CONTAINS A VALUE IN FIELD 1 BETWEEN 1 AND MAXSP, OR CAN BE
       !   SPECIFIED USING FIELD 3.  IF NONE OF THE SITECODE KEYWORDS HAVE A
       !   SITE SPECIES SPECIFIED, THE DEFAULT IN **SITSET** WILL BE USED.
       !   MAKE SURE THAT SITE SPECIES IS SET BEFORE LSITE IS SET TO TRUE.

       !   SPECIES CODE PROCESSING.

       ARRAY(2) = ARRAY(2) * MtoFT
    end if

    !   SITE SPECIES IS OBTAINED FROM THE FIRST SITECODE CARD WHICH
    !   CONTAINS A VALUE IN FIELD 1 BETWEEN 1 AND MAXSP, OR CAN BE
    !   SPECIFIED USING FIELD 3.  IF NONE OF THE SITECODE KEYWORDS HAVE A
    !   SITE SPECIES SPECIFIED, THE DEFAULT IN **SITSET** WILL BE USED.
    !   MAKE SURE THAT SITE SPECIES IS SET BEFORE LSITE IS SET TO TRUE.

    !   SPECIES CODE PROCESSING.

    call SPDECD (1,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    IPSI = 1

    !     IF (IS<0) CHANGE ALL SPECIES IN THE GROUP
    !     IF SITE SPECIES HAS NOT BEEN SET, SET IT TO THE FIRST SPECIES
    !     IN THE GROUP.

    if (IS .lt.0) then
       IGRP = -IS
       IULIM = ISPGRP(IGRP,1)+1
       if (ISISP .eq.0) ISISP = ISPGRP(IGRP,2)
       LSITE = .true.
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          if (LNOTBK(2) .and. ARRAY(2) .gt.5.) SITEAR(IGSP) = ARRAY(2)
          9605 continue
       end do
       ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,9610) KEYWRD,KARD(1)(1:ILEN),IS,ARRAY(2)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,9610) KEYWRD,KARD(1)(1:ILEN),IS,&
               &ARRAY(2)*FTtoM
       end select

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (IS .eq.0) then
       if (LNOTBK(2)) then
          if (ARRAY(2) .le.5.) go to 9617
          do K = 1,CFG_MAXSP
             SITEAR(K) = ARRAY(2)
             9616 continue
          end do
          9617 continue
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LKECHO)write(JOSTND,9618) KEYWRD,ARRAY(2)
          case(SCHEMA_BC,SCHEMA_ON)
             if (LKECHO)write(JOSTND,9618) KEYWRD,ARRAY(2)*FTtoM
          end select
       else
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          goto 10
       end if

       !     SPECIES CODE IS SPECIFIED (IS>0).

    else
       if (ISISP .eq.0) ISISP = IS
       LSITE = .true.

       !   LOAD SITE ARRAY ONLY IF DUNNING CODES NOT BEING USED IE VALUES
       !   GREATER THAN 7. THIS IS NECESSARY SO CALLS TO DUNN WILL SET ALL
       !   SITE INDEX VALUES PROPERLY.

       if (LNOTBK(2) .and. ARRAY(2) .gt.7.) SITEAR(IS) = ARRAY(2)

       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,9610) KEYWRD,KARD(1)(1:ILEN),IS,ARRAY(2)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,9610) KEYWRD,KARD(1)(1:ILEN),IS,&
               &ARRAY(2)*FTtoM
       end select

       !   FIELD 3 INDICATES USE THIS SPECIES FOR SITE SPECIES. LSITE SET ABOVE

       if (LNOTBK(3).and.ARRAY(3).gt.0) then
          ISISP = IS
          if (LKECHO)write(JOSTND,9611)
       end if
    end if

    !     CALL DUNN TO PROCESS ANY DUNNING SITE CODE INFORMATION.

    if (LNOTBK(2) .and. ARRAY(2) .le.7) then

       select case (VARACD)

       case('CA','NC','SO','WS','OC')
          if (LKECHO)write(JOSTND,9620)

       end select
       call DUNN(ARRAY(2))
    end if

    go to 10

    !  ==========  OPTION NUMBER 95:  MISTOE    =========================MISTOE

    9700 continue
    if (LKECHO)write(JOSTND,9710) KEYWRD
    call MISIN (KEYWRD,ARRAY,LNOTBK,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    goto 10

    !  ==========  OPTION NUMBER 96:  CRNMULT ===========================CRNMULT

    9800 continue
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(4) = ARRAY(4)*CMtoIN
       ARRAY(5) = ARRAY(5)*CMtoIN
    end if
    IDT = 1
    if (LNOTBK(1))IDT = IFIX(ARRAY(1))
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,81,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       go to 10
    end if

    !   SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    call OPNEW (KODE,IDT,81,5,ARRAY(2))
    if (KODE.gt.0) goto 10
    if (ARRAY(5) .le.0.0) ARRAY(5) = 99.0
    ILEN = 3
    if (IS.lt.0)ILEN = ISPGRP(-IS,92)
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,9854)KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
            &(ARRAY(J),J = 3,6)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,9854)KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
            &ARRAY(3),&
            &ARRAY(4)*INtoCM,&
            &ARRAY(5)*INtoCM, ARRAY(6)
    end select
    goto 10

    !  ==========  OPTION NUMBER 97   CFVOLEQU  =========================CFVOLEQU

    9900 continue
    select case(SCHEMA)
    case(SCHEMA_US)

       if (LKECHO)write(JOSTND,9902) KEYWRD
       call ERRGRO(.true., 46)
    case(SCHEMA_BC,SCHEMA_ON)

       !     READ COEFFICIENTS FROM 2 SUPPLEMENTAL RECORDS.

       read(IREAD,9901,end = 80) (WK6(I),I = 1,14)
       IRECNT = IRECNT+2
       LCVOLS = .true.

       !   SPECIES CODE PROCESSING.

       call SPDECD (1,ISPC,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (ISPC.eq.-999) go to 10
       ITC = IFIX(ARRAY(2))
       TC = ARRAY(3)

       !     IF (ISPC<0) CHANGE ALL SPECIES IN THE GROUP

       if (ISPC .lt.0) then
          IGRP = -ISPC
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             ICTRAN(IGSP) = ITC
             CTRAN(IGSP) = TC
             do K = 1,7
                J = K+7
                CFVEQS(K,IGSP) = WK6(K)
                CFVEQL(K,IGSP) = WK6(J)
                9904 continue
             end do
             9905 continue
          end do
          ILEN = ISPGRP(-ISPC,92)
          select case(SCHEMA)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,9968) KEYWRD,KARD(1)(1:ILEN),ISPC
          case(SCHEMA_ON)
             if (LKECHO)write(JOSTND,60092) KEYWRD,KARD(1)(1:ILEN),ISPC
          end select

          !     IF (ISPC=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

       else if (ISPC .eq.0) then
          do I = 1,CFG_MAXSP
             ICTRAN(I) = ITC
             CTRAN(I) = TC
             do K = 1,7
                J = K+7
                CFVEQS(K,I) = WK6(K)
                CFVEQL(K,I) = WK6(J)
                9906 continue
             end do
             9907 continue
          end do
          if (LKECHO)write(JOSTND,9908) KEYWRD

          !     SPECIES CODE IS SPECIFIED (ISPC>0).

       else
          ICTRAN(ISPC) = ITC
          CTRAN(ISPC) = TC
          do K = 1,7
             J = K+7
             CFVEQS(K,ISPC) = WK6(K)
             CFVEQL(K,ISPC) = WK6(J)
             9915 continue
          end do
          ILEN = 3
          if (LKECHO)write(JOSTND,9918) KEYWRD,KARD(1)(1:ILEN),ISPC
       end if

       if (LKECHO)write(JOSTND,9925) ITC,TC,(WK6(I),I = 1,14)
    end select

    !     READ COEFFICIENTS FROM 2 SUPPLEMENTAL RECORDS.

    !       READ(IREAD,9901,END=80) (WK6(I),I=1,14)
    !  9901 FORMAT(7F10.0/7F10.0)
    !       IRECNT=IRECNT+2
    !       LCVOLS=.TRUE.
    ! C
    ! C   SPECIES CODE PROCESSING.
    ! C
    !       CALL SPDECD (1,ISPC,NSP(1,1),JOSTND,IRECNT,KEYWRD,
    !      &             ARRAY,KARD)
    !       IF(ISPC.EQ.-999) GO TO 10
    !       ITC=IFIX(ARRAY(2))
    !       TC=ARRAY(3)
    ! C----------
    ! C     IF (ISPC<0) CHANGE ALL SPECIES IN THE GROUP
    ! C----------
    !       IF(ISPC .LT. 0) THEN
    !         IGRP = -ISPC
    !         IULIM = ISPGRP(IGRP,1)+1
    !         DO 9905 IG=2,IULIM
    !         IGSP = ISPGRP(IGRP,IG)
    !         ICTRAN(IGSP)=ITC
    !         CTRAN(IGSP)=TC
    !         DO 9904 K=1,7
    !         J=K+7
    !         CFVEQS(K,IGSP)=WK6(K)
    !         CFVEQL(K,IGSP)=WK6(J)
    !  9904   CONTINUE
    !  9905   CONTINUE
    !         ILEN=ISPGRP(-ISPC,92)
    !         IF(LKECHO)WRITE(JOSTND,9968) KEYWRD,KARD(1)(1:ILEN),ISPC
    ! C----------
    ! C     IF (ISPC=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:
    ! C----------
    !       ELSEIF(ISPC .EQ. 0) THEN
    !         DO 9907 I=1,MAXSP
    !         ICTRAN(I)=ITC
    !         CTRAN(I)=TC
    !         DO 9906 K=1,7
    !         J=K+7
    !         CFVEQS(K,I)=WK6(K)
    !         CFVEQL(K,I)=WK6(J)
    !  9906   CONTINUE
    !  9907   CONTINUE
    !         IF(LKECHO)WRITE(JOSTND,9908) KEYWRD
    !  9908   FORMAT(/A8,T12,'DEFAULT COEFFICIENTS FOR CUBIC FOOT VOLUME'/
    !      &              T12,'EQUATIONS REPLACED FOR ALL SPECIES.')
    ! C----------
    ! C     SPECIES CODE IS SPECIFIED (ISPC>0).
    ! C----------
    !       ELSE
    !         ICTRAN(ISPC)=ITC
    !         CTRAN(ISPC)=TC
    !         DO 9915 K=1,7
    !         J=K+7
    !         CFVEQS(K,ISPC)=WK6(K)
    !         CFVEQL(K,ISPC)=WK6(J)
    !  9915   CONTINUE
    !         ILEN=3
    !         IF(LKECHO)WRITE(JOSTND,9918) KEYWRD,KARD(1)(1:ILEN),ISPC
    !  9918   FORMAT(/A8,T12,'DEFAULT COEFFICIENTS FOR CUBIC FOOT VOLUME'/
    !      &    T12,'EQUATIONS REPLACED FOR SPECIES= ',A,' (CODE= ',I3,').' )
    !       ENDIF
    ! C
    !       IF(LKECHO)WRITE(JOSTND,9925) ITC,TC,(WK6(I),I=1,14)
    !  9925 FORMAT(T12,'TRANSITION SIZE CODE = ',I4,';   TRANSITION SIZE = ',
    !      &  F10.2/T12,'COEFFICIENTS FOR TREE THAT IS SMALLER THAN',
    !      &  ' TRANSITION SIZE:'/T12,7F12.5/
    !      &        T12,'COEFFICIENTS FOR TREE THAT IS LARGER THAN',
    !      &  ' TRANSITION SIZE:'/T12,7F12.5)
    go to 10

    !  ==========  OPTION NUMBER 98: BFVOLEQU   =========================BFVOLEQU

    9950 continue
    select case(SCHEMA)
    case(SCHEMA_US)

       if (LKECHO)write(JOSTND,9951) KEYWRD
       call ERRGRO(.true., 45)
    case(SCHEMA_BC,SCHEMA_ON)

       !     READ COEFFICIENTS FROM 2 SUPPLEMENTAL RECORDS.

       read(IREAD,9901,end = 80) (WK6(I),I = 1,14)
       IRECNT = IRECNT+2
       LBVOLS = .true.

       !   SPECIES CODE PROCESSING.

       call SPDECD (1,ISPC,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (ISPC.eq.-999) go to 10
       ITB = IFIX(ARRAY(2))
       TB = ARRAY(3)

       !     IF (ISPC<0) CHANGE ALL SPECIES IN THE GROUP

       if (ISPC .lt.0) then
          IGRP = -ISPC
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             IBTRAN(IGSP) = ITB
             BTRAN(IGSP) = TB
             do K = 1,7
                J = K+7
                BFVEQS(K,IGSP) = WK6(K)
                BFVEQL(K,IGSP) = WK6(J)
                9954 continue
             end do
             9955 continue
          end do
          ILEN = ISPGRP(-ISPC,92)
          select case(SCHEMA)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,9968) KEYWRD,KARD(1)(1:ILEN),ISPC
          case(SCHEMA_ON)
             if (LKECHO)write(JOSTND,60092) KEYWRD,KARD(1)(1:ILEN),ISPC
          end select

          !     IF (ISPC=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

       else if (ISPC .eq.0) then
          do I = 1,CFG_MAXSP
             IBTRAN(I) = ITB
             BTRAN(I) = TB
             do K = 1,7
                J = K+7
                BFVEQS(K,I) = WK6(K)
                BFVEQL(K,I) = WK6(J)
                9956 continue
             end do
             9957 continue
          end do
          select case(SCHEMA)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,9958) KEYWRD
          case(SCHEMA_ON)
             if (LKECHO)write(JOSTND,60091) KEYWRD
          end select

          !     SPECIES CODE IS SPECIFIED (ISPC>0).

       else
          IBTRAN(ISPC) = ITB
          BTRAN(ISPC) = TB
          do K = 1,7
             J = K+7
             BFVEQS(K,ISPC) = WK6(K)
             BFVEQL(K,ISPC) = WK6(J)
             9965 continue
          end do
          ILEN = 3
          select case(SCHEMA)
          case(SCHEMA_BC)
             if (LKECHO)write(JOSTND,9968) KEYWRD,KARD(1)(1:ILEN),ISPC
          case(SCHEMA_ON)
             if (LKECHO)write(JOSTND,60092) KEYWRD,KARD(1)(1:ILEN),ISPC
          end select
       end if

       if (LKECHO)write(JOSTND,9972) ITB,TB,(WK6(I),I = 1,14)
    end select
    ! C
    ! C     READ COEFFICIENTS FROM 2 SUPPLEMENTAL RECORDS.
    ! C
    !       READ(IREAD,9901,END=80) (WK6(I),I=1,14)
    !       IRECNT=IRECNT+2
    !       LBVOLS=.TRUE.
    ! C
    ! C   SPECIES CODE PROCESSING.
    ! C
    !       CALL SPDECD (1,ISPC,NSP(1,1),JOSTND,IRECNT,KEYWRD,
    !      &             ARRAY,KARD)
    !       IF(ISPC.EQ.-999) GO TO 10
    !       ITB=IFIX(ARRAY(2))
    !       TB=ARRAY(3)
    ! C----------
    ! C     IF (ISPC<0) CHANGE ALL SPECIES IN THE GROUP
    ! C----------
    !       IF(ISPC .LT. 0) THEN
    !         IGRP = -ISPC
    !         IULIM = ISPGRP(IGRP,1)+1
    !         DO 9955 IG=2,IULIM
    !         IGSP = ISPGRP(IGRP,IG)
    !         IBTRAN(IGSP)=ITB
    !         BTRAN(IGSP)=TB
    !         DO 9954 K=1,7
    !         J=K+7
    !         BFVEQS(K,IGSP)=WK6(K)
    !         BFVEQL(K,IGSP)=WK6(J)
    !  9954   CONTINUE
    !  9955   CONTINUE
    !         ILEN=ISPGRP(-ISPC,92)
    !         IF(LKECHO)WRITE(JOSTND,9968) KEYWRD,KARD(1)(1:ILEN),ISPC
    ! C----------
    ! C     IF (ISPC=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:
    ! C----------
    !       ELSEIF(ISPC .EQ. 0) THEN
    !         DO 9957 I=1,MAXSP
    !         IBTRAN(I)=ITB
    !         BTRAN(I)=TB
    !         DO 9956 K=1,7
    !         J=K+7
    !         BFVEQS(K,I)=WK6(K)
    !         BFVEQL(K,I)=WK6(J)
    !  9956   CONTINUE
    !  9957   CONTINUE
    !         IF(LKECHO)WRITE(JOSTND,9958) KEYWRD
    !  9958   FORMAT(/A8,T12,'DEFAULT COEFFICIENTS FOR BOARD FOOT VOLUME'/
    !      &              T12,'EQUATIONS REPLACED FOR ALL SPECIES.')
    ! C----------
    ! C     SPECIES CODE IS SPECIFIED (ISPC>0).
    ! C----------
    !       ELSE
    !         IBTRAN(ISPC)=ITB
    !         BTRAN(ISPC)=TB
    !         DO 9965 K=1,7
    !         J=K+7
    !         BFVEQS(K,ISPC)=WK6(K)
    !         BFVEQL(K,ISPC)=WK6(J)
    !  9965   CONTINUE
    !         ILEN=3
    !         IF(LKECHO)WRITE(JOSTND,9968) KEYWRD,KARD(1)(1:ILEN),ISPC
    !  9968   FORMAT(/A8,T12,'DEFAULT COEFFICIENTS FOR BOARD FOOT VOLUME'/
    !      &    T12,'EQUATIONS REPLACED FOR SPECIES= ',A,' (CODE= ',I3,').' )
    !       ENDIF
    ! C
    !       IF(LKECHO)WRITE(JOSTND,9972) ITB,TB,(WK6(I),I=1,14)
    !  9972 FORMAT(T12,'TRANSITION SIZE CODE = ',I4,';   TRANSITION SIZE = ',
    !      &  F10.2/T12,'COEFFICIENTS FOR TREE THAT IS SMALLER THAN',

    !      &  ' TRANSITION SIZE:'/T12,7F12.5/
    !      &        T12,'COEFFICIENTS FOR TREE THAT IS LARGER THAN',
    !      &  ' TRANSITION SIZE:'/T12,7F12.5)
    go to 10

    !  ==========  OPTION NUMBER 99: ANIN      ==========================ANIN

    9975 continue
    if (LKECHO)write(JOSTND,9977) KEYWRD
    goto 10

    !  ==========  OPTION NUMBER 100: DFB      ==========================DFB

    9985 continue
    if (LKECHO)write(JOSTND,9987) KEYWRD
    call DFBIN (KEYWRD,ARRAY,LNOTBK,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 101: RDIN     ==========================RDIN

    9995 continue
    if (LKECHO)write(JOSTND,9997) KEYWRD
    call RDIN (KEYWRD,ARRAY,LNOTBK,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 102: MANAGED  ==========================MANAGED

    10000 continue
    call INKMANAGED(IDT,LNOTBK,ARRAY,KODE,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 103: YARDLOSS  =========================YARDLOSS

    10100 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,203,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if

    !     PROPORTION OF HARVEST NOT REMOVED FROM STAND

    X = 0.
    if (LNOTBK(2)) then
       X = AMAX1(0.,ARRAY(2))
       X = AMIN1(1.,X)
    end if
    ARRAY(2) = X

    !     PROPORTION OF NON-REMOVED HARVEST THAT IS DOWN

    X = 0.
    if (LNOTBK(3)) then
       X = AMAX1(0.,ARRAY(3))
       X = AMIN1(1.,X)
    end if
    ARRAY(3) = X

    !     PROPORTION OF HARVESTED CROWNS LEFT IN STAND

    X = 1.
    if (LNOTBK(4)) then
       X = AMAX1(0.,ARRAY(4))
       X = AMIN1(1.,X)
    end if
    ARRAY(4) = X

    call OPNEW(KODE,IDT,203,3,ARRAY(2))
    if (KODE .gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,10110) KEYWRD,IDT,ARRAY(2),ARRAY(3),&
            &ARRAY(4)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,60046) KEYWRD,IDT,ARRAY(2),ARRAY(3),&
            &ARRAY(4)
    end select
    goto 10

    !  ==========  OPTION NUMBER 104: FMIN      =========================FMIN

    10200 continue
    if (LKECHO)write(JOSTND,10210) KEYWRD
    call FMIN (1,NSP,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    goto 10

    !  ==========  OPTION NUMBER 105: STRCLASS  =========================STRCLASS

    10300 continue
    call KSSTAG (JOSTND,KEYWRD,LNOTBK,ARRAY,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 106: MODTYPE   =========================MODTYPE

    10400 continue
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)

       !  VALUES ARE STORED AND THEN DIGESTED IN SITSET.
       !  CENTRAL ROCKIES AND ORGANON VARIANTS, USE MODEL TYPE (FIELD 1).
       !  FIELD 2 IS NOT USED.
       !  ALL VARIANTS HAVE FOREST TYPE (FIELD 3) AVAILABLE, BUT MAY HAVE NO EFFECT.

       select case (VARACD)

       case ('CR')
          if (LNOTBK(1)) IMODTY = IFIX(ARRAY(1))
          if (LKECHO)write(JOSTND,10430) KEYWRD,IMODTY
          if (LKECHO)write(JOSTND,10450)

       case default
          continue
       end select

       if (LNOTBK(3)) IFORTP = IFIX(ARRAY(3))
       if (IFORTP .gt.999) then

          !  THE LAST 3 CHARACTERS INDICATE THE FOREST TYPE AND THE FIRST
          !  CHARACTER INDICATES THAT THE USER SET THE FOREST TYPE TO BE
          !  CONSTANT FOR ALL CYCLES.  THE FIELD 3 INPUT IS DECODED
          !  AND LFLAGV IS SET TO TRUE TO INDICATE CONSTANT FOREST TYPE

          XTMP = FLOAT(IFORTP)
          XTMP = XTMP/1000. + 0.00001
          IXTMP = INT(XTMP)
          IFORTP = INT((XTMP-real(IXTMP))*1000.)
          LFLAGV = .true.
       end if

       !  CALL FORTYP TO CHECK FOR VALID USER INPUT OF IFORTP VALUE

       DUM1 = 0.
       IXF = 1
       call FORTYP(IXF,DUM1)

       if (LKECHO)write(JOSTND,10455) KEYWRD,IFORTP
    case(SCHEMA_ON)

       !  VALUES ARE STORED AND THEN DIGESTED IN SITSET

       !  FOR CENTRAL ROCKIES VARIANT, ONLY DEAL WITH MODEL TYPE
       !  OTHER PARAMETERS HAVE NO EFFECT.

       select case (VARACD)

       case ('CR','OC','OP')
          if (LNOTBK(1)) IMODTY = IFIX(ARRAY(1))
          if (LKECHO)write(JOSTND,10430) KEYWRD,IMODTY
          if (LNOTBK(2) .or. LNOTBK(3)) then
             if (LKECHO)write(JOSTND,10440)
          end if
          if (LKECHO)write(JOSTND,10450)

       case default
          if (LNOTBK(3)) IFORTP = IFIX(ARRAY(3))
          if (IFORTP .gt.999) then

             !  THE LAST 3 CHARACTERS INDICATE THE FOREST TYPE AND THE FIRST
             !  CHARACTER INDICATES THAT THE USER SET THE FOREST TYPE TO BE
             !  CONSTANT FOR ALL CYCLES.  THE FIELD 3 INPUT IS DECODED
             !  AND LFLAGV IS SET TO TRUE TO INDICATE CONSTANT FOREST TYPE

             XTMP = FLOAT(IFORTP)
             XTMP = XTMP/1000. + 0.00001
             IXTMP = INT(XTMP)
             IFORTP = INT((XTMP-real(IXTMP))*1000.)
             LFLAGV = .true.
          end if

          !  CALL FORTYP TO CHECK FOR VALID USER INPUT OF IFORTP VALUE

          DUM1 = 0.
          IXF = 1
          call FORTYP(IXF,DUM1)

          if (LKECHO)write(JOSTND,10455) KEYWRD,IFORTP
          if (LKECHO)write(JOSTND,10440)

       end select
    end select

    go to 10

    !  ==========  OPTION NUMBER 107: FVSSTAND  =========================FVSSTAND

    10500 continue
    call INKFVSSTAND(IDT,LNOTBK,ARRAY,NP,KODE,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 108: PRUNE   ===========================PRUNE

    10600 continue
    IDT = 1
    if (LNOTBK(1))IDT = IFIX(ARRAY(1))
    if (ARRAY(2) .le.0.) ARRAY(2) = 2.
    if (ARRAY(4) .le.0.) ARRAY(4) = 0.5
    if (ARRAY(4) .gt.1.) ARRAY(4) = 1.
    if (ARRAY(7) .le.0.) ARRAY(7) = 99.0
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(3) = ARRAY(3) * MtoFT
       ARRAY(6) = ARRAY(6) * CMtoIN
       ARRAY(7) = ARRAY(7) * CMtoIN
    end if
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,249,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       go to 10
    end if

    !   SPECIES CODE PROCESSING.

    call SPDECD (5,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    call OPNEW (KODE,IDT,249,6,ARRAY(2))
    if (KODE.gt.0) go to 10
    ILEN = 3
    if (IS.lt.0)ILEN = ISPGRP(-IS,92)
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,10605)KEYWRD,IDT,(ARRAY(J),J = 2,4),&
            &KARD(5)(1:ILEN),IS,(ARRAY(J),J = 6,7)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,60047)KEYWRD,IDT,(ARRAY(J),J = 2,4),&
            &KARD(5)(1:ILEN),IS,(ARRAY(J),J = 6,7)
    end select
    goto 10

    !  ==========  OPTION NUMBER 109: SVS   =============================SVS

    10900 continue
    call SVKEY (KEYWRD,LNOTBK,ARRAY)
    goto 10

    !  ==========  OPTION NUMBER 110:  FIXDG   ==========================FIXDG

    11000 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(4) = ARRAY(4) * CMtoIN
       ARRAY(5) = ARRAY(5) * CMtoIN
    end if
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,98,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
    else

       !        SPECIES CODE PROCESSING.

       call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (IS.eq.-999) goto 10
       if (.not.LNOTBK(3))ARRAY(3) = 1.
       if (.not.LNOTBK(4))ARRAY(4) = 0.
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_BC)
          if (.not.LNOTBK(5))ARRAY(5) = 999.
       case(SCHEMA_ON)
          if (.not.LNOTBK(5))ARRAY(5) = 999.*CMtoIN
       end select
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,11030) KEYWRD,IDT,KARD(2)(1:ILEN),&
               &IS,ARRAY(3),ARRAY(4),ARRAY(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60048) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
               &ARRAY(3),&
               &ARRAY(4)*INtoCM,&
               &ARRAY(5)*INtoCM
       end select
       call OPNEW (KODE,IDT,98,4,ARRAY(2))
       if (KODE.gt.0) goto 10
    end if
    goto 10

    !  ==========  OPTION NUMBER 111:  FIXHTG  ==========================FIXHTG

    11100 continue
    IDT = 1
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       ARRAY(4) = ARRAY(4) * CMtoIN
       ARRAY(5) = ARRAY(5) * CMtoIN
    end if
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,99,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
    else

       !        SPECIES CODE PROCESSING.

       call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
            &ARRAY,KARD)
       if (IS.eq.-999) goto 10
       if (.not.LNOTBK(3))ARRAY(3) = 1.
       if (.not.LNOTBK(4))ARRAY(4) = 0.
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_BC)
          if (.not.LNOTBK(5))ARRAY(5) = 999.
       case(SCHEMA_ON)
          if (.not.LNOTBK(5))ARRAY(5) = 999.*CMtoIN
       end select
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,11130) KEYWRD,IDT,KARD(2)(1:ILEN),&
               &IS,ARRAY(3),ARRAY(4),ARRAY(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60049) KEYWRD,IDT,KARD(2)(1:ILEN),IS,&
               &ARRAY(3),&
               &ARRAY(4)*INtoCM,&
               &ARRAY(5)*INtoCM
       end select
       call OPNEW (KODE,IDT,99,4,ARRAY(2))
       if (KODE.gt.0) goto 10
    end if
    goto 10

    !  ==========  OPTION NUMBER 112: THINSDI  ==========================THINSDI

    11200 continue
    ICFLAG = 230
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 11210
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    11210 continue
    if (LNOTBK(2)) then
       PRMS(1) = ARRAY(2)
    else

       !        REQUIRED RESIDUAL IS MISSING.

       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(2) = EFF
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)

    !   SPECIES CODE PROCESSING.

    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    PRMS(3) = IS
    PRMS(4) = 0.0
    if (LNOTBK(5)) PRMS(4) = ARRAY(5)
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       PRMS(5) = 999.0
    case(SCHEMA_ON)
       PRMS(5) = 999.0*CMtoIN
    end select
    if (LNOTBK(6)) PRMS(5) = ARRAY(6)
    if (PRMS(5) .le. PRMS(4)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       PRMS(4) = PRMS(4) * CMtoIN
       PRMS(5) = PRMS(5) * CMtoIN
    end if
    PRMS(6) = 0.
    if (LNOTBK(7)) PRMS(6) = ARRAY(7)
    if (PRMS(6).eq.0..and. PRMS(2).gt.0.)PRMS(2) = 0.
    call OPNEW (KODE,IDT,ICFLAG,6,PRMS)
    if (KODE.gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_ON)
       if (LKECHO)write(JOSTND,11220) KEYWRD,IDT,PRMS(1)
    case(SCHEMA_BC)
       if (LKECHO)write(JOSTND,60050) KEYWRD,IDT,PRMS(1)
    end select
    if (PRMS(2).eq.0.) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,11221)KARD(4)(1:ILEN),IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60051)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60052)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    else
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,11222)PRMS(2),KARD(4)(1:ILEN),&
               &IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60053)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60054)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    end if
    if (PRMS(6) .eq.0) then
       if (LKECHO)write(JOSTND,11223)
    else if (PRMS(6) .eq.1) then
       if (LKECHO)write(JOSTND,11224)
    else
       if (LKECHO)write(JOSTND,11225)
    end if
    goto 10

    !  ==========  OPTION NUMBER 113: LOCATE  ============================LOCATE

    11300 continue
    if (LNOTBK(1)) TLAT = ARRAY(1)
    if (LNOTBK(2)) TLONG = ARRAY(2)
    if (LNOTBK(3)) ISTATE = IFIX(ARRAY(3))
    if (LNOTBK(4)) ICNTY = IFIX(ARRAY(4))
    if (LKECHO)write(JOSTND,11310) KEYWRD,TLAT,TLONG,ISTATE,ICNTY
    goto 10

    !  ==========  OPTION NUMBER 114: available =======================available

    11400 continue
    if (SCHEMA_ON == SCHEMA) then
       if (LKECHO)write(JOSTND,11410) KEYWRD
       call BGCIN (KEYWRD,ARRAY,LNOTBK,LKECHO)
    end if

    !     PROCESS OPTION 114 CODE HERE.
    !     BGCIN KEYWORD WAS HERE AND INITIATED CALL TO SUBROUTINE BGCIN.
    !     BGC EXTENSION HAS BEEN RETIRED.

    goto 10

    !  ==========  OPTION NUMBER 115: THINCC  ===========================THINCC

    11500 continue
    ICFLAG = 231
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 11510
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    11510 continue
    if (LNOTBK(2)) then
       PRMS(1) = ARRAY(2)
    else

       !        REQUIRED RESIDUAL IS MISSING.

       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(2) = EFF
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)

    !   SPECIES CODE PROCESSING.

    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    PRMS(3) = IS
    PRMS(4) = 0.0
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)
       PRMS(5) = 999.0
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)
    case(SCHEMA_BC)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)*CMtoIN
       PRMS(5) = 999.0
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)*CMtoIN
    case(SCHEMA_ON)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)*CMtoIN
       PRMS(5) = 999.0*CMtoIN
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)*CMtoIN
    end select
    if (PRMS(5) .le. PRMS(4)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if
    PRMS(6) = 0.
    if (LNOTBK(7)) PRMS(6) = ARRAY(7)
    if (PRMS(6).eq.0..and. PRMS(2).gt.0.)PRMS(2) = 0.
    call OPNEW (KODE,IDT,ICFLAG,6,PRMS)
    if (KODE.gt.0) goto 10
    if (LKECHO)write(JOSTND,11520) KEYWRD,IDT,PRMS(1)
    if (PRMS(2).eq.0.) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,11521)KARD(4)(1:ILEN),IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60055)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    else
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,11522)PRMS(2),KARD(4)(1:ILEN),&
               &IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60056)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    end if
    if (PRMS(6) .eq.0) then
       if (LKECHO)write(JOSTND,11523)
    else if (PRMS(6) .eq.1) then
       if (LKECHO)write(JOSTND,11524)
    else
       if (LKECHO)write(JOSTND,11525)
    end if
    goto 10

    !  ==========  OPTION NUMBER 116: ECON    ============================ECON

    11600 continue
    if (LKECHO)write(JOSTND,11610) KEYWRD
    call ECIN(IRECNT,IREAD,JOSTND,NSP,ICYC,LKECHO,ISPGRP)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    goto 10

    !  ==========  OPTION NUMBER 117: DATABASE ============================DATABASE

    11700 continue
    if (LKECHO)write(JOSTND,11710) KEYWRD
    call DBSIN (KEYWRD,ARRAY,ISDSP,SDLO,SDHI,LNOTBK,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    goto 10

    !  ==========  OPTION NUMBER 118: available  =========================available

    11800 continue

    !     PROCESS OPTION 118 CODE HERE. PREVIOUS OPTION WAS AN ACTIVITY AND USED
    !     ACTIVITY CODE 100.

    goto 10

    !  ==========  OPTION NUMBER 119: DEFECT  =========================DEFECT

    11900 continue

    !     READ COEFFICIENTS FROM A SUPPLEMENTAL RECORD.

    read(IREAD,1905,end = 80) (WK6(I),I = 1,8)
    IRECNT = IRECNT+1

    !     DETERMINE THE TYPE OF DEFALUT FACTOR SPECIFIED: 0 OR BLANK FOR
    !     BOTH TYPES, 1 FOR WEST CUBIC OR EAST PULPWOOD, 2 FOR WEST BOARDS
    !     OR EAST SAWTIMBER.

    IDTYPE = 0
    if (SCHEMA_US == SCHEMA) then
       I = 0
    end if
    if (LNOTBK(1) .and. ARRAY(1).eq.1.) then
       IDTYPE = 1
       LCVOLS = .true.
    else if (LNOTBK(1) .and. ARRAY(1).eq.2.) then
       IDTYPE = 2
       LBVOLS = .true.
    else if (LNOTBK(1) .and. (ARRAY(1).gt.2..or. ARRAY(1).lt.0.)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
       go to 10
    else
       LCVOLS = .true.
       LBVOLS = .true.
    end if
    if (LNOTBK(3) .and. ARRAY(3).gt.0.)IGNDEF = 1

    !     SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10

    !     IF (IS<0) CHANGE ALL SPECIES IN THE GROUP

    if (IS .lt.0) then
       IGRP = -IS
       IULIM = ISPGRP(IGRP,1)+1
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
             select case(SCHEMA)
             case(SCHEMA_US)
                if (LFIANVB) then
                   if (I.lt.1)call ERRGRO(.true.,50)
                   I = I+1
                else
                   CFDEFT(2,IGSP) = WK6(1)
                   CFDEFT(3,IGSP) = WK6(2)
                   CFDEFT(4,IGSP) = WK6(3)
                   CFDEFT(5,IGSP) = WK6(4)
                   CFDEFT(6,IGSP) = WK6(5)
                   CFDEFT(7,IGSP) = WK6(6)
                   CFDEFT(8,IGSP) = WK6(7)
                   CFDEFT(9,IGSP) = WK6(8)
                end if
             case(SCHEMA_BC,SCHEMA_ON)
                CFDEFT(2,IGSP) = WK6(1)
                CFDEFT(3,IGSP) = WK6(2)
                CFDEFT(4,IGSP) = WK6(3)
                CFDEFT(5,IGSP) = WK6(4)
                CFDEFT(6,IGSP) = WK6(5)
                CFDEFT(7,IGSP) = WK6(6)
                CFDEFT(8,IGSP) = WK6(7)
                CFDEFT(9,IGSP) = WK6(8)
             end select
          end if
          if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
             BFDEFT(2,IGSP) = WK6(1)
             BFDEFT(3,IGSP) = WK6(2)
             BFDEFT(4,IGSP) = WK6(3)
             BFDEFT(5,IGSP) = WK6(4)
             BFDEFT(6,IGSP) = WK6(5)
             BFDEFT(7,IGSP) = WK6(6)
             BFDEFT(8,IGSP) = WK6(7)
             BFDEFT(9,IGSP) = WK6(8)
          end if
          11901 continue
       end do
       ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)

          select case (VARACD)

          case ('CS','LS','NE','SN')
             if (LKECHO) then
                if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                   if (LFIANVB) then
                      write(JOSTND,11940)KEYWRD
                   else
                      write(JOSTND,11932) KEYWRD,KARD(2)(1:ILEN),&
                           &IS,(WK6(I),I = 1,8)
                   end if
                end if
                if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                   if (LFIANVB) then
                      write(JOSTND,11941)KEYWRD
                   else
                      write(JOSTND,11933) KEYWRD,KARD(2)(1:ILEN),&
                           &IS,(WK6(I),I = 1,8)
                   end if
                end if
             end if

          case default
             if (LKECHO) then
                if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                   if (LFIANVB) then
                      write(JOSTND,11940)KEYWRD
                   else
                      write(JOSTND,11934) KEYWRD,KARD(2)(1:ILEN),&
                           &IS,(WK6(I),I = 1,8)
                   end if
                end if
                if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                   write(JOSTND,11935) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                end if
             end if

          end select
       case(SCHEMA_BC,SCHEMA_ON)

          select case (VARACD)

          case ('CS','LS','NE','SN','ON')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60064) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   if (LKECHO)write(JOSTND,60065) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                case(SCHEMA_ON)
                   if (LKECHO)write(JOSTND,60066) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                end select
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   if (LKECHO)write(JOSTND,60067) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                case(SCHEMA_ON)
                   if (LKECHO)write(JOSTND,60068) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                end select
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                select case(SCHEMA)
                case(SCHEMA_BC)
                   if (LKECHO)write(JOSTND,60069) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                case(SCHEMA_ON)
                   if (LKECHO)write(JOSTND,60070) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                end select
             end if

          end select
       end select

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (IS .eq.0) then
       do IS = 1,CFG_MAXSP
          if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
             select case(SCHEMA)
             case(SCHEMA_US)
                if (LFIANVB) then
                   if (I.lt.1) call ERRGRO(.true.,50)
                   I = I + 1
                else
                   CFDEFT(2,IS) = WK6(1)
                   CFDEFT(3,IS) = WK6(2)
                   CFDEFT(4,IS) = WK6(3)
                   CFDEFT(5,IS) = WK6(4)
                   CFDEFT(6,IS) = WK6(5)
                   CFDEFT(7,IS) = WK6(6)
                   CFDEFT(8,IS) = WK6(7)
                   CFDEFT(9,IS) = WK6(8)
                end if
             case(SCHEMA_BC,SCHEMA_ON)
                CFDEFT(2,IS) = WK6(1)
                CFDEFT(3,IS) = WK6(2)
                CFDEFT(4,IS) = WK6(3)
                CFDEFT(5,IS) = WK6(4)
                CFDEFT(6,IS) = WK6(5)
                CFDEFT(7,IS) = WK6(6)
                CFDEFT(8,IS) = WK6(7)
                CFDEFT(9,IS) = WK6(8)
             end select
          end if
          if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
             BFDEFT(2,IS) = WK6(1)
             BFDEFT(3,IS) = WK6(2)
             BFDEFT(4,IS) = WK6(3)
             BFDEFT(5,IS) = WK6(4)
             BFDEFT(6,IS) = WK6(5)
             BFDEFT(7,IS) = WK6(6)
             BFDEFT(8,IS) = WK6(7)
             BFDEFT(9,IS) = WK6(8)
          end if
          11910 continue
       end do
       select case(SCHEMA)
       case(SCHEMA_US)

          select case (VARACD)

          case ('CS','LS','NE','SN')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1.and. LKECHO) then
                if (LFIANVB) then
                   write(JOSTND,11940)KEYWRD
                else
                   write(JOSTND,11912) KEYWRD,(WK6(I),I = 1,8)
                   if (IGNDEF.gt.0)write(JOSTND,11909)
                end if
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2.and. LKECHO) then
                if (LFIANVB) then
                   write(JOSTND,11941)KEYWRD
                else
                   write(JOSTND,11913) KEYWRD,(WK6(I),I = 1,8)
                   if (IGNDEF.gt.0)write(JOSTND,11909)
                end if
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1.and. LKECHO) then
                if (LFIANVB) then
                   write(JOSTND,11940)KEYWRD
                else
                   write(JOSTND,11920) KEYWRD,(WK6(I),I = 1,8)
                   if (IGNDEF.gt.0)write(JOSTND,11909)
                end if
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2.and. LKECHO) then
                write(JOSTND,11921) KEYWRD,(WK6(I),I = 1,8)
                if (IGNDEF.gt.0)write(JOSTND,11909)
             end if

          end select
       case(SCHEMA_BC)

          select case (VARACD)

          case ('CS','LS','NE','SN','ON')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60058) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60059) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60060) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60062) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          end select
       case(SCHEMA_ON)

          select case (VARACD)

          case ('CS','LS','NE','SN')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60058) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60059) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          case ('ON')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,11930) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,11931) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60061) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60063) KEYWRD,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          end select
       end select

       !     SPECIES CODE IS SPECIFIED (IS > 0).

    else
       if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
          select case(SCHEMA)
          case(SCHEMA_US)
             if (LFIANVB) then
                if (I.lt.1) call ERRGRO(.true.,50)
                I = I + 1
             else
                CFDEFT(2,IS) = WK6(1)
                CFDEFT(3,IS) = WK6(2)
                CFDEFT(4,IS) = WK6(3)
                CFDEFT(5,IS) = WK6(4)
                CFDEFT(6,IS) = WK6(5)
                CFDEFT(7,IS) = WK6(6)
                CFDEFT(8,IS) = WK6(7)
                CFDEFT(9,IS) = WK6(8)
             end if
          case(SCHEMA_BC,SCHEMA_ON)
             CFDEFT(2,IS) = WK6(1)
             CFDEFT(3,IS) = WK6(2)
             CFDEFT(4,IS) = WK6(3)
             CFDEFT(5,IS) = WK6(4)
             CFDEFT(6,IS) = WK6(5)
             CFDEFT(7,IS) = WK6(6)
             CFDEFT(8,IS) = WK6(7)
             CFDEFT(9,IS) = WK6(8)
          end select
       end if
       if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
          BFDEFT(2,IS) = WK6(1)
          BFDEFT(3,IS) = WK6(2)
          BFDEFT(4,IS) = WK6(3)
          BFDEFT(5,IS) = WK6(4)
          BFDEFT(6,IS) = WK6(5)
          BFDEFT(7,IS) = WK6(6)
          BFDEFT(8,IS) = WK6(7)
          BFDEFT(9,IS) = WK6(8)
       end if
       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)

          select case (VARACD)

          case ('CS','LS','NE','SN')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1.and. LKECHO) then
                if (LFIANVB) then
                   write(JOSTND,11940)
                else
                   write(JOSTND,11932) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                   if (IGNDEF.gt.0)write(JOSTND,11909)
                end if
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2.and. LKECHO) then
                if (LFIANVB .and. IDTYPE.eq.0) then
                   write(JOSTND,11941)
                else
                   write(JOSTND,11933) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                   if (IGNDEF.gt.0)write(JOSTND,11909)
                end if
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1.and. LKECHO) then
                if (LFIANVB) then
                   write(JOSTND,11940)
                else
                   write(JOSTND,11934) KEYWRD,KARD(2)(1:ILEN),&
                        &IS,(WK6(I),I = 1,8)
                   if (IGNDEF.gt.0)write(JOSTND,11909)
                end if
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                write(JOSTND,11935) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (IGNDEF.gt.0)write(JOSTND,11909)
             end if

          end select
       case(SCHEMA_BC)

          select case (VARACD)

          case ('CS','LS','NE','SN','ON')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60064) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60065) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60067) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60069) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          end select
       case(SCHEMA_ON)

          select case (VARACD)

          case ('CS','LS','NE','SN')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60064) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60066) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          case ('ON')
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,11936) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,11937) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          case default
             if (IDTYPE.eq.0.or. IDTYPE.eq.1) then
                if (LKECHO)write(JOSTND,60068) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if
             if (IDTYPE.eq.0.or. IDTYPE.eq.2) then
                if (LKECHO)write(JOSTND,60070) KEYWRD,KARD(2)(1:ILEN),&
                     &IS,(WK6(I),I = 1,8)
                if (LKECHO .and. IGNDEF.gt.0)write(JOSTND,60057)
             end if

          end select
       end select
    end if

    go to 10

    !  ==========  OPTION NUMBER 120: available ==========================available

    12000 continue
    if (SCHEMA_ON == SCHEMA) then
       IDT = 1
       if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
       NP = 1
       if (LNOTBK(2)) NP = 2
       call OPNEW (KODE,IDT,205,NP,ARRAY(2))
       if (KODE.gt.0) goto 10
       if (NP.eq.2.and. ARRAY(2).eq.1) then
          if (LKECHO)write(JOSTND,12010) KEYWRD,IDT
       else if (NP.eq.2.and. ARRAY(2).eq.2) then
          if (LKECHO)write(JOSTND,12015) KEYWRD,IDT
       else
          if (LKECHO)write(JOSTND,12020) KEYWRD,IDT
       end if
    end if

    !     PROCESS OPTION 120 CODE HERE. PREVIOUS OPTION WAS AN ACTIVITY AND USED
    !     ACTIVITY CODE 205.
    !     CRUZFILE KEYWORD HAD BEEN HERE BUT WAS DEFUNCT AND REMOVED 7/23/2021

    goto 10

    !  ==========  OPTION NUMBER 121: STANDCN  ================================ STANDCN

    12100 continue
    read (IREAD,'(A)',end = 80) DBCN
    IRECNT = IRECNT + 1
    DBCN = TRIM(ADJUSTL(DBCN))
    if (LKECHO)write(JOSTND,12110) KEYWRD,TRIM(DBCN)
    goto 10

    !  ==========  OPTION NUMBER 122: THINMIST  =========================THINMIST

    12200 continue
    ICFLAG = 233
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then

       !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
       !     TO PROCESS IT.

       ARRAY(3) = ARRAY(3) * CMtoIN
       ARRAY(4) = ARRAY(4) * CMtoIN
    end if

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 12210
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10

    12210 continue
    PRMS(1) = 0.
    if (LNOTBK(2)) PRMS(1) = ARRAY(2)
    if (PRMS(1).lt.0.0.or. PRMS(1).gt.6.0)PRMS(1) = 0.

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(2) = 0.0
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)
    if (PRMS(2).lt.0.0)PRMS(2) = 0.0
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)

       PRMS(3) = 999.0
    case(SCHEMA_ON)

       PRMS(3) = 999.0*CMtoIN
    end select
    if (LNOTBK(4)) PRMS(3) = ARRAY(4)

    if (PRMS(3) .le. PRMS(2)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    PRMS(4) = EFF
    if (LNOTBK(5)) PRMS(4) = ARRAY(5)

    call OPNEW (KODE,IDT,ICFLAG,4,PRMS)
    if (KODE.gt.0) goto 10
    if (PRMS(1).eq.0.0) then
       if (LKECHO)write(JOSTND,12215) KEYWRD,IDT
    else
       if (LKECHO)write(JOSTND,12220) KEYWRD,IDT,PRMS(1)
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,12225)PRMS(2),PRMS(3),PRMS(4)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,60071)PRMS(2)*INtoCM,PRMS(3)*INtoCM,PRMS(4)
    end select
    goto 10

    !  ==========  OPTION NUMBER 123  TREESZCP  =========================TREESZCP

    12300 continue

    !   SPECIES CODE PROCESSING.

    call SPDECD (1,ISPC,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (ISPC.eq.-999) go to 10
    LMORT = .true.
    select case(SCHEMA)
    case(SCHEMA_US)
       CAPDBH = 999.
       if (LNOTBK(2))CAPDBH = ARRAY(2)
    case(SCHEMA_BC)
       CAPDBH = 999.
       if (LNOTBK(2))CAPDBH = ARRAY(2)*CMtoIN
    case(SCHEMA_ON)
       CAPDBH = 999.*CMtoIN
       if (LNOTBK(2))CAPDBH = ARRAY(2)*CMtoIN
    end select
    CAPPRP = 1.0
    if (LNOTBK(3))CAPPRP = ARRAY(3)
    CAPFLG = 0.
    if (LNOTBK(4))CAPFLG = ARRAY(4)
    IDFLG = IFIX(CAPFLG)
    select case(SCHEMA)
    case(SCHEMA_US)
       CAPHT = 999.
       if (LNOTBK(5))CAPHT = ARRAY(5)
    case(SCHEMA_BC)
       CAPHT = 999.
       if (LNOTBK(5))CAPHT = ARRAY(5)*MtoFT
    case(SCHEMA_ON)
       CAPHT = 999.*MtoFT
       if (LNOTBK(5))CAPHT = ARRAY(5)*MtoFT
    end select
    if (CAPPRP.lt.0..or. CAPPRP.gt.1.0.or. CAPDBH.lt.0..or.&
         &CAPHT.lt.0..or. CAPFLG.lt.0..or. CAPFLG.gt.2.) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       go to 10
    end if

    !     IF (ISPC<0) CHANGE ALL SPECIES IN THE GROUP

    if (ISPC .lt.0) then
       IGRP = -ISPC
       IULIM = ISPGRP(IGRP,1)+1
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          SIZCAP(IGSP,1) = CAPDBH
          SIZCAP(IGSP,2) = CAPPRP
          SIZCAP(IGSP,3) = CAPFLG
          SIZCAP(IGSP,4) = CAPHT
          12301 continue
       end do
       ILEN = ISPGRP(-ISPC,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12320) KEYWRD,KARD(1)(1:ILEN),&
               &ISPC,CAPDBH,CAPPRP,IDFLG,CAPHT
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,12320) KEYWRD,KARD(1)(1:ILEN),ISPC,&
               &CAPDBH*INtoCM,CAPPRP,IDFLG,CAPHT*FTtoM
       end select

       !     IF (ISPC=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (ISPC .eq.0) then
       do I = 1,CFG_MAXSP
          SIZCAP(I,1) = CAPDBH
          SIZCAP(I,2) = CAPPRP
          SIZCAP(I,3) = CAPFLG
          SIZCAP(I,4) = CAPHT
          12310 continue
       end do
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12315) KEYWRD,CAPDBH,CAPPRP,IDFLG,CAPHT
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,12315) KEYWRD,CAPDBH*INtoCM,CAPPRP,&
               &IDFLG,CAPHT*FTtoM
       end select

       !     SPECIES CODE IS SPECIFIED (ISPC > 0).

    else
       SIZCAP(ISPC,1) = CAPDBH
       SIZCAP(ISPC,2) = CAPPRP
       SIZCAP(ISPC,3) = CAPFLG
       SIZCAP(ISPC,4) = CAPHT
       ILEN = 3
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12320) KEYWRD,KARD(1)(1:ILEN),&
               &ISPC,CAPDBH,CAPPRP,IDFLG,CAPHT
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,12320) KEYWRD,KARD(1)(1:ILEN),ISPC,&
               &CAPDBH*INtoCM,CAPPRP,IDFLG,CAPHT*FTtoM
       end select
    end if
    go to 10

    !  ==========  OPTION NUMBER 124: THINRDEN ==========================THINRDEN

    12400 continue
    ICFLAG = 234
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 12410
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    12410 continue
    if (LNOTBK(2)) then
       select case(SCHEMA)
       case(SCHEMA_US)
          PRMS(1) = ARRAY(2)
       case(SCHEMA_BC,SCHEMA_ON)
          PRMS(1) = ARRAY(2)*M2pHAtoFT2pACR
       end select
    else

       !        REQUIRED RESIDUAL IS MISSING.

       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(2) = EFF
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)

    !   SPECIES CODE PROCESSING.

    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    PRMS(3) = IS
    PRMS(4) = 0.0
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)
       PRMS(5) = 999.0
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)
    case(SCHEMA_BC)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)*CMtoIN
       PRMS(5) = 999.0
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)*CMtoIN
    case(SCHEMA_ON)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)*CMtoIN
       PRMS(5) = 999.0*CMtoIN
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)*CMtoIN
    end select
    if (PRMS(5) .le. PRMS(4)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if
    PRMS(6) = 0.
    if (LNOTBK(7)) PRMS(6) = ARRAY(7)
    if (PRMS(6).eq.0..and. PRMS(2).gt.0.)PRMS(2) = 0.
    call OPNEW (KODE,IDT,ICFLAG,6,PRMS)
    if (KODE.gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,12420) KEYWRD,IDT,PRMS(1)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,12420) KEYWRD,IDT,PRMS(1)/M2pHAtoFT2pACR
    end select
    if (PRMS(2).eq.0.) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12421)KARD(4)(1:ILEN),IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60072)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    else
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12422)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60073)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    end if
    if (PRMS(6) .eq.0) then
       if (LKECHO)write(JOSTND,12423)
    else if (PRMS(6) .eq.1) then
       if (LKECHO)write(JOSTND,12424)
    else
       if (LKECHO)write(JOSTND,12425)
    end if
    goto 10

    !  ==========  OPTION NUMBER 125: SPGROUP  ==========================SPGROUP

    12500 continue

    !     FIRST CHECK TO SEE THAT THE MAXIMUM NUMBER OF SPECIES GROUPS HAS NOT
    !     ALREADY BEEN DEFINED.  IF SO, IGNORE THIS REQUEST.

    if (NSPGRP .ge.30) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12502) IRECNT,KEYWRD,KARD(1)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60074) IRECNT,KEYWRD,KARD(1)
       end select
       call ERRGRO(.true.,28)
       12503 continue
       IRECNT = IRECNT+1
       read(IREAD,'(A)',end = 80) RECORD
       I = LEN_TRIM(RECORD)
       if (LKECHO)write(JOSTND,'(" SKIPPED RECORD=",A)') RECORD(:I)
       if (RECORD(I:I).eq.'&') goto 12503
       go to 10
    end if

    !     PROCESS THE SPECIES GROUP REQUEST. DELETE LEADING BLANKS
    !     FROM THE SPECIES GROUP NAME AND STORE THE LENGTH OF THE
    !     NAME

    NSPGRP = NSPGRP+1
    if (LNOTBK(1)) then ! if there is a name, then use it
       NAMGRP(NSPGRP) = ADJUSTL(KARD(1))
       ILEN = LEN_TRIM(NAMGRP(NSPGRP))
       do J = 1,ILEN
          call UPCASE(NAMGRP(NSPGRP)(J:J))
       end do
    else ! otherwise build one
       write(NAMGRP(NSPGRP),'("GROUP",I2.2,2X)') NSPGRP
       ILEN = 7
    end if
    ISPGRP(NSPGRP,92) = ILEN ! save the group name length
    INUM = 0 ! initialize the number of codes in the group
    KARD = ' ' ! blank out and zero out kard and arrays
    ARRAY = 0
    12504 continue
    IRECNT = IRECNT+1
    read(IREAD,'(A)',end = 80) RECORD
    ILEN = LEN_TRIM(RECORD)
    J = 0 ! j points to the first char for the new token...
    ! when j is zero, no new token is being built.
    do I = 1,ILEN ! loop over the chars in the record
       if (RECORD(I:I).eq.' ') then ! hit a blank
          if (J.eq.0) cycle ! if no token being built, go on to next char
       end if
       if (RECORD(I:I).eq.'&') goto 12504 ! read another record
       if (J.eq.0) J = I
       call UPCASE(RECORD(I:I))
       if (RECORD(I:I).eq.' '.or.I.eq.ILEN) then ! end of token (a blank or end of record)
          INUM = INUM+1 ! so, we have a token.

          !  DON'T SAVE OVER 90, COULD DO AN ERROR MSG, BUT DIDN'T

          if (INUM.gt.90) INUM = 90
          if (I.eq.ILEN) then ! store the token in kard(1)
             KARD(1) = RECORD(J:I)
          else
             KARD(1) = RECORD(J:I-1)
          end if
          J = 0
          ARRAY(1) = 0.
          read(KARD(1),'(F10.0)',ERR = 12505) ARRAY(1) ! make a number, if we can.
          12505 continue
          if (KARD(1).eq.'ALL') then ! ALL is illegal
             INUM = INUM-1
             cycle
          end if

          call SPDECD(1,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
               &ARRAY,KARD)
          if (ARRAY(1).eq.0) then ! zero is illegal
             INUM = INUM-1
             cycle
          end if
          if (IS.eq.-999) then ! species decode failed, don't keep the species
             INUM = INUM-1
             cycle
          end if
          if (INUM.gt.1) then ! check for duplicates, save unique codes
             do J = 2,INUM
                if (ISPGRP(NSPGRP,J).eq.IS) then
                   IS = -999 ! if it is a dup, then set flag
                   exit
                end if
             end do
             J = 0
             if (IS.eq.-999) then ! skip dups
                INUM = INUM-1
                cycle
             end if
          end if
          ISPGRP(NSPGRP,INUM+1) = IS
       end if
    end do
    ISPGRP(NSPGRP,1) = INUM
    if (LKECHO)write(JOSTND,12535) KEYWRD,-NSPGRP,NAMGRP(NSPGRP),INUM
    if (LKECHO)write(JOSTND,12540) (ISPGRP(NSPGRP,J),&
         &NSP(ISPGRP(NSPGRP,J),1),J = 2,INUM+1)
    go to 10

    !  ==========  OPTION NUMBER 126: BMIN  ============================BMIN

    12600 continue
    if (LKECHO)write(JOSTND,12610) KEYWRD
    call BMIN(LKECHO,JOSTND,IRECNT)
    goto 10

    !  ==========  OPTION NUMBER 127: DATASCRN ========================DATASCRN

    12700 continue
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(1)) SDLO = ARRAY(1)
       if (LNOTBK(2)) SDHI = ARRAY(2)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LNOTBK(1)) SDLO = ARRAY(1)*CMtoIN
       if (LNOTBK(2)) SDHI = ARRAY(2)*CMtoIN
    end select

    !     SPECIES CODE PROCESSING.

    call SPDECD (3,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    ISDSP = IS
    if (LKECHO) then
       write(JOSTND,12708)KEYWRD
       if (IS.ne.0) then
          ILEN = 3
          if (IS.lt.0)ILEN = ISPGRP(-IS,92)
          if (LKECHO)write(JOSTND,12709) 'SPECIES= ',KARD(3)(1:ILEN),&
               &IS,'IS'
       else
          if (LKECHO)write(JOSTND,1411) 'ALL',' SPECIES',IS,'ARE'
       end if
       select case(SCHEMA)
       case(SCHEMA_US)
          write(JOSTND,12710) SDLO,SDHI
       case(SCHEMA_BC)
          write(JOSTND,60075) SDLO*INtoCM,SDHI*INtoCM
       case(SCHEMA_ON)
          write(JOSTND,60075) SDLO,SDHI
       end select
    end if
    go to 10

    !  ==========  OPTION NUMBER 128: SETPTHIN ========================SETPTHIN

    12800 continue
    ICFLAG = 248
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 12810
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    12810 continue

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(1) = FLOAT(ITHNPN)
    if (LNOTBK(2)) PRMS(1) = ARRAY(2)
    POINTNO = INT(PRMS(1))

    !  CHECK FOR POINT GROUP

    call PTGDECD(POINTNO,KARD(2),IFLAG)
    if (IFLAG.ge.1) then
       ITHNPN = POINTNO
       PRMS(1) = FLOAT(ITHNPN)
       ILEN = IPTGRP(ITHNPN,52)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12812) 'POINT= ',KARD(2)(1:ILEN),ITHNPN
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60076) 'POINT= ',KARD(2)(1:ILEN),ITHNPN
       end select
    end if

    PRMS(2) = FLOAT(ITHNPA)
    if (LNOTBK(3).and.ARRAY(3).gt.0.) PRMS(2) = ARRAY(3)
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)

       if (PRMS(2).le.0..or. PRMS(2).gt.6) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          if (LKECHO)write(JOSTND,12816)
          go to 10
       end if
    case(SCHEMA_ON)

       if (PRMS(2).le.0..or. PRMS(2).gt.5) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          if (LKECHO)write(JOSTND,12816)
          go to 10
       end if
    end select

    call OPNEW (KODE,IDT,ICFLAG,2,PRMS)
    if (KODE.gt.0) goto 10
    if (PRMS(2).eq.1.) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12824)KEYWRD,IDT,PRMS(1),PRMS(2)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60077)KEYWRD,IDT,PRMS(1),PRMS(2)
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60078)KEYWRD,IDT,PRMS(1),PRMS(2)
       end select
    else if (PRMS(2).eq.2.) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12825)KEYWRD,IDT,PRMS(1),PRMS(2)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60079)KEYWRD,IDT,PRMS(1),PRMS(2)
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60080)KEYWRD,IDT,PRMS(1),PRMS(2)
       end select
    else if (PRMS(2).eq.3.) then
       if (LKECHO)write(JOSTND,12826)KEYWRD,IDT,PRMS(1),PRMS(2)
    else if (PRMS(2).eq.4.) then
       if (LKECHO)write(JOSTND,12827)KEYWRD,IDT,PRMS(1),PRMS(2)
    else if (PRMS(2).eq.5.) then
       if (LKECHO)write(JOSTND,12828)KEYWRD,IDT,PRMS(1),PRMS(2)
    else
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_BC)
          if (LKECHO)write(JOSTND,12829)KEYWRD,IDT,PRMS(1),PRMS(2)
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60081)KEYWRD,IDT,PRMS(1),PRMS(2)
       end select
    end if
    go to 10

    !  ==========  OPTION NUMBER 129: THINPT   ========================THINPT

    12900 continue
    ICFLAG = 235
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 12910
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    12910 continue
    if (LNOTBK(2)) then
       PRMS(1) = ARRAY(2)
    else

       !        REQUIRED RESIDUAL IS MISSING.

       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(2) = EFF
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)

    !   SPECIES CODE PROCESSING.

    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    PRMS(3) = IS
    PRMS(4) = 0.0
    if (LNOTBK(5)) PRMS(4) = ARRAY(5)
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       PRMS(5) = 999.0
    case(SCHEMA_ON)
       PRMS(5) = 999.0*CMtoIN
    end select
    if (LNOTBK(6)) PRMS(5) = ARRAY(6)
    if (PRMS(5) .le. PRMS(4)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if
    PRMS(6) = 0.
    if (LNOTBK(7)) PRMS(6) = ARRAY(7)
    if (PRMS(6).eq.0..and. PRMS(2).gt.0.)PRMS(2) = 0.
    if (SCHEMA_BC == SCHEMA .or. SCHEMA_ON == SCHEMA) then
       PRMS(4) = PRMS(4) * CMtoIN
       PRMS(5) = PRMS(5) * CMtoIN
    end if
    call OPNEW (KODE,IDT,ICFLAG,6,PRMS)
    if (KODE.gt.0) goto 10
    if (LKECHO)write(JOSTND,12920) KEYWRD,IDT,PRMS(1)
    if (PRMS(2).eq.0.) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12921)KARD(4)(1:ILEN),IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60082)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM, PRMS(5)*INtoCM
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60083)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM, PRMS(5)*INtoCM
       end select
    else
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12922)PRMS(2),KARD(4)(1:ILEN),&
               &IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60084)PRMS(2),KARD(4)(1:ILEN),&
               &IS,PRMS(4)*INtoCM, PRMS(5)*INtoCM
       end select
    end if
    if (PRMS(6) .eq.0) then
       if (LKECHO)write(JOSTND,12923)
    else if (PRMS(6) .eq.1) then
       if (LKECHO)write(JOSTND,12924)
    else
       if (LKECHO)write(JOSTND,12925)
    end if
    if (LKECHO)write(JOSTND,12926)
    goto 10

    !  ==========  OPTION NUMBER 130: VOLEQNUM ========================VOLEQNUM

    13000 continue
    call INVVOLEQNUM(LKECHO,KEYWRD,IRDUM,IREGN,IFORST,FORST,INTDIST,DIST,&
         &IFOREST,FORDUM,IS,ARRAY,KARD,IGRP,IULIM,LNOTBK,IG,IGSP,ISPEC,PROD,&
         &ERRFLAG,ILEN,I)
    goto 10

    !  ==========  OPTION NUMBER 131: POINTREF ==========================POINTREF

    13100 continue
    call INKPOINTREF(LNOTBK,ARRAY,KEYWRD,KARD,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 132: ECHO  ============================ECHO

    13200 continue
    call INKECHO(LKECHO,JRECNT,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 133: NOECHO ===========================NOECHO

    13300 continue
    LKECHO = .false.
    JRECNT = IRECNT
    write(JOSTND,13310)KEYWRD
    go to 10

    !  ==========  OPTION NUMBER 134: CYCLEAT ===========================CYCLEAT

    13400 continue
    call INKCYCLEAT(NEWYR,ARRAY,KEYWRD,KARD,I,J,K,LKECHO)
    goto 10

    !  ==========  OPTION NUMBER 135: ATRTLIST  ==========================ATRTLIST

    13500 continue
    call INKATRTLIST(IDT,LNOTBK,ARRAY,NP,KODE,LKECHO,KEYWRD)
    goto 10

    !  ==========  OPTION NUMBER 136: THINRDSL ==========================THINRDSL

    13600 continue
    if (VARACD.ne.'NE') then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       select case(SCHEMA)
       case(SCHEMA_US)
          write(JOSTND,13601)
       case(SCHEMA_BC,SCHEMA_ON)
          write(JOSTND,60085)
       end select
       go to 10
    end if
    ICFLAG = 236
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.le.0) goto 13610
    if (IPRMPT.ne.2) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,25)
    else
       call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,IPRMPT,&
            &IRECNT,ICYC)
       call fvsGetRtnCode(IRTNCD)
       if (IRTNCD.ne.0) return
    end if
    goto 10
    13610 continue
    if (LNOTBK(2)) then
       select case(SCHEMA)
       case(SCHEMA_US)
          PRMS(1) = ARRAY(2)
       case(SCHEMA_BC,SCHEMA_ON)
          PRMS(1) = ARRAY(2)*M2pHAtoFT2pACR
       end select
    else

       !        REQUIRED RESIDUAL IS MISSING.

       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !   PROCESS REMAINING PARAMETER FIELDS

    PRMS(2) = EFF
    if (LNOTBK(3)) PRMS(2) = ARRAY(3)

    !   SPECIES CODE PROCESSING.

    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) go to 10
    PRMS(3) = IS
    PRMS(4) = 0.0
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)
       PRMS(5) = 999.0
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)
    case(SCHEMA_BC)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)*CMtoIN
       PRMS(5) = 999.0
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)*CMtoIN
    case(SCHEMA_ON)
       if (LNOTBK(5)) PRMS(4) = ARRAY(5)*CMtoIN
       PRMS(5) = 999.0*CMtoIN
       if (LNOTBK(6)) PRMS(5) = ARRAY(6)*CMtoIN
    end select
    if (PRMS(5) .le. PRMS(4)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if
    PRMS(6) = 0.
    if (LNOTBK(7)) PRMS(6) = ARRAY(7)
    if (PRMS(6).eq.0..and. PRMS(2).gt.0.)PRMS(2) = 0.
    call OPNEW (KODE,IDT,ICFLAG,6,PRMS)
    if (KODE.gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,12420) KEYWRD,IDT,PRMS(1)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,12420) KEYWRD,IDT,PRMS(1)/M2pHAtoFT2pACR
    end select
    if (PRMS(2).eq.0.) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12421)KARD(4)(1:ILEN),IS,PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60072)KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    else
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       select case(SCHEMA)
       case(SCHEMA_US)
          if (LKECHO)write(JOSTND,12422)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4),PRMS(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (LKECHO)write(JOSTND,60073)PRMS(2),KARD(4)(1:ILEN),IS,&
               &PRMS(4)*INtoCM,&
               &PRMS(5)*INtoCM
       end select
    end if
    if (PRMS(6) .eq.0) then
       if (LKECHO)write(JOSTND,12423)
    else if (PRMS(6) .eq.1) then
       if (LKECHO)write(JOSTND,12424)
    else
       if (LKECHO)write(JOSTND,12425)
    end if
    goto 10

    !  ==========  OPTION NUMBER 137: MORTMSB  ===========================MORTMSB

    13700 continue
    if (LNOTBK(1)) then
       if (ARRAY(1) .gt.0.) then
          select case(SCHEMA)
          case(SCHEMA_US)
             QMDMSB = ARRAY(1)
          case(SCHEMA_BC,SCHEMA_ON)
             QMDMSB = ARRAY(1)*CMtoIN
          end select
       else
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          goto 13714
       end if
    end if
    if (LNOTBK(2)) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (ARRAY(2).le. -1.605.and. ARRAY(2).ge. -10.0) then
             SLPMSB = ARRAY(2)
          else
             call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
             call ERRGRO (.true.,4)
             goto 13714
          end if
       case(SCHEMA_BC,SCHEMA_ON)
          if (ARRAY(2).le. -1.605.and. ARRAY(2).gt. -10.0) then
             SLPMSB = ARRAY(2)
          else
             call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
             call ERRGRO (.true.,4)
             goto 13714
          end if
       end select
    end if
    if (LNOTBK(3)) then
       if (ARRAY(3).gt.0..and. ARRAY(3).le.1.0) then
          EFFMSB = ARRAY(3)
       else
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          goto 13714
       end if
    end if
    if (LNOTBK(4)) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (ARRAY(4) .ge.0.) DLOMSB = ARRAY(4)
       case(SCHEMA_BC,SCHEMA_ON)
          if (ARRAY(4) .ge.0.) DLOMSB = ARRAY(4)*CMtoIN
       end select
    end if
    if (LNOTBK(5)) then
       select case(SCHEMA)
       case(SCHEMA_US)
          if (ARRAY(5) .ge.0.) DHIMSB = ARRAY(5)
       case(SCHEMA_BC,SCHEMA_ON)
          if (ARRAY(5) .ge.0.) DHIMSB = ARRAY(5)*CMtoIN
       end select
    end if
    if (DLOMSB .ge. DHIMSB) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 13714
    end if
    if (LNOTBK(6)) then
       if (ARRAY(6).ge.1.and. ARRAY(6).le.3) then
          MFLMSB = IFIX(ARRAY(6))
       else
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,4)
          goto 13714
       end if
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,13710) KEYWRD,QMDMSB,SLPMSB,EFFMSB,&
            &DLOMSB,DHIMSB,MFLMSB
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,13710) KEYWRD,QMDMSB*INtoCM,SLPMSB,&
            &EFFMSB,DLOMSB*INtoCM,DHIMSB*INtoCM,MFLMSB
    end select
    if (LKECHO .and. MFLMSB .eq.1) then
       write(JOSTND,13711)
    else if (LKECHO .and. MFLMSB .eq.2) then
       write(JOSTND,13712)
    else
       write(JOSTND,13713)
    end if
    goto 10

    ! RESTORE DEFAULTS

    13714 continue
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       QMDMSB = 999.
    case(SCHEMA_ON)
       QMDMSB = 999.*CMtoIN
    end select
    SLPMSB = 0.
    CEPMSB = 0.
    EFFMSB = 0.90
    DLOMSB = 0.
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       DHIMSB = 999.
    case(SCHEMA_ON)
       DHIMSB = 999.*CMtoIN
    end select
    MFLMSB = 1
    go to 10

    !  ==========  OPTION NUMBER 138: SETSITE  ===========================SETSITE

    13800 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.
    !     NOTE: A NUMERIC VALUE MUST BE PASSED OR THERE WILL BE AN ERROR
    !     COMPILING THE EXPRESSION IN GRINCR. SO IN PASSING A PLANT ASSOCIATION
    !     CODE, USERS SHOULD ENTER THE NUMERIC SEQUENCE NUMBER OF THE PA CODE.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,120,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if

    !  IF HABITAT TYPE WAS ENTERED, TRANSLATE IT FOR THIS VARIANT, AND
    !  PASS THE INDEX OF THE TRANSLATED VALUE.

    IHAB = 0
    if (LNOTBK(2)) then
       IDUM1 = ICL5
       IDUM2 = ITYPE
       IDUM3 = KODTYP
       PVRDUM = CPVREF
       KODTYP = IFIX(ARRAY(2))
       ICL5 = KODTYP
       CPVREF = '          '
       TPCOM = PCOM
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_ON)
          call HABTYP (KARD(2),ARRAY(2))
       case(SCHEMA_BC)
          KARD12 = KARD(1)//KARD(2)
          call HABTYP (KARD12,ARRAY(2))
       end select
       ARRAY(2) = FLOAT(KODTYP)
       IHAB = KODTYP
       ICL5 = IDUM1
       ITYPE = IDUM2
       KODTYP = IDUM3
       CPVREF = PVRDUM
       PCOM = TPCOM
    end if

    !  BASAL AREA MAXIMUM PROCESSING

    if (.not.LNOTBK(3))ARRAY(3) = 0.

    !  SPECIES CODE PROCESSING.

    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    !  SITE INDEX AND SITE INDEX FLAG PROCESSING

    if (.not.LNOTBK(5))ARRAY(5) = 0.
    if (.not.LNOTBK(6))ARRAY(6) = 0.

    !  STAND DENSITY INDEX MAXIMUM PROCESSING

    if (.not.LNOTBK(7))ARRAY(7) = 0.

    !  WRITE KEYWORD TO THE OUTPUT FILE AND SEND TO THE OPTION PROCESSOR.

    ILEN = 3
    if (IS.lt.0)ILEN = ISPGRP(-IS,92)
    if (LKECHO)write(JOSTND,13830)KEYWRD,IDT

    if (ARRAY(2).ne.0.and. LKECHO) then
       write(JOSTND,13832)IHAB
    end if

    if (ARRAY(3).ne.0.and. LKECHO) then
       write(JOSTND,13836)ARRAY(3)
    end if

    if (ARRAY(5).ne.0.and. LKECHO) then
       write(JOSTND,13833)KARD(4)(1:ILEN),IS,ARRAY(5)
       if (ARRAY(6).eq.0) then
          write(JOSTND,13834)
       else
          write(JOSTND,13835)
       end if
    end if

    if (ARRAY(7).ne.0.and. LKECHO) then
       write(JOSTND,13837)ARRAY(7)
    end if

    call OPNEW (KODE,IDT,120,6,ARRAY(2))
    goto 10

    !  ==========  OPTION NUMBER 139: CLIMATE  ===========================CLIMATE

    13900 continue
    if (LKECHO)write(JOSTND,13910) KEYWRD
    call CLIN (DEBUG,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    goto 10

    !  ==========  OPTION NUMBER 1400 SDICALC ===========================SDICALC

    14000 continue
    DBHSTAGE = 0.
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(1))DBHSTAGE = ARRAY(1)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LNOTBK(1))DBHSTAGE = ARRAY(1)*CMtoIN
    end select
    DBHZEIDE = 0.
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LNOTBK(2))DBHZEIDE = ARRAY(2)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LNOTBK(2))DBHZEIDE = ARRAY(2)*CMtoIN
    end select
    if (ARRAY(3).ge.1) then
       LZEIDE = .true.
       CALCSDI = "ZEIDE"
    else
       LZEIDE = .false.
       CALCSDI = "REINEKE"
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,14010) KEYWRD,CALCSDI,DBHSTAGE,DBHZEIDE
    case(SCHEMA_BC)
       if (LKECHO)write(JOSTND,60086) KEYWRD,CALCSDI,&
            &DBHSTAGE*INtoCM,DBHZEIDE*INtoCM
    case(SCHEMA_ON)
       if (LKECHO)write(JOSTND,60087) KEYWRD,CALCSDI,&
            &DBHSTAGE*INtoCM,&
            &DBHZEIDE*INtoCM
    end select
    go to 10
    call ERRGRO (.true.,16)
    go to 10

    !  ==========  OPTION NUMBER 141: THINQFA  ===========================THINQFA

    14100 continue
    ICFLAG = 237
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    if (SCHEMA_BC == SCHEMA) then
       ARRAY(2) = ARRAY(2) * CMtoIN
       ARRAY(3) = ARRAY(3) * CMtoIN
       ARRAY(6) = ARRAY(6) * CMtoIN
    end if

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,ICFLAG,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if
    call SPDECD (4,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10
    PRMS(3) = IS

    !  DEFAULT PARAMETERS

    PRMS(1) = 0. ! LOWER DBH
    PRMS(2) = 24. ! UPPER DBH
    PRMS(4) = 1.4 ! Q FACTOR
    PRMS(5) = 2. ! DIA. CLASS WIDTH
    PRMS(6) = 0. ! BA, SDI, OR TPA TARGET VALUE
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)

       if (LNOTBK(2))PRMS(1) = ARRAY(2) ! LOWER DBH
       if (LNOTBK(3))PRMS(2) = ARRAY(3) ! UPPER DBH
    case(SCHEMA_ON)

       if (LNOTBK(2))PRMS(1) = ARRAY(2)*CMtoIN ! LOWER DBH
       if (LNOTBK(3))PRMS(2) = ARRAY(3)*CMtoIN ! UPPER DBH
    end select
    if (LNOTBK(5))PRMS(4) = ARRAY(5) ! Q FACTOR
    select case(SCHEMA)
    case(SCHEMA_US,SCHEMA_BC)
       if (LNOTBK(6))PRMS(5) = ARRAY(6) ! DIA. CLASS WIDTH
       if (LNOTBK(7))PRMS(6) = ARRAY(7) ! TARGET TPA, BA, or SDI
    case(SCHEMA_ON)
       if (LNOTBK(6))PRMS(5) = ARRAY(6)*CMtoIN ! DIA. CLASS WIDTH
    end select

    !  THE SWITCH TO SET THE UNITS FOR THE TARGET ARE ON A SECOND RECORD
    !  OF THE THINQFA KEYWORD
    !  <= 0 - TPA TARGET
    !  <= 1 - BA TARGET
    !  >  1 - SDI TARGET

    ISETQFA = 0
    read(IREAD,'(I1)')ISETQFA
    IRECNT = IRECNT+1

    if (ISETQFA.le.0) then ! BA TARGET
       if (SCHEMA_ON == SCHEMA) then
          if (LNOTBK(7)) then
             X = ARRAY(7)
             PRMS(6) = ARRAY(7)*M2pHAtoFT2pACR
          end if
       end if
       CTARGET = 'TARGET BA='
       PRMS(7) = 0
    else if (ISETQFA.le.1) then ! TPA TARGET
       select case(SCHEMA)
       case(SCHEMA_US)
          CTARGET = 'TARGET TPA='
       case(SCHEMA_BC)
          CTARGET = 'TARGET TPH='
       case(SCHEMA_ON)
          if (LNOTBK(7)) then
             X = ARRAY(7)
             PRMS(6) = ARRAY(7)/HAtoACR
          end if
          CTARGET = 'TARGET TPH='
       end select
       PRMS(7) = 1
    else if (ISETQFA.gt.1) then ! SDI TARGET
       if (SCHEMA_ON == SCHEMA) then
          if (LNOTBK(7)) then
             X = ARRAY(7)
             PRMS(6) = ARRAY(7)/ACRtoHA
          end if
       end if
       CTARGET = 'TARGET SDI='
       PRMS(7) = 2
    end if

    call OPNEW(KODE,IDT,ICFLAG,7,PRMS(1))
    if (KODE.gt.0) goto 10
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,41110)KEYWRD,IDT,PRMS(1),PRMS(2)
    case(SCHEMA_BC,SCHEMA_ON)
       if (LKECHO)write(JOSTND,41110)KEYWRD,IDT,&
            &PRMS(1)*INtoCM,PRMS(2)*INtoCM
    end select
    if (IS.ne.0) then
       ILEN = 3
       if (IS.lt.0)ILEN = ISPGRP(-IS,92)
       if (LKECHO)write(JOSTND,41114) ' SPECIES= ',KARD(4)(1:ILEN),&
            &IS,'IS'
    else
       if (LKECHO)write(JOSTND,41114) ' ALL',' SPECIES',IS,'ARE'
    end if
    select case(SCHEMA)
    case(SCHEMA_US)
       if (LKECHO)write(JOSTND,41117)PRMS(4),PRMS(5),CTARGET,PRMS(6)
    case(SCHEMA_BC)
       if (LKECHO)write(JOSTND,41117)PRMS(4),PRMS(5)*INtoCM,CTARGET,&
            &PRMS(6)
    case(SCHEMA_ON)
       if (LKECHO)write(JOSTND,41117)&
            &PRMS(4),&
            &PRMS(5)*INtoCM,&
            &CTARGET,&
            &X
    end select

    goto 10

    !  ==========  OPTION NUMBER 142: PTGROUP ===========================PTGROUP

    14200 continue

    !     FIRST CHECK TO SEE THAT THE MAXIMUM NUMBER OF POINT GROUPS HAS NOT
    !     ALREADY BEEN DEFINED.  IF SO, IGNORE THIS REQUEST.

    if (NPTGRP .ge.30) then
       if (LKECHO)write(JOSTND,14210) IRECNT,KEYWRD,KARD(1)
       call ERRGRO(.true.,37)
       14220 continue
       IRECNT = IRECNT+1
       read(IREAD,'(A)',end = 80) RECORD
       I = LEN_TRIM(RECORD)
       if (LKECHO)write(JOSTND,'(" SKIPPED RECORD=",A)') RECORD(:I)
       if (RECORD(I:I).eq.'&') goto 14220
       go to 10
    end if

    !     PROCESS THE POINT GROUP REQUEST. DELETE LEADING BLANKS
    !     FROM THE POINT GROUP NAME AND STORE THE LENGTH OF THE
    !     NAME

    NPTGRP = NPTGRP+1
    if (LNOTBK(1)) then ! if there is a name, then use it
       PTGNAME(NPTGRP) = ADJUSTL(KARD(1))
       ILEN = LEN_TRIM(PTGNAME(NPTGRP))
       do J = 1,ILEN
          call UPCASE(PTGNAME(NPTGRP)(J:J))
       end do
    else ! otherwise build one
       write(PTGNAME(NPTGRP),'("PTGROUP",I2.2,2X)') NPTGRP
       ILEN = 9
    end if
    IPTGRP(NPTGRP,52) = ILEN ! save the group name length
    INUM = 0 ! initialize the number of codes in the group
    KARD = ' ' ! blank out and zero out kard and arrays
    ARRAY = 0
    14230 continue
    IRECNT = IRECNT+1
    read(IREAD,'(A)',end = 80) RECORD
    ILEN = LEN_TRIM(RECORD)
    J = 0 ! j points to the first char for the new token...
    ! when j is zero, no new token is being built.
    do I = 1,ILEN ! loop over the chars in the record
       if (RECORD(I:I).eq.' ') then ! hit a blank
          if (J.eq.0) cycle ! if no token being built, go on to next char
       end if
       if (RECORD(I:I).eq.'&') goto 14230 ! read another record
       if (J.eq.0) J = I
       !        CALL UPCASE(RECORD(I:I))
       if (RECORD(I:I).eq.' '.or.I.eq.ILEN) then ! end of token (a blank or end of record)
          INUM = INUM+1 ! so, we have a token.

          !  DON'T SAVE OVER 50, COULD DO AN ERROR MSG, BUT DIDN'T

          if (INUM.gt.50) INUM = 50
          if (I.eq.ILEN) then ! store the token in kard(1)
             KARD(1) = RECORD(J:I)
          else
             KARD(1) = RECORD(J:I-1)
          end if
          J = 0
          ARRAY(1) = 0.
          read(KARD(1),'(F10.0)',ERR = 14240) ARRAY(1) ! make a number, if we can.
          14240 continue
          if (ARRAY(1).eq.0) then ! zero is illegal
             INUM = INUM-1
             cycle
          end if
          if (INUM.gt.1) then ! check for duplicates, save unique codes
             do J = 2,INUM
                if (IPTGRP(NPTGRP,J).eq.ARRAY(1)) then
                   ARRAY(1) = -999 ! if it is a dup, then set flag
                   exit
                end if
             end do
             J = 0
             if (ARRAY(1).eq.-999) then ! skip dups
                INUM = INUM-1
                cycle
             end if
          end if
          IPTGRP(NPTGRP,INUM+1) = INT(ARRAY(1))
       end if
    end do
    IPTGRP(NPTGRP,1) = INUM

    if (LKECHO)write(JOSTND,14250) KEYWRD,-NPTGRP,PTGNAME(NPTGRP),INUM,&
         &(IPTGRP(NPTGRP,J),J = 2,INUM+1)
    go to 10

    !  ==========  OPTION NUMBER 143: ORGANON  ===========================ORGANON

    14300 continue

    call INKORGANON(LKECHO,KEYWRD,DEBUG,LNOTRE)
    goto 10

    !  ==========  OPTION NUMBER 144: SPLEAVE ============================SPLEAVE

    14400 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,206,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if

    !     IF THE SELECTION VALUE IS NOT PRESENT;
    !     THEN:  WRITE ERROR MSG AND SKIP PROCESSING KEYWORD CARD.

    if (.not.LNOTBK(2)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !     SPECIES CODE PROCESSING.

    call SPDECD (2,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10
    PRMS(1) = IS

    !  DEFAULT IS LEAVE THE SPECIES PRMS(2)=1.

    PRMS(2) = 1.
    if (LNOTBK(3))PRMS(2) = ARRAY(3)

    !     SCHEDULE THE ACTIVITY

    call OPNEW(KODE,IDT,206,2,PRMS)
    if (KODE .gt.0) goto 10
    ILEN = 3
    if (IS.lt.0)ILEN = ISPGRP(-IS,92)
    if (PRMS(2).gt.0) then
       if (LKECHO)write(JOSTND,14410) KEYWRD,IDT,KARD(2)(1:ILEN),IS
    else
       if (LKECHO)write(JOSTND,14420) KEYWRD,IDT,KARD(2)(1:ILEN),IS
    end if
    goto 10

    !  ==========  OPTION NUMBER 145: CCADJ ============================CCADJ

    14500 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !    IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !    TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,444,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if

    !    IF THE FIRST PARAMETER IS NOT PRESENT THEN SET OR JUST OUTPUT
    !    THE CURRENT CORRECTION FACTOR.

    if (.not.LNOTBK(1)) then
       if (.not.LNOTBK(2)) then
          ARRAY(2) = CCCOEF
       else
          CCCOEF = ARRAY(2)
       end if
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_BC)
          if (LKECHO)write(JOSTND,14505) KEYWRD,ARRAY(2)
       case(SCHEMA_ON)
          if (LKECHO)write(JOSTND,60088) KEYWRD,ARRAY(2)
       end select
    else
       PRMS(1) = ARRAY(2)

       !       SCHEDULE THE ACTIVITY

       call OPNEW (KODE,IDT,444,1,PRMS)
       if (KODE.gt.0) goto 10
       select case(SCHEMA)
       case(SCHEMA_US,SCHEMA_ON)
          if (LKECHO)write(JOSTND,14510)KEYWRD,IDT,ARRAY(2)
       case(SCHEMA_BC)
          if (LKECHO)write(JOSTND,60089)KEYWRD,IDT,ARRAY(2)
       end select
    end if
    goto 10

    !  ==========  OPTION NUMBER 146: PRMFROST  ==========================PRMFROST

    14600 continue
    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))

    !     IF THE KEYWORD RECORD HAS THE 'PARMS' OPTION, CALL OPNEWC
    !     TO PROCESS IT.

    if (IPRMPT.gt.0) then
       if (IPRMPT.ne.2) then
          call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
          call ERRGRO (.true.,25)
       else
          call OPNEWC (KODE,JOSTND,IREAD,IDT,445,KEYWRD,KARD,&
               &IPRMPT,IRECNT,ICYC)
          call fvsGetRtnCode(IRTNCD)
          if (IRTNCD.ne.0) return
       end if
       goto 10
    end if

    !     IF THE SELECTION VALUE IS NOT PRESENT;
    !     THEN:  WRITE ERROR MSG AND SKIP PROCESSING KEYWORD CARD.

    if (.not.LNOTBK(2)) then
       call KEYDMP (JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO (.true.,4)
       goto 10
    end if

    !     SCHEDULE THE ACTIVITY

    call OPNEW(KODE,IDT,445,1,ARRAY(2))
    if (KODE .gt.0) goto 10
    ONOFF = 'OFF'
    if (ARRAY(2) .eq.1) ONOFF = 'ON '
    if (LKECHO)write(JOSTND,14620) KEYWRD,IDT,ONOFF
    goto 10

    !  ==========  OPTION NUMBER 147: FIAVBC  ==========================FIAVBC

    14700 continue

    !Set merch specs to 0 if FIAVBC has not been called yet.
    if (.not. LFIANVB) then
       LFIANVB = .true.
       !         ZERO OUT ANY USER DEFINED CUBIC FOOT DEFECT
       CFLA0 = 0
       CFLA1 = 1
       CFDEFT = 0
       do ISPC = 1,CFG_MAXSP
          METHC(ISPC) = 10
          DBHMIN(ISPC) = 0.0
          TOPD(ISPC) = 0.0
          STMP(ISPC) = 0.0
          SCFSTMP(ISPC) = 0.0
          SCFMIND(ISPC) = 0.0
          SCFTOPD(ISPC) = 0.0
       end do
    end if

    MRCHLMTS = 0
    CFCTYPE = 'I'
    if (LNOTBK(1)) then
       if (ARRAY(1).eq.0.or. ARRAY(1).eq.1) then
          MRCHLMTS = INT(ARRAY(1))
          if (MRCHLMTS.eq.1) CFCTYPE = 'F'
       else
          if (LKECHO)write(JOSTND,14701) KEYWRD
          call ERRGRO(.true., 42)
       end if
    end if

    !     ABILITY TO MODIFY CFCTYPE REMOVED 04/2026 DWAGNER

    if (LNOTBK(2)) then
       ! CALL ERRORS
       if (LKECHO)write(JOSTND,14702) KEYWRD
       call ERRGRO(.true., 42)
    end if

    if (LKECHO) then
       if (MRCHLMTS .eq.0) then
          write(JOSTND,14711) KEYWRD
       else if (MRCHLMTS .eq.1) then
          write(JOSTND,14712) KEYWRD
       end if
    end if

    !     SPECIES CODE PROCESSING.

    call SPDECD (3,IS,NSP(1,1),JOSTND,IRECNT,KEYWRD,&
         &ARRAY,KARD)
    if (IS.eq.-999) goto 10

    !     IF (IS<0) CHANGE ALL SPECIES IN THE GROUP

    if (IS .lt.0) then
       IGRP = -IS
       IULIM = ISPGRP(IGRP,1)+1
       do IG = 2,IULIM
          IGSP = ISPGRP(IGRP,IG)
          if (LNOTBK(4)) DBHMIN(IGSP) = ARRAY(4)
          if (LNOTBK(5)) TOPD(IGSP) = ARRAY(5)
          if (LNOTBK(6)) STMP(IGSP) = ARRAY(6)
          if (LNOTBK(7)) SCFMIND(IGSP) = ARRAY(7)
          if (LNOTBK(8)) SCFTOPD(IGSP) = ARRAY(8)
          if (LNOTBK(9)) SCFSTMP(IGSP) = ARRAY(9)

          ILEN = ISPGRP(IGRP,92)

          if (LKECHO)write(JOSTND,14740) KEYWRD,KARD(2)(1:ILEN),IGSP,&
               &DBHMIN(IGSP),TOPD(IGSP),STMP(IGSP),&
               &SCFMIND(IGSP),SCFTOPD(IGSP),SCFSTMP(IGSP)

          14720 continue
       end do

       !     IF (IS=0) ALL SPECIES WILL BE CHANGED IN FOLLOWING CODE:

    else if (IS .eq.0) then
       do IS = 1,CFG_MAXSP
          if (LNOTBK(4)) DBHMIN(IS) = ARRAY(4)
          if (LNOTBK(5)) TOPD(IS) = ARRAY(5)
          if (LNOTBK(6)) STMP(IS) = ARRAY(6)
          if (LNOTBK(7)) SCFMIND(IS) = ARRAY(7)
          if (LNOTBK(8)) SCFTOPD(IS) = ARRAY(8)
          if (LNOTBK(9)) SCFSTMP(IS) = ARRAY(9)

          14725 continue
       end do

       if (LKECHO)write(JOSTND,14730) KEYWRD,(ARRAY(I),I = 4,9)

    else

       !     SPECIES CODE IS SPECIFIED (IS>0).

       if (LNOTBK(4)) DBHMIN(IS) = ARRAY(4)
       if (LNOTBK(5)) TOPD(IS) = ARRAY(5)
       if (LNOTBK(6)) STMP(IS) = ARRAY(6)
       if (LNOTBK(7)) SCFMIND(IS) = ARRAY(7)
       if (LNOTBK(8)) SCFTOPD(IS) = ARRAY(8)
       if (LNOTBK(9)) SCFSTMP(IS) = ARRAY(9)

       ILEN = 3

       if (LKECHO)write(JOSTND,14740) KEYWRD,KARD(2)(1:ILEN),IS,&
            &DBHMIN(IS),TOPD(IS),STMP(IS),SCFMIND(IS),&
            &SCFTOPD(IS),SCFSTMP(IS)
    end if
    goto 10

    ! Original report formats. Where a label described different output
    ! in two readers, an additional label preserves the other format.

    95 format(/T12,'THERE WERE',I8,' KEYWORD RECORDS PROCESSED.')
    105 format (/A8,'   PROCESS THE STAND.')
       106 format (T12,'(NOTREES OPTION IS AUTOMATICALLY INVOKED.)')
    120 format (130('-'))
    130 format (/T49,'OPTIONS SELECTED BY DEFAULT'//130('-'))
    133 format (/'TREEFMT    ',A80/T12,A80)
    60000 format (/' TREEFMT    ',A80/T12,A80)
    134 format(T12,'STAND ATTRIBUTES ARE CALCULATED PER ACRE OF ',&
         &'STOCKABLE AREA.  STAND STATISTICS'/&
         &T12,'IN SUMMARY TABLE ARE MULTIPLIED BY ',F5.3,&
         &' TO INCLUDE TOTAL STAND AREA.')
    60001 format(T13,'STAND ATTRIBUTES ARE CALCULATED PER HA OF ',&
         &'STOCKABLE AREA.  STAND STATISTICS'/&
         &T13,'IN SUMMARY TABLE ARE MULTIPLIED BY ',F5.3,&
         &'TO INCLUDE TOTAL STAND AREA.')
    60002 format(T12,'STAND ATTRIBUTES ARE CALCULATED PER HA OF ',&
         &'STOCKABLE AREA.  STAND STATISTICS'/&
         &T12,'IN SUMMARY TABLE ARE MULTIPLIED BY ',F5.3,&
         &'TO INCLUDE TOTAL STAND AREA.')
       139 format (/'STDINFO    FOREST-LOCATION CODE=',I6,&
            &'; HABITAT TYPE=',A10,' (CODE ',I3,')',&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &';',/T12,' SLOPE= ' ,F4.0,'%',&
            &';  ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4,&
            &'; ECOREGION=', A10)
       60003 format (/'STDINFO    FOREST-LOCATION CODE=',I6,&
            &'; HABITAT TYPE=',A10,' (CODE',I3,')',&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &';',/T12,' SLOPE= ' ,F4.0,'%',&
            &'; ELEVATION (100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4)
       60004 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',A10,' (CODE',I3,')',&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &';',/T12,' SLOPE= ' ,F4.0,'%',&
            &'; ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       131 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,';  REFERENCE CODE= ',A4,&
            &'; ECOREGION= ', A10)
       60005 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION (10''S FEET)=',F5.1,'; REFERENCE CODE=',A4)
       60006 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       135 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; ECOLOGICAL UNIT=',A10,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,';  REFERENCE CODE= ',A4,&
            &'; ECOREGION= ', A10)
       60007 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; ECOLOGICAL UNIT=',A10,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,';  REFERENCE CODE= ',A4)
       60008 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; ECOLOGICAL UNIT=',A10,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       138 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,';  REFERENCE CODE= ',A4,&
            &'; ECOREGION= ',A10)
       60009 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,';  REFERENCE CODE= ',A4)
       60010 format (/'STDINFO   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       210 format(/A8,'   SITE INDEX INFORMATION:')
       60011 format(A8,'   SITE INDEX INFORMATION:')
       211 format ((T12,8(A3,'=',F6.0,:,'; '),A,'=',F6.0))
       60012 format ((T12,8(A3,'=',F6.1,:,'; '),A,'=',F6.1))
          212 format(T12,'SITE SPECIES=',A,' CODE=',I5)
          213 format(T12,'SITE SPECIES NOT SPECIFIED.  CODE=',I5)
          214 format(T12,'NOTE: SITE INDEX IS NOT USED IN THIS VARIANT.',&
               &'  VALUES ARE PRINTED FOR INFORMATIONAL PURPOSES.' )
          2141 format(/T12,'SITE INDEX TREE INPUT SUMMARY TABLE:',/,&
               &T12,'SPECIES',2X,'DIAMETER',4X,'HEIGHT',6X,'AGE',5X,'AGE REF',&
               &4X,'PLOT REF',/T12,'-------',2X,'--------',4X,'------',6X,&
               &'---',5X,'-------',4X,'--------')
          60013 format(/,T12,'SITE INDEX TREE INPUT SUMMARY TABLE:',/,&
               &T12,'SPECIES',2X,'DIAMETER',4X,'HEIGHT',6X,'AGE',5X,'AGE REF',&
               &4X,'PLOT REF',/,T12,'-------',2X,'--------',4X,'------',6X,&
               &'---',5X,'-------',4X,'--------')
             2142 format(T11,I3,' (',A2,')',2F10.1,F10.0,3X,A8,2X,A8)
             60014 format(T11,I3,' ('A2,')',2F10.1,F10.0,3X,A8,2X,A8)
    215 format(/,'INVENTORY POINT CROSS REFERENCE ',&
         &'(FVS SEQUENTIAL POINT NUMBER = POINT NUMBER AS ENTERED IN THE',&
         &' INPUT DATA):')
    60015 format(/,' INVENTORY POINT CROSS REFERENCE ',&
         &'(FVS SEQUENTIAL POINT NUMBER = POINT NUMBER AS ENTERED IN THE',&
         &' INPUT DATA):')
    216 format ((8(I3,'=',I8,:,'; '),I3,'=',I8))

    !  **********          SET OPTIONS          **********

    9999 format (/A8)
       1330 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); CROWN WIDTH MULTIPLIER=',F10.4/&
            &T12,'ONLY TREES GREATER THAN OR EQUAL TO ',F7.2,&
            &' AND LESS THAN ',&
            &F7.2,' INCHES DBH ARE AFFECTED.')
       60016 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); CROWN WIDTH MULTIPLIER=',F10.4/&
            &T12,'ONLY TREES GREATER THAN OR EQUAL TO ',F7.2,&
            &' AND LESS THAN ',&
            &F7.2,' CM DBH ARE AFFECTED.')
    1410 format (/A8,'   DATA SET REFERENCE NUMBER=',I3)
       1411 format (T12,A,A,' (CODE= ',I3,') ',A,&
            &' TARGETED FOR SCREENING.')
    1405 format(T12,'ONLY RECORDS WITH DIAMETERS GE',F6.1,&
         &' INCHES OR LT',F6.1,' INCHES WILL BE READ FROM THE DATA.',&
         &/T12,'ALL OTHER INPUT RECORDS WILL BE SCREENED OUT.')
    60017 format(T12,'ONLY RECORDS WITH DIAMETERS GE',F6.1,' CM OR ',&
         &'LT',F6.1,' CM WILL BE READ FROM THE DATA.',&
         &/,T12,'ALL OTHER INPUT RECORDS WILL BE SCREENED OUT.')
    60018 format(T12,'ONLY RECORDS WITH DIAMETERS GE',F6.1,' CM OR ',&
         &'LT',F6.1,' CM WILL BE READ FROM THE DATA.',&
         &/T12,'ALL OTHER INPUT RECORDS WILL BE SCREENED OUT.')
    1420 format (T12,'PLOT SPECIFIC SITE DATA READ FROM TREE RECORDS.')
    1550 format (A80/A80)
    1560 format (T11,A80/T11,A80)
    1610 format (/A8,'   MOUNTAIN PINE BEETLE OPTIONS:')
    1710 format (/A8,'   DOUGLAS-FIR TUSSOCK MOTH OPTIONS:')
    1810 format (/A8,'   WESTERN SPRUCE BUDWORM OPTIONS:')
    1905 format(8F10.0)
       1908 format(/A8,T12,'DEFAULT COEFFICIENTS FOR CROWN WIDTH',&
            &' EQUATIONS REPLACED FOR ALL SPECIES.')
       1918 format(/A8,T12,'DEFAULT COEFFICIENTS FOR CROWN WIDTH',&
            &' EQUATIONS REPLACED FOR SPECIES= ',A,' (CODE= ',I3,').' )
    1925 format(T12,'TRANSITION SIZE = ',F10.2,' INCHES DBH.',&
         &'   EQUATION FORM: C0 + C1*DBH +C2*DBH**C3'/&
         &T12,'COEFFICIENTS FOR TREES THAT ARE SMALLER THAN',&
         &' TRANSITION SIZE:'/T12,' C0= ',F12.5,'  C1= ',F12.5,'  C2= ',&
         &F12.5,'  C3= ',F12.5,/&
         &T12,'COEFFICIENTS FOR TREES THAT ARE LARGER THAN',&
         &' TRANSITION SIZE:'/T12,' C0= ',F12.5,'  C1= ',F12.5,'  C2= ',&
         &F12.5,'  C3= ',F12.5)
    60019 format(T12,'TRANSITION SIZE = ',F10.2,' CM DBH.',&
         &'   EQUATION FORM: C0 + C1*DBH +C2*DBH**C3'/&
         &T12,'COEFFICIENTS FOR TREES THAT ARE SMALLER THAN',&
         &' TRANSITION SIZE:'/T12,' C0= ',F12.5,'  C1= ',F12.5,'  C2= ',&
         &F12.5,'  C3= ',F12.5,/&
         &T12,'COEFFICIENTS FOR TREES THAT ARE LARGER THAN',&
         &' TRANSITION SIZE:'/T12,' C0= ',F12.5,'  C1= ',F12.5,'  C2= ',&
         &F12.5,'  C3= ',F12.5)

    ! PROCESS still uses this format for the final default-design echo.
    2010 format (/A,T12,'BASAL AREA FACTOR= ',F6.1,&
         &'; INVERSE OF FIXED PLOT AREA= ',F6.1,&
         &'; BREAK DBH= ',F6.1/T12,'NUMBER OF PLOTS= ',I5,&
         &'; NON-STOCKABLE PLOTS= ',I5,&
         &'; STAND SAMPLING WEIGHT=',F12.5/T12,&
         &'PROPORTION OF STAND CONSIDERED STOCKABLE= ',F6.3)
    2210 format (/A8,'   TOTAL FIXED PLOT AREA=',F10.3)
    2310 format (/A8,'   DIAMETER GROWTH DATA TYPE CODE= ',I1,&
         &', ',F4.1,' YEAR MEASUREMENT PERIOD;' /&
         &T12,'HEIGHT GROWTH DATA TYPE CODE  = ',I1,&
         &', ',F4.1,' YEAR MEASUREMENT PERIOD;'/&
         &T12,'MORTALITY MEASUREMENT PERIOD  =',F4.1)
    60020 format (/A8,'   DIAMETER GROWTH DATA TYPE CODE= ',I1,&
         &', ',I3,' YEAR MEASUREMENT PERIOD;' /&
         &T12,'HEIGHT GROWTH DATA TYPE CODE  = ',I1,&
         &', ',I3,' YEAR MEASUREMENT PERIOD;'/&
         &T12,'MORTALITY MEASUREMENT PERIOD  =',I2)
          2401 format('           STDINFO FIELD 9, STAND ORIGIN CODE OF ',&
               &I3,&
               &' INVALID.  DEFAULT CODE OF 0 (NATURAL ORIGIN) ',&
               &'WILL BE USED.')
       2411 format (/A8,'   FOREST-LOCATION CODE=',I6,&
            &'; HABITAT TYPE=',A10,' (CODE ',I3,')',&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &';',/T12,' SLOPE= ' ,F4.0,'%',&
            &';  ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4,&
            &'; ECOREGION= ', A10, '; STAND ORIGIN=', I2)
       60021 format (/A8,'   FOREST-LOCATION CODE=',I6,&
            &'; HABITAT TYPE=',A10,' (CODE ',I3,')',&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &';',/T12,' SLOPE= ' ,F4.0,'%',&
            &';  ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4)
       60022 format (/A8,'   FOREST-LOCATION CODE=',I6,&
            &'; HABITAT TYPE=',A10,' (CODE ',I3,')',&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &';',/T12,' SLOPE= ' ,F4.0,'%',&
            &';  ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       2412 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4,&
            &'; ECOREGION= ', A10,'; STAND ORIGIN=', I2)
       60023 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(10''S FEET)=',F5.1,'; REFERENCE CODE= ',A4)
       60024 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       2413 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; ECOLOGICAL UNIT=',A10,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4,&
            &'; ECOREGION= ', A10,'; STAND ORIGIN=', I2)
       60025 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; ECOLOGICAL UNIT=',A10,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4)
       60026 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; ECOLOGICAL UNIT=',A10,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       2410 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4,&
            &'; ECOREGION= ', A10,'; STAND ORIGIN=', I2)
       60027 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION(100''S FEET)=',F5.1,'; REFERENCE CODE= ',A4)
       60028 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
    2510 format (T12,'STAND ID= ',A,8X,A)
    2610 format (/A8,'   INVENTORY YEAR=',I5)
    2910 format (/A8,'   NO SUMMARY OUTPUT WILL BE WRITTEN.')
    3110 format (/A8,'   SUMMARY OUTPUT WILL BE WRITTEN TO ',&
         &'FILE REFERENCED BY NUMBER ',I2)
    3810 format (/A8,'   DATE/CYCLE=',I5,&
         &'; PROPORTION OF SELECTED TREES REMOVED=',F6.3)
    3820 format (T12,'TREES CODED ',I4,' ARE SELECTED.')
    3910 format(/A8,'   DATE/CYCLE=',I5,'; MINIMUM ',A,F8.1,&
         &'; MAXIMUM ',A,F8.1,&
         &'; PROPORTION OF SELECTED TREES REMOVED=',F6.3)
       3920 format (T12,A,A,' (CODE= ',I3,') ',A,&
            &' TARGETED FOR THIS CUT.')
    3930 format(T12,'RESIDUAL CLASS TPA =',F8.1,&
         &' RESIDUAL CLASS BA =',F8.1)
    60029 format(T12,'RESIDUAL CLASS TPH =',F8.1,&
         &' RESIDUAL CLASS BA =',F8.1)
    4062 format(/A8,'   STATISTICAL DESCRIPTION OF INPUT DATA WILL',&
         &' BE PROVIDED; CONFIDENCE LIMITS AT ',F4.2,' LEVEL.')
    4069 format(11X,'SPECIFIED PROBABILITY LEVEL IS INVALID; 0.05 WILL',&
         &' BE USED.')
       4082 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,' (CODE= ',&
            &I3,'); LOWER TREE-HEIGHT LIMIT=',F5.1,'; UPPER LIMIT=',F5.1/&
            &T12,'PROBABILITY (',A8,') FOR TREES WITHIN ',&
            &'THE HEIGHT LIMITS=',F10.3)
       4083 format (T12,'AVERAGE PROPORTION OF ',A,' LOST=',F6.3,&
            &'; STD DEV=',F6.3)
    4095 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2,&
         &'; PROPORTION OF SELECTED TREES REMOVED=',F6.3/&
         &T12,'DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' INCHES, AND'/&
         &T12,'HEIGHT OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' FEET.')
    60030 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2,&
         &'; PROPORTION OF SELECTED TREES REMOVED=',F6.3/&
         &T12,'DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' CMS, AND'/&
         &T12,'HEIGHT OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' METERS.')
    60031 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2,&
         &'; PROPORTION OF SELECTED TREES REMOVED=',F6.3/&
         &T12,'DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' CM, AND'/&
         &T12,'HEIGHT OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' M.')
       4531 format (/A8,'   KEYWORD REQUEST HAS BEEN RECOGNIZED BUT HAS ',&
            &'BEEN DEACTIVIATED BY A PREVIOUS CALL TO USE FIAVBC ',&
            &'FOR COMPUTATION OF CUBIC FOOT VOLUMES')
       4532 format(/A8,'   A DEPRECATED VOLUME CALCULATION METHOD ',&
            &'(VOLUME METHOD ', I6,') HAS BEEN REQUESTED. ',/T12,&
            &'METHOD CODE 6 (NATIONAL VOLUME ESTIMATOR LIBRARY) ',&
            &'WILL BE USED FOR COMPUTATION OF CUBIC FOOT VOLUMES')
       4520 format (/A8,'   THE FOLLOWING MERCHANTABILITY ',&
            &'STANDARDS HAVE BEEN CHANGED FOR ALL SPECIES:')
       4521 format (T22,'MINIMUM DBH =',F6.2)
       4522 format (T22,'TOP DIAMETER=',F6.2)
       4523 format (T22,'STUMP HEIGHT=',F6.2)
       4524 format (T22,'FORM CLASS  =',F6.2)
       4525 format (T22,'METHOD OF VOLUME CALCULATION IS ',F5.0)
       4526 format (T22,'LOG LENGTH  =',F6.2)
       4527 format (T22,'CUBIC FOOT SAWLOG MIN DBH=',F6.2)
       60032 format (T22,'TOP DIAMETER CAN NOT BE MODIFIED. IT WILL BE ',&
            &'SET TO DEFAULT VALUE')
       4528 format (T22,'CUBIC FOOT SAWLOG TOP DIAMETER=',F6.2)
       60033 format (T22,'TOP DIAMETER CAN NOT BE MODIFIED. IT WILL BE ',&
            &'SET TO DEFAULT VALUE BASED ON NATIONAL FOREST AND SPECIES')
       4529 format (T22,'CUBIC FOOT SAWLOG STUMP HT=',F6.2)
          4534 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
               &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
               &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2,/T12,&
               &'LOG LENGTH=',F6.2)
          4535 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
               &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
               &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2,/T12,&
               &'FORM CLASS=',F6.2,'; MINIMUM SAWLOG CUBIC DBH=', F6.2,&
               &'; SAWLOG CUBIC TOP DIAMETER=',F6.2,&
               &'; SAWLOG CUBIC STUMP HT=',F6.2)
          60034 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
               &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
               &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2,/T12,&
               &'FORM CLASS=',F6.2)
          4537 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
               &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
               &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2,/T12,&
               &'FORM CLASS=',F6.2)
       60035 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
            &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
            &'; TOP DIAMETER'/,T12,'CAN NOT BE MODIFIED. IT WILL BE ',&
            &'SET TO DEFAULT VALUE; STUMP HEIGHT=',F6.2,&
            &' FORM CLASS=',F6.2)
       60036 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
            &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
            &'; TOP DIAMETER'/T12,'CAN NOT BE MODIFIED. IT WILL BE ',&
            &'SET TO DEFAULT VALUE; STUMP HEIGHT=',F6.2,&
            &' FORM CLASS=',F6.2)
       4536 format (T12,'METHOD OF VOLUME CALCULATION IS ',I6)
          4574 format(/A8,'   DATE/CYCLE=',I5,'; ALL SPECIES (CODE= 0)',&
               &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'LOG LENGTH=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
          4575 format(/A8,'   DATE/CYCLE=',I5,'; ALL SPECIES (CODE= 0)',&
               &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,' FORM CLASS=',F6.2,&
               &'; METH OF VOL CALC=',F6.0,'; SAWLOG CUBIC MIN DBH=',&
               &F6.2,'; SAWLOG CUBIC TOP DIA=',F6.2,&
               &'; SAWLOG CUBIC STUMP HT=',F6.2)
          60037 format(/A8,'   DATE/CYCLE=',I5,'; ALL SPECIES (CODE= 0)',&
               &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,' FORM CLASS=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
          4576 format(/A8,'   DATE/CYCLE=',I5,'; ALL SPECIES (CODE= 0)',&
               &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,' FORM CLASS=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
          4544 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'LOG LENGTH=',F6.2,&
               &';  METH OF VOL CALC=',F6.0)
          4545 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'FORM CLASS=',F6.2,&
               &';  METH OF VOL CALC=',F6.0,'; SAWLOG CUBIC MIN DBH=',&
               &F6.2,'; SAWLOG CUBIC TOP DIA=',F6.2,&
               &'; SAWLOG CUBIC STUMP HT=',F6.2)
          60038 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'FORM CLASS=',F6.2,&
               &';  METH OF VOL CALC=',F6.0)
          4546 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'FORM CLASS=',F6.2,&
               &';  METH OF VOL CALC=',F6.0)
       4601 format(/A8,'   A DEPRECATED BOARD FOOT ',&
            &'VOLUME CALCULATION METHOD ',&
            &'(VOLUME METHOD ', I6,') HAS BEEN REQUESTED. ' ,/T12,&
            &'METHOD CODE 6 (NATIONAL VOLUME ESTIMATOR LIBRARY)' ,&
            &'WILL BE USED FOR COMPUTATION OF BOARD FOOT VOLUMES')
       4620 format (/A8,'   THE FOLLOWING MERCHANTABILITY ',&
            &'STANDARDS HAVE BEEN CHANGED FOR ALL SPECIES:')
       60039 format (/1X,A8,'   THE FOLLOWING MERCHANTABILITY ',&
            &'STANDARDS HAVE BEEN CHANGED FOR ALL SPECIES:')
       4621 format (T22,'MINIMUM DBH =',F6.2)
       4623 format (T22,'STUMP HEIGHT=',F6.2)
       4624 format (T22,'FORM CLASS  =',F6.2)
       4625 format (T22,'METHOD OF VOLUME CALCULATION IS ',F5.0)
       4626 format (T22,'LOG LENGTH  =',F6.2)
          4634 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
               &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
               &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2/T12,&
               &'LOG LENGTH=',F6.2)
          4635 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
               &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
               &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2/T12,&
               &'FORM CLASS=',F6.2)
          4674 format(/A8,'   DATE/CYCLE=',I5,'; ALL SPECIES (CODE= 0)',&
               &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2/T12,'LOG LENGTH=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
          4675 format(/A8,'   DATE/CYCLE=',I5,'; ALL SPECIES (CODE= 0)',&
               &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2/T12,'FORM CLASS=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
          4645 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'LOG LENGTH=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
          4646 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
               &'; STUMP HEIGHT=',F6.2,/T12,'FORM CLASS=',F6.2,&
               &'; METH OF VOL CALC=',F6.0)
    4910 format (/A8,'   REGENERATION ESTABLISHMENT OPTIONS:')
    5011 format (/A8,'   DATE/CYCLE=',I5,'; CUTTING MUST EXCEED ',&
         &'THE FOLLOWING:',/,29X,F8.1,' SQFT BASAL AREA,',F8.1,&
         &' TOTAL CUFT,',F6.1,' MERCH CUFT,',&
         &F8.1,' SAWLOG CUFT, AND', F8.1, ' MERCH BDFT')
       60040 format (/A8,'   DATE/CYCLE=',I5,'; CUTTING MUST EXCEED ',&
            &'THE FOLLOWING:',/,29X,F8.1,' MERCH M3/HA,',F8.1,&
            &' MERCH BDFT,',F6.1,' M2/HA BASAL AREA, AND',&
            &F8.1,' TOTAL M3/HA.')
       60041 format (/A8,'   DATE/CYCLE=',I5,'; CUTTING MUST EXCEED ',&
            &'THE FOLLOWING:',/,29X,F8.1,' MERCH M3,',F8.1,&
            &' MERCH BDFT,',F6.1,' M2 BASAL AREA, AND',&
            &F8.1,' TOTAL M3.')
    5160 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,' (CODE=',&
         &I3,'); THINNING SELECTION PRIORITY=',F6.0)
       5210 format(/A8,'   PREVIOUS CODES:',&
            &((T32,10('''',A4,''';'),'''',A4,''''))/)
       5250 format  (20A4)
       5260 format (T12,'NEW CODES:',&
            &((T32,10('''',A4,''';'),'''',A4,''''))/)
    5275 format(/A8,'   PREVIOUS CODE FOR SPECIES= ',A,' (CODE= ',I3,&
         &') IS= ''',A4,'''')
    5280 format(T17,'NEW CODE FOR SPECIES= ',A,' (CODE= ',I3,&
         &') IS= ''',A4,'''')
    5410 format (/A8,'   PROPORTION OF SELECTED TREES REMOVED=',&
         &F6.3,' (REPLACES THE DEFAULT)')
    5610 format (/A8,'   LARGE TREE DIAMETER GROWTH MODELS ',&
         &'ARE MODIFIED WITH CORRECTION TERMS PRIOR TO CALIBRATION.')
    5650 format (8F10.0)
    5660 format (T12,'LARGE TREE DIAMETER GROWTH MODEL ',&
         &'CORRECTION TERMS BY SPECIES:')
    5670 format((T12,7(A2,' =',F5.2,:,'; '),A2,' =',F5.2))
    5910 format (/A8,'   RANDOM VARIATION THAT IS ADDED TO PREDICTED ',&
         &'DIAMETER GROWTH IS BOUNDED TO ',F4.1,' STANDARD DEVIATIONS.')
    5920 format (T12,'NO RANDOM VARIATION IS ADDED TO DIAMETER ',&
         &'GROWTH PREDICTIONS.')
    6030 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE= ',&
         &I3,'); MULTIPLIER=',F10.4)
       6131 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
            &' (CODE= ',I3,'); MULTIPLIER=',F10.2)
       6130 format (T12,'ONLY TREES GREATER THAN ',F7.2,&
            &' AND LESS THAN ',F7.2,' INCHES DBH ARE AFFECTED.')
       60042 format (T12,'ONLY TREES GREATER THAN ',F7.2,&
            &' AND LESS THAN ',F7.2,' CM DBH ARE AFFECTED.')
    6310 format (/A8,'   RANDOM SEED IS:',F14.1)
    6610 format (/A8,'   NUMBER OF TRIPLES LIMITED TO',I3)
    6810 format (/A8,'   MAXIMUM BASAL AREA=',F10.2)
    6910 format (/A8,'   LARGE TREE HEIGHT GROWTH MODELS ',&
         &'ARE MODIFIED WITH CORRECTION TERMS PRIOR TO CALIBRATION.')
    6920 format (T12,'LARGE TREE HEIGHT GROWTH MODEL ',&
         &'CORRECTION TERMS BY SPECIES:')
    7105 format (A4)
    7110 format (T12,'MANAGEMENT ID= ',A4)
    7330 format (/A8,'   DATE/CYCLE=',I5,&
         &'; TREE SUBCLASS MULTIPLIER=',F6.1,&
         &'; SPECIAL TREE STATUS MULTIPLIER=',F8.1,&
         &';',/T12,'POINT BASAL AREA MULTIPLIER=',F8.1,&
         &'; POINT CCF MULTIPLIER=',F8.1,&
         &'; POINT TPA MULTIPLIER=',F8.1)
    60043 format (/A8,'   DATE/CYCLE=',I5,&
         &'; TREE SUBCLASS MULTIPLIER=',F6.1,&
         &'; SPECIAL TREE STATUS MULTIPLIER=',F8.1,&
         &';',/T12,'POINT BASAL AREA MULTIPLIER=',F8.1,&
         &'; POINT CCF MULTIPLIER=',F8.1,&
         &'; POINT TPH MULTIPLIER=',F8.1)
    7510 format (/A8,'   SMALL TREE HEIGHT GROWTH MODELS ',&
         &'ARE MODIFIED WITH CORRECTION TERMS PRIOR TO CALIBRATION.')
    7520 format (T12,'SMALL TREE HEIGHT GROWTH MODEL ',&
         &'CORRECTION TERMS BY SPECIES:')
    7710 format(/A8,'   BLISTER RUST KEYWORDS:')
    7910 format (/A8,'   SUMMARY TABLE WILL BE PRINTED TO DATA SET ',&
         &'REFERENCE NUMBER ',I5,' AS RUN PROGRESSES.')
    8410 format (/A8,'   NO PROJECTABLE TREE RECORDS EXPECTED.')
    8720 format (/A8,'   CLOSE DATA SET REFERENCE NUMBER = ',I5,/,&
         &T12,'INPUT RETURNED TO FILE ASSIGNED TO REFERENCE NUMBER =',I5)
    60044 format (/A8,'   DATA SET REFERENCE NUMBER = ',I5)
    8810 format (/A8,'   SCREEN OUTPUT DEACTIVATED.')
    8910 format (/A8,'   ROOT DISEASE MODEL IS OBSOLETE, USE',/,&
         &' WESTERN ROOT DISEASE MODEL VER. 3.0:')
       9030 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); MORTALITY RATE=',F10.4/&
            &T12,'ONLY TREES GREATER THAN ',F7.2,' AND LESS THAN ',&
            &F7.2,' INCHES DBH ARE AFFECTED.'/T12,'TYPE CODE = ',&
            &F3.0,'; (0=REPLACE MODEL PREDICTION, 1=ADD TO MODEL',&
            &' PREDICTION, 2=USE MAXIMUM RATE, 3=MULTIPLY MODEL BY).')
       60045 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); MORTALITY RATE=',F10.4/&
            &T12,'ONLY TREES GREATER THAN ',F7.2,' AND LESS THAN ',&
            &F7.2,' CM DBH ARE AFFECTED.'/T12,'TYPE CODE = ',&
            &F3.0,'; (0=REPLACE MODEL PREDICTION, 1=ADD TO MODEL',&
            &' PREDICTION, 2=USE MAXIMUM RATE, 3=MULTIPLY MODEL BY).')
             9032 format(T12,'FIXMORT MORTALITY CONCENTRATION CODE = ',F4.0,&
                  &'; (BY POINT)')
             9033 format(T12,'FIXMORT MORTALITY CONCENTRATION CODE = ',F4.0,&
                  &'; (BY SIZE: SMALLEST TO LARGEST DBH)')
             9034 format(T12,'FIXMORT MORTALITY CONCENTRATION CODE = ',F4.0,&
                  &'; (BY POINT BY SIZE: SMALLEST TO LARGEST DBH)')
             9035 format(T12,'FIXMORT MORTALITY CONCENTRATION CODE = ',F4.0,&
                  &'; (BY SIZE: LARGEST TO SMALLEST DBH)')
             9036 format(T12,'FIXMORT MORTALITY CONCENTRATION CODE = ',F4.0,&
                  &'; (BY POINT BY SIZE: LARGEST TO SMALLEST DBH)')
             9037 format(T12,'FIXMORT MORTALITY CONCENTRATION CODE = ',F4.0,&
                  &'; (CODE NOT RECOGNIZED, IT WILL BE IGNORED)')
    9101 format(/A8)
          9104 format(/8X,'   MAXIMUM PERMISSABLE STAND DENSITY INDEX',&
               &' WILL BE CHANGED FOR ALL SPECIES ; MAX SDI=',F6.0)
          9108 format (/8X,'   MAXIMUM PERMISSABLE STAND DENSITY INDEX',&
               &' WILL BE CHANGED FOR SPECIES= ',A,' (CODE= ',I3,&
               &'); MAX SDI=',F6.0)
    9109 format (T12,&
         &'PERCENT OF MAX SDI TO',&
         &' INVOKE DENSITY RELATED MORTALITY=',F5.1,'; PERCENT OF MAX',&
         &' SDI WHERE STAND REACHES MAX DENSITY=',F5.1)
             9116 format(8X,'   STAGNATION EFFECTS INDICATOR',&
                  &' WILL BE CHANGED FOR ALL SPECIES ; INDICATOR =',F4.0)
             9117 format (8X,'   STAGNATION EFFECTS INDICATOR',&
                  &' WILL BE CHANGED FOR SPECIES= ',A,' (CODE= ',I3,&
                  &'); INDICATOR =',F4.0)
          9120 format(8X,'   STAGNATION EFFECTS NOT USED IN THIS VARIANT.')
    9310 format (/A8,'   ARMA(1,1) SERIAL CORRELATION PARAMETERS:',&
         &' PHI=',F5.2,'; THETA=',F5.2)
          9618 format(/A8,'   SITE CODE CHANGED FOR ALL SPECIES; ',&
               &' SITE CODE FOR LARGE AND SMALL TREES=',F8.1)
       9610 format(/A8,'   SITE INDEX SPECIES= ',A,' (CODE= ',I3,&
            &');  SITE CODE FOR LARGE AND SMALL TREES=',F8.1)
          9611 format(8X,'   SITE INDEX SPECIES WILL BE USED AS THE SITE',&
               &' SPECIES.')
          9620 format(8X,'   FIELD 2 OF THE SITECODE KEWORD IS LESS',&
               &' THAN 8 AND WILL BE INTERPRETED AS A DUNNING CODE.')
    9710 format(/A8,'   MISTLETOE KEYWORDS:')
    9854 format(/A8,'   DATE/CYCLE=',I5,';  SPECIES=',A,' (CODE= ',I3,&
         &');  MULTIPLIER=',F7.2,';  LOWER DBH=',F6.1,';  UPPER DBH=',F6.1,&
         &';  DUB FLAG=',F6.0)
    9902 format(/A8,'   THIS KEYWORD IS NO LONGER ACTIVE')
    9951 format(/A8,'   THIS KEYWORD IS NO LONGER ACTIVE')
    9977 format (/A8,'   ANNOSUS ROOT DISEASE MODEL IS OBSOLETE, USE',/&
         &' WESTERN ROOT DISEASE MODEL VER. 3.0:')
    9987 format (/A8,'   DOUGLAS-FIR BEETLE OPTIONS:')
    9997 format (/A8,'   WESTERN ROOT DISEASE MODEL OPTIONS:')
    10110 format (/A8,'   DATE/CYCLE=',I5,&
         &'; PROPORTION OF HARVESTED STEMS LEFT IN STAND = ',F6.4/T12,&
         &'PROPORTION OF NON-REMOVED HARVEST THAT IS DOWN = ',F6.4/T12,&
         &'PROPORTION OF CROWNS REMAINING IN STAND FROM ',&
         &'REMOVED STEMS = ',F6.4)
    60046 format (/A8,'   DATE/CYCLE=',I5,&
         &'; PROPORTION OF HARVESTED STEMS LEFT IN STAND = ',F6.4/T12,&
         &'PROPORTION OF NON-REMOVED HARVEST THAT IS DOWN = ',F6.4/T12,&
         &'PROPORTION OF CROWNS REMAINING IN STAND FROM ',&
         &'REMOVED STEMS =',F6.4)
    10210 format (/A8,'   FIRE MODEL KEYWORDS:')
       10430 format(/A8,'   MODEL TYPE =',I5)
       10450 format(T12,'(SEE MODTYPE KEYWORD DISCUSSION FOLLOWING',&
            &' --- PROCESS --- KEYWORD.)')
    10455 format(/A8,T12,'FOREST TYPE =',I5)
    10605 format(/A8,'   DATE/CYCLE=',I5,';  METHOD=',F5.0,&
         &';  FEET=',F7.2,';  MAX CR REMOVAL PROPORTION=',F6.1,&
         &';'/T12,'SPECIES=',A,' (CODE= ',I3,&
         &');  LOWER DBH=',F6.1,';  UPPER DBH=',F6.1)
    60047 format(/A8,'   DATE/CYCLE=',I5,';  METHOD=',F5.0,&
         &';  M=',F7.2,';  MAX CR REMOVAL PROPORTION=',F6.1,&
         &';'/T12,'SPECIES=',A,' (CODE= ',I3,&
         &');  LOWER DBH=',F6.1,';  UPPER DBH=',F6.1)
       11030 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); DIAMETER GROWTH MULTIPLIER=',F10.4/&
            &T12,'ONLY TREES GREATER THAN OR EQUAL TO ',F7.2,&
            &' AND LESS THAN ',&
            &F7.2,' INCHES DBH ARE AFFECTED.')
       60048 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); DIAMETER GROWTH MULTIPLIER=',F10.4/&
            &T12,'ONLY TREES GREATER THAN OR EQUAL TO ',F7.2,&
            &' AND LESS THAN ',&
            &F7.2,' CM DBH ARE AFFECTED.')
       11130 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); HEIGHT GROWTH MULTIPLIER=',F10.4/&
            &T12,'ONLY TREES GREATER THAN OR EQUAL TO ',F7.2,&
            &' AND LESS THAN ',&
            &F7.2,' INCHES DBH ARE AFFECTED.')
       60049 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES=',A,' (CODE=',&
            &I3,'); HEIGHT GROWTH MULTIPLIER=',F10.4/&
            &T12,'ONLY TREES GREATER THAN OR EQUAL TO ',F7.2,&
            &' AND LESS THAN ',&
            &F7.2,' CM DBH ARE AFFECTED.')
    11220 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2)
    60050 format (A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2)
       11221 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60051 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       60052 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' CM OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       11222 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60053 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       60054 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' CM OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       11223 format(T12,'CUTTING WILL BE DISTRIBUTED THROUGHOUT THE ',&
            &'SPECIFIED DIAMETER CLASS.')
       11224 format(T12,'CUTTING WILL BE FROM BELOW IN THE SPECIFIED ',&
            &'DIAMETER CLASS.')
       11225 format(T12,'CUTTING WILL BE FROM ABOVE IN THE SPECIFIED ',&
            &'DIAMETER CLASS.')
    11310 format (/A8,'   LATITUDE =',F9.4,';  LONGITUDE = ',F9.4,&
         &';  STATE CODE = ',I2,';  COUNTY CODE = ',I3)
    11520 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2)
       11521 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60055 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       11522 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60056 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       11523 format(T12,'CUTTING WILL BE DISTRIBUTED THROUGHOUT THE ',&
            &'SPECIFIED DIAMETER CLASS.')
       11524 format(T12,'CUTTING WILL BE FROM BELOW IN THE SPECIFIED ',&
            &'DIAMETER CLASS.')
       11525 format(T12,'CUTTING WILL BE FROM ABOVE IN THE SPECIFIED ',&
            &'DIAMETER CLASS.')
    11610 format (/A8,'   ECONOMIC EXTENSION KEYWORDS:')
    11710 format (/A8,'   DATABASE KEYWORDS:')

    11909 format(/T12,'DEFECT PERCENTAGES READ AS PART OF THE ',&
         &'TREE RECORD INPUT FOR ALL SPECIES WILL BE IGNORED.')
             60057 format(/T12,'DEFECT PERCENTAGES READ AS PART OF THE TRE',&
                  &'E RECORD INPUT FOR ALL SPECIES WILL BE IGNORED.')

    11912 format(/A8,T12,'PULPWOOD VOLUME DEFECT',&
         &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60058 format(/A8,T12,'PULPWOOD VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11913 format(/A8,T12,'SAWLOG VOLUME DEFECT',&
         &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60059 format(/A8,T12,'SAWLOG VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11920 format(/A8,T12,'CUBIC FOOT VOLUME DEFECT',&
         &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60060 format(/A8,T12,'CUBIC METER VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             60061 format(/A8,T12,'CUBIC FOOT VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11921 format(/A8,T12,'BOARD FOOT VOLUME DEFECT',&
         &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60062 format(/A8,T12,'BOARD VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             60063 format(/A8,T12,'BOARD FOOT VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11932 format(/A8,T12,'PULPWOOD VOLUME DEFECT PROPORTIONS ',&
         &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60064 format(/A8,T12,'PULPWOOD VOLUME DEFECT PROPORTIONS ',&
                  &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11933 format(/A8,T12,'SAWLOG VOLUME DEFECT PROPORTIONS HAVE ',&
         &'BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60065 format(/A8,T12,'SAWLOG VOLUME DEFECT PROPORTIONS HAVE ',&
                  &'BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             60066 format(/A8,T12,'SAWLOG VOLUME DEFECT ',&
                  &'PROPORTIONS HAVE BEEN CHANGED FOR SPECIES:',A,&
                  &' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11934 format(/A8,T12,'CUBIC FOOT VOLUME DEFECT PROPORTIONS ',&
         &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60067 format(/A8,T12,'CUBIC METER VOLUME DEFECT PROPORTIONS ',&
                  &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             60068 format(/A8,T12,'CUBIC FOOT VOLUME DEFECT PROPORTIONS ',&
                  &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11935 format(/A8,T12,'BOARD FOOT VOLUME DEFECT PROPORTIONS ',&
         &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
         &/T12,' 5 INCH TREES=',F6.2,'; 10 INCH TREES=',F6.2,&
         &'; 15 INCH TREES=',F6.2,/T12,'20 INCH TREES=',F6.2,&
         &'; 25 INCH TREES=',F6.2,'; 30 INCH TREES=',F6.2,/T12,&
         &'35 INCH TREES=',F6.2,'; 40 INCH AND LARGER TREES=',F6.2)
             60069 format(/A8,T12,'BOARD VOLUME DEFECT PROPORTIONS ',&
                  &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             60070 format(/A8,T12,'BOARD FOOT VOLUME DEFECT PROPORTIONS ',&
                  &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)

    11940 format(/A8,T12, 'CUBIC FOOT VOLUME DEFECT ',&
         &'MODIFICATION HAS BEEN DISABLED DUE TO PREVIOUS CALL TO ',&
         &'FIAVBC.')

    11941 format(/A8,T12, 'CUBIC FOOT VOLUME DEFECT ',&
         &'MODIFICATION HAS BEEN DISABLED ',&
         &'DUE TO PREVIOUS CALL TO FIAVBC.'/,T12,&
         &'BOARD FOOT VOLUME DEFECT MODIFICATIONS STILL PERMITTED')
    12110 format(/A8,'   DATA BASE CONTROL NUMBER=',A)
       12215 format (/A8,'   DATE/CYCLE=',I5,'; TREES WITH A DMR OF 1-6',&
            &' WILL BE REMOVED.')
       12220 format (/A8,'   DATE/CYCLE=',I5,'; TREES WITH A DMR OF',F5.0,&
            &' WILL BE REMOVED.')
    12225 format(T12,&
         &'DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' INCHES.',&
         &' PROPORTION OF SELECTED TREES REMOVED= ',F6.3)
    60071 format(T12,&
         &'DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
         &F5.1,' CM.',&
         &' PROPORTION OF SELECTED TREES REMOVED= ',F6.3)
       12315 format(/A8,'   SPECIES= ALL (CODE=  0',&
            &');  DBH=',F6.1,';  MORTALITY PROPORTION=',F7.4,&
            &';  DBH USE CODE=',I2,';  HT=',F6.1)
       12320 format(/A8,'   SPECIES= ',A,' (CODE= ',I3,&
            &');  DBH=',F6.1,';  MORTALITY PROPORTION=',F7.4,&
            &';  DBH USE CODE=',I2,';  HT=',F6.1)
    12420 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2)
       12421 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60072 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       12422 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60073 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       12423 format(T12,'CUTTING WILL BE DISTRIBUTED THROUGHOUT THE ',&
            &'SPECIFIED DIAMETER CLASS.')
       12424 format(T12,'CUTTING WILL BE FROM BELOW IN THE SPECIFIED ',&
            &'DIAMETER CLASS.')
       12425 format(T12,'CUTTING WILL BE FROM ABOVE IN THE SPECIFIED ',&
            &'DIAMETER CLASS.')
       12502 format (/,'CARD NUM =',I5,'; KEYWORD FIELD = ',A8,&
            &'   GROUP NAME: ',A10)
       60074 format (/,' CARD NUM =',I5,'; KEYWORD FIELD = ',A8,&
            &'   GROUP NAME: ',A10)
    12535 format(/A8,'   GROUP NUMBER:',I4,'  GROUP NAME: ',A10,&
         &'  NUMBER OF SPECIES IN THIS GROUP:',I3,'  SPECIES:')
    12540 format((T12,9(I3,' =',A2,:,'; '),I3,' =',A2))
    12610 format (/A8,'   INDIVIDUAL STAND WWPB MODEL OPTIONS:')
       12708 format(/A8)
          12709 format (T12,A,A,' (CODE= ',I3,') ',A,&
               &' TARGETED FOR SCREENING.')
       12710 format(T12,'ONLY RECORDS WITH DIAMETERS GE',F6.1,&
            &' INCHES OR LT',F6.1,' INCHES WILL BE READ FROM THE DATA.',/,&
            &T12,'ALL OTHER INPUT RECORDS WILL BE SCREENED OUT.')
       60075 format(T12,'ONLY RECORDS WITH DIAMETERS GE',F6.1,&
            &' CM OR LT',F6.1,' CM WILL BE READ FROM THE DATA.',/,&
            &T12,'ALL OTHER INPUT RECORDS WILL BE SCREENED OUT.')
       12812 format (T12,A,A,I3,' TARGETED FOR THIS CUT.')
       60076 format (T12,A,A,I3' TARGETED FOR THIS CUT.')
       12816 format(T12,'POINT THINNING RESIDUAL ATTRIBUTE IS MISSING ',&
            &'OR INVALID.')
       12824 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (TREES PER ACRE).')
       60077 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (TREES PER HA).')
       60078 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (TREES PER HECTARE).')
       12825 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (BASAL AREA PER ACRE).')
       60079 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (BASAL AREA PER HA).')
       60080 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (BASAL AREA PER HECTARE).')
       12826 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (STAND DENSITY INDEX).')
       12827 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (PERCENT CANOPY COVER).')
       12828 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (CURTIS RELATIVE DENSITY).')
       12829 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (SILVAH RELATIVE DENSITY).')
       60081 format(/A8,'   DATE/CYCLE=',I5,&
            &'; POINT NUMBER=',F5.0,'; POINT THINNING RESIDUAL ATTRIBUTE=',&
            &F5.0,' (SILVA RELATIVE DENSITY).')
    12920 format (/A8,'   DATE/CYCLE=',I5,'; RESIDUAL=',F8.2)
       12921 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60082 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T13,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       60083 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED WILL BE ',&
            &'COMPUTED BY THE MODEL'/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       12922 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' INCHES.')
       60084 format(T12,&
            &'PROPORTION OF SELECTED TREES REMOVED= ',F6.3,';',/,&
            &T12,'SPECIES=',A,' (CODE=',I3,');',&
            &' DBH OF REMOVED TREES WILL RANGE FROM ',F5.1,' TO ',&
            &F5.1,' CM.')
       12923 format(T12,'CUTTING WILL BE DISTRIBUTED THROUGHOUT THE ',&
            &'SPECIFIED DIAMETER CLASS,')
       12924 format(T12,'CUTTING WILL BE FROM BELOW IN THE SPECIFIED ',&
            &'DIAMETER CLASS,')
       12925 format(T12,'CUTTING WILL BE FROM ABOVE IN THE SPECIFIED ',&
            &'DIAMETER CLASS,')
    12926 format(T12,'ON THE POINT SPECIFIED WITH THE SETPTHIN ',&
         &'KEYWORD PRIOR TO THIS THINNING REQUEST.')
    13310 format(/A8,'   KEYWORDS WILL **NOT** BE ECHOED TO THE MAIN',&
         &' OUTPUT FILE.')
       13601 format(/'********   ','THIS KEYWORD IS NOT VALID FOR THIS ',&
            &'VARIANT. KEYWORD IGNORED.')
       60085 format(/' ********   ','THIS KEYWORD IS NOT VALID FOR THIS ',&
            &'VARIANT. KEYWORD IGNORED.')
    13710 format (/A8,'   MATURE STAND BOUNDARY: QMD =',F9.4,&
         &';  SLOPE = ',F9.4,';  MORTALITY EFFICIENCY = ',F9.4,';',/11X,&
         &'LOWER DBH (GE) = ',F6.1,';  UPPER DBH (LT) = ',F6.1,&
         &';  MORTALITY FLAG = ',I1)
    13711 format(11X,'(MORTALITY WILL BE FROM ABOVE WITHIN THE SPECIFIED',&
         &' DBH RANGE.)')
    13712 format(11X,'(MORTALITY WILL BE FROM BELOW WITHIN THE SPECIFIED',&
         &' DBH RANGE.)')
    13713 format(11X,'(MORTALITY WILL BE SPREAD THROUGHOUT THE SPECIFIED',&
         &' DBH RANGE.)')
    13830 format (/A8,'   DATE/CYCLE=',I5)
       13832 format (T12,'HABITAT TYPE=',I5)
       13836 format (T12,'BASAL AREA MAXIMUM=',F5.0)
       13833 format (T12,'SPECIES=',A,' (CODE=',I3,'); SITE INDEX=',F10.1)
          13834 format(T12,'SITE INDEX VALUE IS ENTERED DIRECTLY')
          13835 format(T12,'SITE INDEX VALUE ENTERED AS A PERCENT CHANGE')
       13837 format (T12,'STAND DENSITY INDEX=',F5.0)
    13910 format (/A8,'   CLIMATE EXTENSION KEYWORDS:')
    14010 format (/A8,'   THE ',A7,' METHOD WILL BE ',&
         &'USED TO CALCULATE SDI.'/&
         &8X,'   THE MINIMUM DIAMETER USED IN REINEKE SDI CALCULATIONS = '&
         &,F6.2,' IN'/&
         &8X,'   THE MINIMUM DIAMETER USED IN ZEIDE SDI CALCULATIONS = ',&
         &F6.2,' IN')
    60086 format (/A8,'   THE ',A7,' METHOD WILL BE ',&
         &'USED TO CALCULATE SDI.'/&
         &8X,'   THE MINIMUM DIAMETER USED IN REINEKE SDI CALCULATIONS = '&
         &,F6.2,' CM'/&
         &8X,'   THE MINIMUM DIAMETER USED IN ZEIDE SDI CALCULATIONS = ',&
         &F6.2,' CM')
    60087 format (/A8,'   THE ',A7,' METHOD WILL BE ',&
         &'USED TO CALCULATE SDI.'/&
         &8X,'   THE MINIMUM DIAMETER USED IN REINEKE SDI ',&
         &'CALCULATIONS = ',F6.2,' CM'/&
         &8X,'   THE MINIMUM DIAMETER USED IN ZEIDE SDI CALCULATIONS = ',&
         &F6.2,' CM')
    41110 format(/A8,'   DATE/CYCLE=',I5,'; MINIMUM ',F8.1,&
         &'; MAXIMUM ',F8.1)
       41114 format (T11,A,A,' (CODE= ',I3,') ',A,&
            &' TARGETED FOR THIS CUT.')
    41117 format(T12,'Q FACTOR= ',F8.3,/&
         &T12,'DIA. CLASS WIDTH= ',F6.1,/&
         &T12,A,F6.1)
       14210 format (/,'CARD NUM =',I5,'; KEYWORD FIELD = ',A8,&
            &'   GROUP NAME: ',A10)
    14250 format(/A8,'   GROUP NUMBER:',I4,'  GROUP NAME: ',A10,&
         &'  NUMBER OF POINTS IN THIS GROUP:',I3,'  POINTS:'/5(T12,10I10/))
    14410 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,' (CODE=',&
         &I3,'); WILL NOT BE INCLUDED IN THE FOLLOWING',&
         &' THINNING ACTIVITIES')
    14420 format (/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,' (CODE=',&
         &I3,'); WILL BE INCLUDED IN THE FOLLOWING',&
         &' THINNING ACTIVITIES')
       14505 format (/A8,'   OVERLAP COEFFICIENT=',F8.6)
       60088 format (/A8,'   OVERLAP COEFICCIENT=',F8.6)
       14510 format (/A8,'   DATE/CYCLE=',I5,'; OVERLAP COEFICCIENT=',F8.6)
       60089 format (/A8,'   DATE/CYCLE=',I5,'; OVERLAP COEFFICIENT=',F8.6)
    14620 format (/A8,'   DATE/CYCLE=',I5,'; PERMAFROST EFFECT ',A3)
          14701 format (/A8, '   INVALID MERCHANTABILITY STANDARD ',&
               &'REQUESTED.  FIA STANDARDS WILL BE USED BY DEFAULT.')
       14702 format (/A8, '   FIELD TWO HAS BEEN DISABLED.  ',&
            &'CRUISE TYPE WILL BE BASED ON FIELD 1 INPUT.')
       14711 format (/A8, '   KEYWORD HAS BEEN REQUESTED. ',&
            &'ALL CUBIC FOOT VOLUME COMPUTATIONS WILL BE BASED ON FIA ',&
            &'METHODOLOGIES,',/,&
            &'           USING FIA MERCHANTABILITY SPECIFICATIONS',&
            &' (SEE FVS_INVREFERENCE TABLE FOR SPECIES SPECIFIC VALUES).',&
            &/,'           NO OTHER USER REQUESTS TO ALTER CUBIC FOOT ',&
            &'VOLUME ESTIMATES OR DEFECT WILL BE PERMITTED.')

       14712 format (/A8, '   KEYWORD HAS BEEN REQUESTED. ',&
            &'ALL CUBIC FOOT VOLUME COMPUTATIONS WILL BE BASED ON FIA ',&
            &'METHODOLOGIES,',/,&
            &'           USING NFS MERCHANTABILITY SPECIFICATIONS',&
            &' (SEE FVS_INVREFERENCE TABLE FOR SPECIES SPECIFIC VALUES).',&
            &/,'           NO OTHER USER REQUESTS TO ALTER CUBIC FOOT ',&
            &'VOLUME ESTIMATES OR DEFECT WILL BE PERMITTED.')
       14730 format(/A8,'   ALL SPECIES (CODE= 0)',&
            &'; MINIMUM DBH=',F6.2,'; TOP DIAMETER=',F6.2,&
            &'; STUMP HEIGHT=',F6.2,/T12,&
            &'CUBIC SAWLOG MINDBH=',F6.2,'; CUBIC SAWLOG TOP DIA=',&
            &F6.2,'; CUBIC SAWLOG STUMP HT=',F6.2)
       14740 format (/A8,'   MERCHANTABILITY STANDARDS FOR ',&
            &'SPECIES= ',A,' (CODE=',I3,') ARE:  MINIMUM DBH=',F6.2,&
            &'; TOP DIAMETER=',F6.2,'; STUMP HEIGHT=',F6.2,/T12,&
            &'; MINIMUM SAWLOG CUBIC DBH=', F6.2,&
            &'; SAWLOG CUBIC TOP DIAMETER=',F6.2,&
            &'; SAWLOG CUBIC STUMP HT=',F6.2)
       132 format (/'STDINFO    BEC=',A15,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION (M)=',F7.1,'; REFERENCE CODE= ',A4)
       24101 format (/A8,'   BEC=',A15,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION (M)=',F7.1,'; REFERENCE CODE= ',A4)

          4547 format(/A8,'   DATE/CYCLE=',I5,'; SPECIES= ',A,&
               &' (CODE= ',I3,&
               &'); MINIMUM DBH=',F6.2,'; TOP DIAMETER CAN NOT BE ',&
               &'MODIFIED.'/T12,'IT WILL BE SET TO DEFAULT VALUE',&
               &'; STUMP HEIGHT=',F6.2,' FORM CLASS=',F6.2,&
               &';  METH OF VOL CALC=',F6.0)
       5010 format (/A8,'   DATE/CYCLE=',I5,'; CUTTING MUST EXCEED ',&
            &'THE FOLLOWING:',/,29X,F8.1,' SAWLOG M3/HA,',F8.1,&
            &' SAWLOG BDFT,',F6.1,' M2/HA BASAL AREA, AND',&
            &F8.1,' TOTAL MERCH M3/HA.')
       60090 format (/A8,'   DATE/CYCLE=',I5,'; CUTTING MUST EXCEED ',&
            &'THE FOLLOWING:',/,29X,F8.1,' SAWLOG M3,',F8.1,&
            &' SAWLOG BDFT,',F6.1,' M2 BASAL AREA, AND',&
            &F8.1,' TOTAL MERCH M3.')
    9901 format(7F10.0/7F10.0)
       9908 format(/A8,T12,'DEFAULT COEFFICIENTS FOR CUBIC METER VOLUME'/&
            &T12,'EQUATIONS REPLACED FOR ALL SPECIES.')
       9918 format(/A8,T12,'DEFAULT COEFFICIENTS FOR CUBIC METER VOLUME'/&
            &T12,'EQUATIONS REPLACED FOR SPECIES= ',A,' (CODE= ',I3,').' )
    9925 format(T12,'TRANSITION SIZE CODE = ',I4,';   TRANSITION SIZE = ',&
         &F10.2/T12,'COEFFICIENTS FOR TREE THAT IS SMALLER THAN',&
         &' TRANSITION SIZE:'/T12,7F12.5/&
         &T12,'COEFFICIENTS FOR TREE THAT IS LARGER THAN',&
         &' TRANSITION SIZE:'/T12,7F12.5)
       9958 format(/A8,T12,'DEFAULT METRIC COEFFICIENTS FOR BOARD ',&
            &'VOLUME'/&
            &T12,'EQUATIONS REPLACED FOR ALL SPECIES.')
       60091 format(/A8,T12,'DEFAULT COEFFICIENTS FOR BOARD VOLUME'/&
            &T12,'EQUATIONS REPLACED FOR ALL SPECIES.')
       9968 format(/A8,T12,'DEFAULT METRIC COEFFICIENTS FOR BOARD ',&
            &'VOLUME'/&
            &T12,'EQUATIONS REPLACED FOR SPECIES= ',A,' (CODE= ',I3,').' )
       60092 format(/A8,T12,'DEFAULT COEFFICIENTS FOR BOARD VOLUME'/&
            &T12,'EQUATIONS REPLACED FOR SPECIES= ',A,' (CODE= ',I3,').' )
    9972 format(T12,'TRANSITION SIZE CODE = ',I4,';   TRANSITION SIZE = ',&
         &F10.2/T12,'COEFFICIENTS FOR TREE THAT IS SMALLER THAN',&
         &' TRANSITION SIZE:'/T12,7F12.5/&
         &T12,'COEFFICIENTS FOR TREE THAT IS LARGER THAN',&
         &' TRANSITION SIZE:'/T12,7F12.5)
       136 format (/'STDINFO    FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ' ,F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       2414 format (/A8,'   FOREST-LOCATION CODE=',I8,&
            &'; HABITAT TYPE=',I3,&
            &'; AGE=',I5,'; ASPECT AZIMUTH IN DEGREES= ',F4.0,&
            &'; SLOPE= ',F4.0,'%'/&
            &T12,'ELEVATION (M)=',F5.1,'; REFERENCE CODE= ',A4)
       5012 format (/A8,'   DATE/CYCLE=',I5,'; CUTTING MUST EXCEED ',&
            &'THE FOLLOWING:',/,29X,F8.1,' GROSS MERCHANTABLE M3,',&
            &F8.1,' M2 BASAL AREA, AND',&
            &F8.1,' TOTAL MERCH M3.')
          10440 format(T12,'OTHER PARAMETERS IGNORED')
    11410 format (/A8,'   BGC KEYWORDS:')
             11930 format(/A8,T12,'GROSS TOTAL VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             11931 format(/A8,T12,'GROSS MERCHANTABLE VOLUME DEFECT',&
                  &' PROPORTIONS HAVE BEEN CHANGED FOR ALL SPECIES:',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             11936 format(/A8,T12,'GROSS TOTAL VOLUME DEFECT PROPORTIONS ',&
                  &'HAVE BEEN CHANGED FOR SPECIES:',A,' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
             11937 format(/A8,T12,'GROSS MERCHANTABLE VOLUME DEFECT ',&
                  &'PROPORTIONS HAVE BEEN CHANGED FOR SPECIES:',A,&
                  &' (CODE=',I3,')',&
                  &/T12,' 12.7 CM TREES=',F6.2,'; 25.4 CM TREES=',F6.2,&
                  &'; 38.1 CM TREES=',F6.2,/T12,'50.8 CM TREES=',F6.2,&
                  &'; 63.5 CM TREES=',F6.2,'; 76.2 CM TREES=',F6.2,/T12,&
                  &'88.9 CM TREES=',F6.2,'; 101.6 CM AND LARGER TREES=',F6.2)
       12010 format (/A8,'   DATE/CYCLE=',I5,&
            &'; CYCLE 0 CRUISE FILE SUPPRESSED; CYCLE 1 CRUISE FILE DONE')
       12015 format (/A8,'   DATE/CYCLE=',I5,&
            &'; CYCLE 0 CRUISE FILE DONE; CYCLE 1 CRUISE FILE SUPPRESSED')
       12020 format (/A8,'   DATE/CYCLE=',I5)
  end subroutine READ_STAND_KEYWORDS

end module INITRE_FAMILY_MOD
