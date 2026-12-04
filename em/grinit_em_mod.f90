!=======================================!
!   Initialize growth model variables   !
!=======================================!
! EM $Id$
! EM implementation of GRINIT (MOD12 + SP10), renamed GRINIT_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/grinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module GRINIT_EM_MOD
  implicit none
  private
  public :: GRINIT_EM

contains

  subroutine GRINIT_EM
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTP1
    use DBINIT_MOD, only: DBINIT
    use LNKINT_MOD, only: LNKINT
    use SUMTAB_MOD, only: MAIFLG, NEWSTD, AGELST, TOTREM, BCYMAI
    use ECON_MOD, only: LECBUG, LECON
    use CWDCOM_MOD, only: LSPCWE, CWDL0, CWDL1, CWDL2, CWDL3, CWDS0, CWDS1, CWDS2, CWDS3, &
         &CWTDBH
    use COEFFS_MOD, only: IORDER, BJPHI, BJTHET, BFDEFT, BFLA0, BFLA1, CFDEFT, CFLA0, CFLA1, &
         &COR
    use HTCAL_MOD, only: LHCOR2, LHTCAL, IFINTH, IHTG, FINTH
    use MULTCM_MOD, only: XDMULT, XHMULT, XMDIA1, XMDIA2, XMMULT, XRDMLT, XRHMLT
    use CALCOM_MOD, only: NCALHT, FNMIN
    use VOLSTD_MOD, only: LSTATS, VEQNNB, VEQNNC, ALPHA, BFMIND, BFSTMP, BFTOPD, LOGDIA, &
         &LOGVOL
    use VARCOM_MOD, only: PCOMX, LBAMAX, LFIXSD, LFLAGV, IBASP, ISILFT, MFLMSB, IABFLG, ISTAGF, &
         &MAXSDI, CEPMRT, CEPMSB, DHIMSB, DLOMSB, EFFMSB, QMDMSB, SLPMRT, SLPMSB
    use GGCOM_MOD, only: AGERNG, DSTAG, SEEDS, TPAT, BARK1, BARK2, BAU, BCLAS, TBA, TCLAS
    use WORKCM_MOD, only: IWORK1
    use OPCOM_MOD, only: LEVUSE
    use PLOT_MOD, only: MGMID, ECOREG, CPVREF, NPLT, DBCN, IAGE, ICNTY, IFINT, IFOR, IFORTP, IGL, &
         &IMODTY, IPHREG, IPTINV, ISISP, ISTATE, ITYPE, JSPINDEF, KODFOR, KODTYP, MANAGD, NONSTK, &
         &NSITET, ISTDORG, JSPIN, ASPECT, ATAVH, ATBA, ATCCF, BAF, BRK, ELEV, FINT, FPA, GROSPC, &
         &OLDBA, ORMSQD, PMSDIL, PMSDIU, RELDM1, RMAI, SAMWT, SDIAC, SDIBC, SDIMAX, SLOPE, TFPA, &
         &TLAT, TLONG, BARANK, SDIDEF, SITEAR, SITETR
    use CONTRL_MOD, only: CFCTYPE, BFCTYPE, CALCSDI, NAMGRP, PTGNAME, LAUTON, LBKDEN, LBVOLS, &
         &LCVOLS, LDCOR2, LDUBDG, LFIA, LFIRE, LMORT, LRCOR2, LSITE, LSUMRY, LZEIDE, MORDAT, &
         &NOTRIP, LFIANVB, LDGCAL, LEAVESP, LHTDRG, ICL4, ICL5, ICL6, IDG, IFST, IREC1, IREC2, &
         &ITHNPA, ITHNPI, ITHNPN, JOCALB, NCYC, NPTGRP, NSPGRP, IPTGRP, ISPGRP, ITABLE, IY, &
         &METHB, METHC, AUTMAX, AUTMIN, BAMAX, BAMIN, BFMIN, CCCOEF, CCCOEF2, CFMIN, DBHSDI, &
         &DBHSTAGE, DBHZEIDE, DGSD, DR016, EFF, FINTM, PBAWT, PCCFWT, PTPAWT, SCFMIN, SPCLWT, &
         &TCFMIN, TCWT, TRM, ATDR016, ODR016, DBHMIN, FRMCLS, SIZCAP, STMP, TOPD, SCFMIND, &
         &SCFTOPD, SCFSTMP
    implicit none

    !  INITIALIZE PROGNOSIS MODEL VARIABLES

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I,J,K
    character(len=26) :: DBLK
    character(len=4) :: none
    character(len=2) :: ANINDEX

    data DBLK/'                          '/
    data none/'NONE'/

    !  SPECIES ORDER:
    !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
    !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
    !  17=PB, 18=OS, 19=OH

    !  SPECIES EXPANSION
    !  LM USES IE LM (ORIGINALLY FROM TT VARIANT)
    !  LL USES IE AF (ORIGINALLY FROM NI VARIANT)
    !  RM USES IE JU (ORIGINALLY FROM UT VARIANT)
    !  AS,PB USE IE AS (ORIGINALLY FROM UT VARIANT)
    !  GA,CW,BA,PW,NC,OH USE IE CO (ORIGINALLY FROM CR VARIANT)

    ECOREG = ''
    CFCTYPE = 'F'
    BFCTYPE = 'F'
    call LNKINT
    do I = 1,CFG_MAXSP
       IORDER(I) = 0
       COR(I) = 0.0
       XDMULT(I) = 1.
       XHMULT(I) = 1.
       XRDMLT(I) = 1.
       XRHMLT(I) = 1.
       XMMULT(I) = 1.
       XMDIA1(I) = 0.
       XMDIA2(I) = 99999.
       VEQNNB(I) = '           '
       VEQNNC(I) = '           '
       STMP(I) = 1.0
       TOPD(I) = 4.5
       DBHMIN(I) = 7.0
       FRMCLS(I) = 0.
       METHC(I) = 999
       METHB(I) = 999
       BFSTMP(I) = 1.0
       BFTOPD(I) = 4.5
       BFMIND(I) = 7.0
       SCFSTMP(I) = 1.0
       SCFTOPD(I) = 4.5
       SCFMIND(I) = 7.0
       BFLA0(I) = 0.0
       BFLA1(I) = 1.0
       CFLA0(I) = 0.0
       CFLA1(I) = 1.0
       LDGCAL(I) = .true.
       LHTCAL(I) = .true.
       LHTDRG(I) = .true.
       BARANK(I) = 0.0
       MAXSDI(I) = 0
       SDIDEF(I) = 0.
       SITEAR(I) = 0.
       IABFLG(I) = 1
       LSPCWE(I) = .false.
       CWDS0(I) = 0.
       CWDS1(I) = 0.
       CWDS2(I) = 0.
       CWDS3(I) = 2.
       CWDL0(I) = 0.
       CWDL1(I) = 0.
       CWDL2(I) = 0.
       CWDL3(I) = 2.
       CWTDBH(I) = 0.
       SIZCAP(I,1) = 999.
       SIZCAP(I,2) = 1.
       SIZCAP(I,3) = 0.
       SIZCAP(I,4) = 999.
       JSPIN(I) = 3
       LEAVESP(I) = .false.
       5 continue
    end do
    LFLAGV = .false.
    LBAMAX = .false.
    LZEIDE = .false.
    CALCSDI = ' '
    DBHMIN(7) = 6.0
    BFMIND(7) = 6.0
    SCFMIND(7) = 6.0
    CFMIN = 0.
    SCFMIN = 0.
    TCFMIN = 0.
    BFMIN = 0.
    BAMIN = 0.
    TCWT = 0.
    SPCLWT = 0.
    PBAWT = 0.
    PCCFWT = 0.
    PTPAWT = 0.
    RMAI = 50.0
    IREC1 = 0
    IREC2 = CFG_MAXTP1
    ITHNPI = 1
    ITHNPN = -1
    ITHNPA = 0

    do I = 1,MAXCYC
       IY(I) = -1
       10 continue
    end do
    IY(1) = 0
    IY(MAXCY1) = -1
    do K = 1,7
       ITABLE(K) = 0
       11 continue
    end do

    MANAGD = 0
    ISTDORG = 0
    ALPHA = 0.05
    BJPHI = 0.74
    BJTHET = 0.42
    ASPECT = 0.
    LAUTON = .false.
    LFIA = .false.
    LFIANVB = .false.
    AUTMAX = 60.0
    AUTMIN = 45.0
    BAF = 40.
    BAMAX = 0.0
    BRK = 5.0
    DGSD = 2.0
    EFF = 1.0
    ELEV = 55.
    FINT = 10.
    FINTH = 5.
    FINTM = 5.0
    FPA = 300.
    IAGE = 0
    IWORK1(1) = 0

    !  ICL4 IS USED TO IMPLEMENT A NEW OPTION WHICH ALLOWS THE USER TO
    !  CONTROL THE NUMBER OF CYCLES A STAND WILL BE TRIPLED.
    !  ICL5 IS USED TO CARRY THE ACTUAL INPUT HABITAT CODE.

    ICL4 = 2
    ICL5 = 260
    ICL6 = 0
    IDG = 0
    IFINT = 10
    IFINTH = 5
    IFOR = 2
    KODFOR = 0
    IFST = 1
    IGL = 1
    IHTG = 0
    IPTINV = -9999
    ITYPE = 29
    KODTYP = 0
    CPVREF = '          '
    PCOMX = '        '
    LDCOR2 = .false.
    LDUBDG = .false.
    LEVUSE = .true.
    LFIXSD = .false.
    LHCOR2 = .false.
    LRCOR2 = .false.
    LSUMRY = .false.
    MGMID = none
    MORDAT = .false.
    LSTATS = .false.
    LMORT = .false.
    LBVOLS = .false.
    LCVOLS = .false.
    LFIRE = .false.
    LSITE = .false.
    JOCALB = 0
    GROSPC = -1.0
    NCYC = 0
    NONSTK = -9999
    NOTRIP = .false.
    NPLT = DBLK
    DBCN = ' '
    SAMWT = -1E25
    SLOPE = 5.0
    TLAT = 46.
    TLONG = 111.
    ISTATE = 0
    ICNTY = 0
    TFPA = 0.0
    TRM = 1.
    LBKDEN = .false.
    RELDM1 = 0.
    OLDBA = 0.
    ATAVH = 0.
    ATBA = 0.
    ATCCF = 0.
    ORMSQD = 0.
    SDIMAX = 0.0
    SDIBC = 0.
    SDIAC = 0.
    ISISP = 0
    PMSDIL = 55.
    PMSDIU = 85.
    SLPMRT = 0.0
    CEPMRT = 0.0
    IBASP = 0
    IMODTY = 0
    IPHREG = 0
    IFORTP = 0
    FNMIN = 5.
    NCALHT = 5
    ISILFT = 0
    QMDMSB = 999.
    SLPMSB = 0.
    CEPMSB = 0.
    EFFMSB = 0.90
    DLOMSB = 0.
    DHIMSB = 999.
    MFLMSB = 1
    DBHZEIDE = 0.
    DBHSTAGE = 0.
    DR016 = 0.
    ODR016 = 0.
    ATDR016 = 0.
    DBHSDI = 0.
    JSPINDEF = 0
    CCCOEF = 1.0
    CCCOEF2 = 1.0

    do J = 1,9
       do K = 1,CFG_MAXSP
          BFDEFT(J,K) = 0.0
          CFDEFT(J,K) = 0.0
          20 continue
       end do
       30 continue
    end do
    do I = 1,21
       do J = 1,3
          LOGDIA(I,J) = 0.
          35 continue
       end do
       40 continue
    end do
    do I = 1,7
       do J = 1,20
          LOGVOL(I,J) = 0.
          45 continue
       end do
       50 continue
    end do

    !  INITIALIZE ECONOMIC VARIABLES.

    LECBUG = .false.
    LECON = .false.

    !     INITIALIZE SUBROUTINE SPECIFIC DEBUG.

    call DBINIT

    !  INITIALIZE SUMTAB COMMON VARIABLES

    MAIFLG = 0
    NEWSTD = 0
    TOTREM = 0.
    AGELST = 0.
    do I = 1,MAXCY1
       BCYMAI(I) = 0.
       60 continue
    end do

    !     INITIALIZE SPECIES AND POINT GROUPS VARIABLES.

    NPTGRP = 0
    NSPGRP = 0
    do I = 1,30
       do J = 1,52
          ISPGRP(I,J) = 0
          IPTGRP(I,J) = 0
          65 continue
       end do
       70 continue
    end do
    do I = 1,30
       write(ANINDEX,'(I2)') I
       NAMGRP(I) = 'GROUP'//TRIM(ADJUSTL(ANINDEX))
       PTGNAME(I) = 'PTGROUP'//TRIM(ADJUSTL(ANINDEX))
    end do

    !     INITIALIZE SITE TREE ARRAY AND COUNT

    NSITET = 0
    do I = 1,MAXSTR
       do J = 1,6
          SITETR(I,J) = 0.
          74 continue
       end do
       75 continue
    end do

    !  INITIALIZE VARCOM COMMON VARIABLES

    do I = 1,CFG_MAXSP
       ISTAGF(I) = 0
    end do

    !     INITIALIZE VARIABLES CARRIED IN GGCOM.

    do I = 1,CFG_MAXSP
       TBA(I) = 0.0
       do J = 1,41
          if (I .eq.1) BAU(J) = 0.0
          BCLAS(I,J) = 0.0
          TCLAS(I,J) = 0.0
       end do
    end do
    AGERNG = 0.
    SEEDS = 0.
    BARK1 = 0.
    BARK2 = 0.
    TPAT = 0.
    DSTAG = 0.

    return
  end subroutine GRINIT_EM

end module GRINIT_EM_MOD
