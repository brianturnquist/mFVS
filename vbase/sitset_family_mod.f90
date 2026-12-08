!==============================================!
!   Set site index and stand density defaults   !
!==============================================!
! CA and OC share the California workflow with an ORGANON block for OC.
! PN and WC share the Pacific workflow with forest-specific limits for WC.
! TT and UT share the site-index conversion with separate SDI tables.
! Source: ca, oc, pn, wc, tt and ut sitset.f.
module SITSET_SHARED_MOD
  implicit none
  private
  public :: SITSET_CALIFORNIA, SITSET_PACIFIC, SITSET_TETONS_UTAH

contains

  subroutine SITSET_CALIFORNIA
    use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_CA
    use SITE_VOLEQS_MOD, only: SITE_VOLEQS
    use ORGANON_MOD, only: ITEST, INDS, MSDI_1, MSDI_2, MSDI_3, RVARS
    use VARCFG_MOD, only: CFG_MAXSP
    use ECOCLS_MOD, only: ECOCLS
    use DBCHK_MOD, only: DBCHK
    use GHEADS_MOD, only: FIAHEAD, VOLEQHEAD
    use VARCOM_MOD, only: PCOM
    use VOLSTD_MOD, only: VEQNNB, VEQNNC, BFTOPD
    use PLOT_MOD, only: FIAJSP, NSP, IAGE, IFOR, ISISP, ITYPE, KODTYP, PMSDIU, SDIDEF, SITEAR
    use CONTRL_MOD, only: VARACD, CALCSDI, LFIA, LZEIDE, ICL5, ICYC, JOSTND, METHB, METHC, &
         &BAMAX, TOPD, SCFTOPD
    implicit none

    ! THIS SUBROUTINE LOADS THE SITEAR ARRAY WITH A SITE INDEX FOR EACH
    ! SPECIES WHICH WAS NOT ASSIGNED A SITE INDEX BY KEYWORD.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(len=4) :: ASPEC
    real    :: R5ADJ(MAXSP),R6ADJ(MAXSP)
    real, target :: R5SDI_CA(MAXSP_TABLE),R5SDI_OC(MAXSP_TABLE)
    real, pointer :: R5SDI(:)
    real    :: FORMAX,RSI,RSDI,HGUESS,ADJFAC
    integer :: NTOHI,NSISET,NSDSET,I,JSISP,INDEX,KNTECO,ISEQ,NUM
    integer :: ISFLAG,ITOHI,K,J,JJ,ISPC
    logical :: DEBUG,LORGANON

    !   SPECIES ORDER (SPECIES 4 IS WF IN CA AND GF IN OC)

    !  1=PC  2=IC  3=RC  4=WF  5=RF  6=SH  7=DF  8=WH  9=MH 10=WB
    ! 11=KP 12=LP 13=CP 14=LM 15=JP 16=SP 17=WP 18=PP 19=MP 20=GP
    ! 21=JU 22=BR 23=GS 24=PY 25=OS 26=LO 27=CY 28=BL 29=EO 30=WO
    ! 31=BO 32=VO 33=IO 34=BM 35=BU 36=RA 37=MA 38=GC 39=DG 40=FL
    ! 41=WN 42=TO 43=SY 44=AS 45=CW 46=WI 47=CN 48=CL 49=OH,50=RW

    data R5SDI_CA /&
         &592., 576., 762., 800.,1000.,1000., 570., 682., 687., 621.,&
         &679., 679., 365., 409., 365., 561., 272., 365., 365., 214.,&
         &272., 412., 1052., 576., 365., 667., 667., 214., 214., 440.,&
         &406., 440., 667., 629., 440., 441., 515., 785., 406., 441.,&
         &283., 785., 499., 562., 452., 447., 576., 406., 452., 1052/

    data R5SDI_OC /&
         &570., 570., 570., 760., 800., 800., 600., 580., 580., 460.,&
         &430., 580., 430., 460., 430., 430., 460., 430., 430., 430.,&
         &330., 580., 1052., 570., 430., 550., 550., 550., 550., 550.,&
         &550., 550., 550., 550., 550., 550., 550., 550., 550., 550.,&
         &550., 550., 550., 550., 550., 550., 550., 550., 550., 1052./

    !  IF THESE ADJUSTMENT FACTORS CHANGE, ALSO CHANGE THEM IN DUNN.

    data R5ADJ(1:MAXSP_TABLE)/&
         &0.90, 0.76, 0.90, 1.00, 1.00, 1.00, 1.00, 0.90, 0.90, 0.90,&
         &0.90, 0.90, 0.90, 0.90, 1.00, 1.00, 0.90, 1.00, 0.90, 0.90,&
         &0.76, 0.76, 1.00, 0.76, 0.90, 0.57, 0.57, 0.57, 0.57, 0.57,&
         &0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57,&
         &0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 0.57, 1.00/

    ! THE ADJUSTMENT FACTORS IN R6ADJ ARE RELATIVE TO HANN-SCRIVANI
    ! DF SITE INDEX.

    data R6ADJ(1:MAXSP_TABLE)/&
         &0.90, 0.70, 0.80, 1.00, 1.00, 1.00, 1.00, 0.95, 0.90, 0.90,&
         &0.90, 0.90, 0.90, 0.90, 0.94, 1.00, 0.94, 0.94, 0.90, 0.90,&
         &0.76, 0.76, 1.00, 0.40, 0.76, 0.28, 0.42, 0.34, 0.28, 0.40,&
         &0.56, 0.76, 0.28, 0.76, 0.56, 0.76, 0.76, 0.76, 0.40, 0.70,&
         &0.40, 0.76, 0.76, 0.40, 0.76, 0.25, 0.25, 0.25, 0.56, 1.00/

    data FORMAX/850./

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'SITSET',6,ICYC)

    LORGANON = VARACD.eq.'OC'
    if (LORGANON) then
       R5SDI => R5SDI_OC
    else
       R5SDI => R5SDI_CA
    end if

    !  DETERMINE HOW MANY SITE VALUES AND SDI VALUES WERE SET VIA KEYWORD.

    NTOHI = 0
    NSISET = 0
    NSDSET = 0
    do I = 1,CFG_MAXSP
       if (SITEAR(I) .gt.0.) NSISET = NSISET+1
       if (SDIDEF(I) .gt.0.) NSDSET = NSDSET+1
       5 continue
    end do
    if (DEBUG)write(JOSTND,*)'ENTERING SITSET, SITE VALUES SET = ',&
         &NSISET,'  SDI VALUES SET = ',NSDSET

    !  SET SITE SPECIES AND SITE INDEX IF NOT SET BY KEYWORD.
    !  FOR REGION 6 FORESTS SET SDI DEFAULTS HERE ALSO.

    if (DEBUG)write(JOSTND,*)'IFOR,ICL5,PCOM = ',IFOR,ICL5,PCOM
    if (IFOR .ge.6) then
       if (.not.LORGANON.and.CALCSDI.eq.' ') LZEIDE = .false.

       !       REGION 6 FOREST --- CALL **ECOCLS** WITH THE ECOCLASS CODE,
       !       AND GET BACK THE DEFAULT SITE SPECIES, ALL SITE INDICIES,
       !       AND DEFAULT SDI MAXIMUMS ASSOCIATED WITH THE ECOCLASS
       !       IF THE ECOCLASS CODE HASN'T BEEN DEFAULTED, DEFAULT IT HERE.
       !       (MAKE SURE THIS DEFAULT MATCHES THE ONE IN HABTYP)

       if (ICL5.eq.0) then
          ICL5 = 452
          PCOM = 'CWC221 '
          ITYPE = 46
          KODTYP = 452
       end if
       JSISP = 0
       INDEX = 0
       KNTECO = 0
       10 call ECOCLS (PCOM,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
       KNTECO = KNTECO+1
       if (DEBUG)write(JOSTND,*)'AFTER ECOCLS,PCOM,ASPEC,RSDI,RSI,',&
            &'ISFLAG,NUM,INDEX,ISEQ = ',PCOM,ASPEC,RSDI,RSI,ISFLAG,&
            &NUM,INDEX,ISEQ

       ! IF DEFAULT SDI IS OUT OF BOUNDS, RESET IT.

       ITOHI = 0
       if (RSDI .gt. FORMAX) then
          RSDI = FORMAX
          ITOHI = 1
       end if

       !       LOOP THROUGH JSP ARRAY AND DETERMINE FVS SEQUENCE NUMBER FOR
       !       THIS SPECIES

       if (ISEQ .eq.0) go to 25
       if (JSISP.eq.0.and. ISFLAG.eq.1) JSISP = ISEQ
       if (ISISP.le.0.and. ISFLAG.eq.1) ISISP = ISEQ
       if (SITEAR(ISEQ).le.0..and. NSISET.eq.0) SITEAR(ISEQ) = RSI
       if (SDIDEF(ISEQ) .le.0.) then
          SDIDEF(ISEQ) = RSDI
          if (ITOHI .gt.0) NTOHI = NTOHI+1
       end if
       if (ISISP.gt.0.and. ISFLAG.eq.1) then
          if (SDIDEF(ISISP) .le.0.) then
             SDIDEF(ISISP) = RSDI
             if (ITOHI .gt.0) NTOHI = NTOHI+1
          end if
       end if
       25 continue
       if (NUM.gt.1.and. KNTECO.lt.NUM) then
          INDEX = INDEX+1
          go to 10
       end if
    else

       ! REGION 5 FORESTS

       if (ISISP .le.0) ISISP = 7
       if (SITEAR(ISISP) .le.0.0) SITEAR(ISISP) = 80.
       HGUESS = SITEAR(ISISP)
       JSISP = ISISP
    end if

    !  ON THE CHANCE THAT A SITE SPECIES WAS NOT ENCOUNTERED IN **ECOCLS**
    !  PROVIDE A REGION 6 GLOBAL DEFAULT.

    if (IFOR .ge.6) then
       if (ISISP .le.0) ISISP = 7
       if (SITEAR(ISISP) .le.0.0) SITEAR(ISISP) = 80.

       ! COMPUTE THE HANN-SCRIVANI DF SITE INDEX.

       HGUESS = SITEAR(ISISP)/R6ADJ(ISISP)
       if (DEBUG)write(JOSTND,*)'ISISP,SITEAR,R6ADJ,HGUESS= ',&
            &ISISP,SITEAR(ISISP),R6ADJ(ISISP),HGUESS
    end if

    ! IF SITEAR() HAS NOT BEEN SET WITH SITECODE KEYWORD, LOAD
    ! IT WITH SITE VALUES TRANSLATED FROM SITE INDEX OF SITE SPECIES.

    if (LORGANON) then
       ! SETTING FOR SPECIES 18 AND 7 IS FROM THE ORGANON CODE

       if (DEBUG)write(JOSTND,*)' IN SITSET BEFORE ORG SITE EQNS SP 18 &',&
            &' 7 SITE INDEX = ',SITEAR(18),SITEAR(7)
       if (SITEAR(7).gt.0.0.or. SITEAR(18).gt.0.0) then
          if (SITEAR(7) .le.0.0) then
             SITEAR(7) = 1.062934*SITEAR(18)
          else if (SITEAR(18) .le.0.0) then
             SITEAR(18) = 0.940792*SITEAR(7)
          end if
       end if
       if (DEBUG)write(JOSTND,*)' IN SITSET AFTER ORG SITE EQNS SP 18 &',&
            &' 7 SITE INDEX = ',SITEAR(18),SITEAR(7)
    end if

    do I = 1,CFG_MAXSP
       if (IFOR .ge.6) then
          ADJFAC = R6ADJ(I)
       else
          ADJFAC = R5ADJ(I)
       end if
       if (SITEAR(I) .eq.0.0) SITEAR(I) = HGUESS*ADJFAC
       35 continue
    end do

    ! LOAD THE SDIDEF ARRAY

    K = ISISP
    if (SDIDEF(K) .le.0.) K = JSISP
    do I = 1,CFG_MAXSP
       if (SDIDEF(I) .gt.0.0) go to 40
       if (BAMAX .gt.0.) then
          SDIDEF(I) = BAMAX/(0.5454154*(PMSDIU/100.))
          if (SDIDEF(I) .gt. FORMAX) then
             SDIDEF(I) = FORMAX
             NTOHI = NTOHI+1
          end if
       else if (IFOR .ge.6) then
          SDIDEF(I) = SDIDEF(K)
          if (SDIDEF(I) .gt. FORMAX) then
             SDIDEF(I) = FORMAX
             NTOHI = NTOHI+1
          end if
       else
          SDIDEF(I) = R5SDI(I)
       end if
       40 continue
    end do
    do I = 1,15
       J = (I-1)*10 + 1
       JJ = J+9
       if (JJ.gt.CFG_MAXSP)JJ = CFG_MAXSP
       write(JOSTND,90)(NSP(K,1)(1:2),K = J,JJ)
       90 format(/'SPECIES ',5X,10(A2,6X))
       write(JOSTND,91)(NINT(SDIDEF(K)),K = J,JJ )
       91 format('SDI MAX ',   10I8.0)
       if (JJ .eq. CFG_MAXSP)go to 93
       92 continue
    end do
    93 continue
    if (NTOHI .gt.0)write(JOSTND,102)FORMAX
    102 FORMAT(/'*NOTE -- AT LEAST ONE DEFAULT MAXIMUM SDI EXCEEDED THE FO&
         &REST DEFAULT MAXIMUM. FOREST DEFAULT MAXIMUM OF ',F5.0,' USED.',/&
         &,'          YOU MAY NEED TO SPECIFICALLY RESET VALUES FOR THESE SP&
         &ECIES USING THE SDIMAX KEYWORD.')

    !  LOAD VOLUME DEFAULT MERCH. SPECS.

    select case(IFOR)
    case(6:10)
       do I = 1,CFG_MAXSP
          if (TOPD(I) .le.0.) TOPD(I) = 4.5
          if (BFTOPD(I) .le.0.) BFTOPD(I) = 4.5
          if (SCFTOPD(I) .le.0.) SCFTOPD(I) = 4.5
       end do
    case default
       do I = 1,CFG_MAXSP
          if (TOPD(I) .le.0.) TOPD(I) = 6.
          if (BFTOPD(I) .le.0.) BFTOPD(I) = 6.
          if (SCFTOPD(I) .le.0.) SCFTOPD(I) = 6.
       end do
    end select

    !  SET METHB & METHC DEFAULTS.  DEFAULTS ARE INITIALIZED TO 999 IN
    !  **GRINIT**.  IF THEY HAVE A DIFFERENT VALUE NOW, THEY WERE CHANGED
    !  BY KEYWORD IN INITRE.  ONLY CHANGE THOSE NOT SET BY KEYWORD.
    !  SET DEFAULTS TO USE NATCRS EQUATIONS.

    do ISPC = 1,CFG_MAXSP
       if (METHB(ISPC).eq.999)METHB(ISPC) = 6
       if (METHC(ISPC).eq.999)METHC(ISPC) = 6
       150 continue
    end do

    call SITE_VOLEQS(VARACD)

    !  IF FIA CODES WERE IN INPUT DATA, WRITE TRANSLATION TABLE

    if (LFIA) then
       call FIAHEAD(JOSTND)
       write(JOSTND,211) (NSP(I,1)(1:2),FIAJSP(I),I = 1,CFG_MAXSP)
       211 format ((T12,8(A3,'=',A6,:,'; '),A,'=',A6))
    end if

    !  WRITE VOLUME EQUATION NUMBER TABLE

    call VOLEQHEAD(JOSTND)
    write(JOSTND,230)(NSP(J,1)(1:2),VEQNNC(J),VEQNNB(J),J = 1,CFG_MAXSP)
    230 format(4(2X,A2,4X,A11,1X,A10,1X))

    if (LORGANON) then
       !  SET ORGANON VARIABLES AS APPROPRIATE

       !  IF STAND AGE FROM STDINFO KEYWORD AND ORGANON .INP FILE IS 0
       !  SET EVEN/UNEVEN FLAG TO EVEN-AGED STAND

       ITEST = 0
       if (IAGE .eq.0) then
          if (INDS(4) .eq.1) then
             INDS(4) = 0 ! UNEVEN-AGED
             ITEST = 1
          end if
       end if

       if (RVARS(1) .eq.0.) RVARS(1) = SITEAR(  7 ) ! THE DOUGLAS-FIR SITE INDEX
       if (RVARS(2) .eq.0.) RVARS(2) = SITEAR( 18 ) ! THE PP SITE INDEX

       if (RVARS(3) .eq.0.) RVARS(3) = SDIDEF(  7 ) ! MAX SDI FOR DF
       if (RVARS(4) .eq.0.) RVARS(4) = SDIDEF(  4 ) ! MAX SDI FOR WF/GF
       if (RVARS(5) .eq.0.) RVARS(5) = SDIDEF( 18 ) ! MAX SDI FOR PP

       !     DON'T ADJUST THESE FOR NOW. SHOWN HERE SO WE KNOW WHAT THEY ARE

       !     RVARS(6)   = DF GENETIC WORTH VALUE FOR DIAMETER GROWTH
       !     RVARS(7)   = DF GENETIC WORTH VALUE FOR HEIGHT GROWTH
       !     RVARS(8)   = N YRS FOLIAGE RETENTION FOR DF (SWISS NEEDLE CAST)
       !     RVARS(9)   = PLANTING DENSITY OF ALDER RAP VERSION

       !     RVARS(10-30)   = UNUSED.

       if (MSDI_1.eq.0.) MSDI_1 = SDIDEF(7) !DF MAX SDI
       if (MSDI_2.eq.0.) MSDI_2 = SDIDEF(18) !PP MAX SDI
       if (MSDI_3.eq.0.) MSDI_3 = SDIDEF(4) !GF MAX SDI
    end if

    return
  end subroutine SITSET_CALIFORNIA

  subroutine SITSET_PACIFIC
    use SITE_VOLEQS_MOD, only: SITE_VOLEQS
    use CONTRL_MOD, only: VARACD
    use VARCFG_MOD, only: CFG_MAXSP
    use ECOCLS_MOD, only: ECOCLS
    use HTCALC_MOD, only: HTCALC
    use SICHG_MOD, only: SICHG
    use DBCHK_MOD, only: DBCHK
    use GHEADS_MOD, only: FIAHEAD, VOLEQHEAD
    use VARCOM_MOD, only: PCOM
    use VOLSTD_MOD, only: VEQNNB, VEQNNC, BFMIND, BFTOPD
    use PLOT_MOD, only: FIAJSP, NSP, IFOR, ISISP, PMSDIU, SDIDEF, SITEAR
    use CONTRL_MOD, only: LFIA, ICYC, JOSTND, BAMAX, DBHMIN, TOPD, &
         &SCFMIND, SCFTOPD
    implicit none

    ! THIS SUBROUTINE LOADS THE SITEAR ARRAY WITH A SITE INDEX FOR EACH
    ! SPECIES, GIVEN A SITE INDEX AND SITE SPECIES, AND LOADS THE SDIDEF
    ! ARRAY WITH SDI MAXIMUMS FOR SPECIES WHICH WERE NOT ASSIGNED A VALUE
    ! USING THE SDIMAX KEYWORD.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG,COASTAL,LARGE_TOP
    character(len=4) :: ASPEC
    integer :: NSISET,NSDSET,I,JSISP,INDEX,KNTECO,NTOHI,ISEQ,NUM
    integer :: ISFLAG,ITOHI,ISPC,J,JJ,K
    real    :: SIAGE(MAXSP)
    real    :: FORMAX,RSI,RSDI,AG,SINDX,SI

    real, parameter :: FMSDI(10) = [950.,950.,900.,850.,825.,870.,885.,870.,825.,850.]

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'SITSET',6,ICYC)

    COASTAL = VARACD.eq.'WC'
    FORMAX = 950.
    if (COASTAL) FORMAX = FMSDI(IFOR)

    !  DETERMINE HOW MANY SITE VALUES AND SDI VALUES WERE SET VIA KEYWORD.

    NSISET = 0
    NSDSET = 0
    do I = 1,CFG_MAXSP
       if (SITEAR(I) .gt.0.) NSISET = NSISET+1
       if (SDIDEF(I) .gt.0.) NSDSET = NSDSET+1
       5 continue
    end do
    if (DEBUG)write(JOSTND,*)'ENTERING SITSET, SITE VALUES SET = ',&
         &NSISET,'  SDI VALUES SET = ',NSDSET

    !  SET SITE SPECIES AND SITE INDEX IF NOT SET BY KEYWORD.
    !  FOR REGION 6 FORESTS SET SDI DEFAULTS HERE ALSO.

    !     REGION 6 FOREST --- CALL **ECOCLS** WITH THE ECOCLASS CODE,
    !     AND GET BACK THE DEFAULT SITE SPECIES, ALL SITE INDICIES,
    !     AND DEFAULT SDI MAXIMUMS ASSOCIATED WITH THE ECOCLASS

    JSISP = 0
    INDEX = 0
    KNTECO = 0
    NTOHI = 0
    10 call ECOCLS (PCOM,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
    KNTECO = KNTECO+1
    if (DEBUG)write(JOSTND,*)'AFTER ECOCLS,PCOM,ASPEC,RSDI,RSI,',&
         &'ISFLAG,NUM,INDEX,ISEQ = ',PCOM,ASPEC,RSDI,RSI,ISFLAG,&
         &NUM,INDEX,ISEQ

    ! IF DEFAULT SDI IS OUT OF BOUNDS, RESET IT.

    ITOHI = 0
    if (RSDI .gt. FORMAX) then
       RSDI = FORMAX
       ITOHI = 1
    end if

    if (ISEQ .eq.0) go to 25
    if (JSISP.eq.0.and. ISFLAG.eq.1) JSISP = ISEQ
    if (ISISP.le.0.and. ISFLAG.eq.1) ISISP = ISEQ
    if (SITEAR(ISEQ).le.0..and. NSISET.eq.0) SITEAR(ISEQ) = RSI
    if (SDIDEF(ISEQ) .le.0.) then
       SDIDEF(ISEQ) = RSDI
       if (ITOHI .gt.0) NTOHI = NTOHI+1
    end if
    if (ISISP.gt.0.and. ISFLAG.eq.1) then
       if (SDIDEF(ISISP) .le.0.) then
          SDIDEF(ISISP) = RSDI
          if (ITOHI .gt.0) NTOHI = NTOHI+1
       end if
    end if
    25 continue
    if (NUM.gt.1.and. KNTECO.lt.NUM) then
       INDEX = INDEX+1
       go to 10
    end if

    !  ON THE CHANCE THAT A SITE SPECIES WAS NOT ENCOUNTERED IN **ECOCLS**
    !  PROVIDE A REGION 6 GLOBAL DEFAULT.

    if (COASTAL) then
       if (ISISP.le.0) ISISP = 10
       if (SITEAR(ISISP).le.0.0) SITEAR(ISISP) = 70.
    else
       if (ISISP.le.0) ISISP = 16
       if (SITEAR(ISISP).le.0.0) SITEAR(ISISP) = 100.
    end if

    ! TRANSLATE SITE INDEX TO A REFERENCE AGE FOR EACH SPECIES.

    call SICHG(ISISP,SITEAR(ISISP),SIAGE)

    ! IF SITEAR HAS NOT BEEN SET WITH SITECODE KEYWORD,
    ! LOAD IT WITH SITE VALUES CALCULATED HERE.

    do ISPC = 1,CFG_MAXSP
       if (DEBUG)write(JOSTND,*)'IN SITSET ISISP,ISPC,SITEAR =',&
            &ISISP,ISPC,SITEAR(ISISP)
       if (SITEAR(ISPC) .gt.0.0) go to 30
       AG = SIAGE(ISPC)
       SINDX = SITEAR(ISISP)
       SI = 0.
       if (DEBUG)write(JOSTND,*)'CALLING HTCALC SINDX,ISISP,AG,SI=',&
            &SINDX,ISISP,AG,SI
       call HTCALC(SINDX,ISISP,AG,SI,JOSTND,DEBUG)
       if (DEBUG)write(JOSTND,*)'RETURN FROM HTCALC,SINDX,ISISP,AG,SI=',&
            &SINDX,ISISP,AG,SI
       if (ISPC.eq.20.and. ISISP.ne.20) then
          SI = SI/3.281
          if (SI.gt.28.)SI = 28.
       end if

       ! MISC. HARDWOODS USE CURTIS SI CURVE CREATED FOR DF. THE
       ! FOLLOWING EQUATIONS ARE USED TO REDUCE THEIR GROWTH UNTIL
       ! SI CURVES ARE FOUND FOR THESE SPECIES. 4/26/01 EES.

       if (ISPC.eq.21.and. ISISP.ne.21)SI = SI*.75
       if (ISPC.eq.23.and. ISISP.ne.23)SI = SI*.65
       if (ISPC.eq.24.and. ISISP.ne.24)SI = SI*1.5
       if (ISPC.eq.25.and. ISISP.ne.25)SI = SI*.70
       if (ISPC.eq.26.and. ISISP.ne.26)SI = SI*.75
       if (ISPC.eq.27.and. ISISP.ne.27)SI = SI*.85
       if (ISPC.eq.29.and. ISISP.ne.29)SI = SI*.23
       if (ISPC.eq.31.and. ISISP.ne.31)SI = SI*.70
       if (ISPC.eq.33.and. ISISP.ne.33)SI = SI*.25
       if (ISPC.eq.34.and. ISISP.ne.34)SI = SI*.60
       if (ISPC.eq.35.and. ISISP.ne.35)SI = SI*.25
       if (ISPC.eq.36.and. ISISP.ne.36)SI = SI*.50
       if (ISPC.eq.37.and. ISISP.ne.37)SI = SI*.50

       ! FOR WHITE OAK USE METHOD DERIVED BY GOULD TO GET ESTIMATE OF MAXIMUM
       ! HEIGHT AT AGE 100) FROM DF, FROM KING CURVE (BASE AGE 50).

       if (ISPC.eq.28.and. ISISP.ne.28)SI = 114.2*(1-EXP(-0.0266*SI))**2.26

       SITEAR(ISPC) = SI
       if (DEBUG)write(JOSTND,*)'AFTER SITE ADJUSTMENT FACTORS,ISPC,SI=',&
            &ISPC,SI
       30 continue
    end do

    ! LOAD THE SDIDEF ARRAY

    do I = 1,CFG_MAXSP
       ! WC inherits the site species SDI for zero. PN also does so for negative SDI.
       if (COASTAL) then
          if (SDIDEF(I).eq.0.0) SDIDEF(I) = SDIDEF(ISISP)
       else
          if (.not.(SDIDEF(I).gt.0.0)) SDIDEF(I) = SDIDEF(ISISP)
       end if
    end do
    if (BAMAX.le.0) BAMAX = SDIDEF(ISISP)*(PMSDIU/100.)*0.54542

    do I = 1,15
       J = (I-1)*10 + 1
       JJ = J+9
       if (JJ.gt.CFG_MAXSP)JJ = CFG_MAXSP
       write(JOSTND,90)(NSP(K,1)(1:2),K = J,JJ)
       90 format(/'SPECIES ',5X,10(A2,6X))
       write(JOSTND,91)(NINT(SDIDEF(K)),K = J,JJ )
       91 format('SDI MAX ',   10I8.0)
       if (JJ .eq. CFG_MAXSP)go to 93
       92 continue
    end do
    93 continue
    if (NTOHI .gt.0)write(JOSTND,102)FORMAX
    102 FORMAT(/'*NOTE -- AT LEAST ONE DEFAULT MAXIMUM SDI EXCEEDED THE FO&
         &REST DEFAULT MAXIMUM. FOREST DEFAULT MAXIMUM OF ',F5.0,' USED.',/&
         &,'          YOU MAY NEED TO SPECIFICALLY RESET VALUES FOR THESE SP&
         &ECIES USING THE SDIMAX KEYWORD.')

    !  LOAD VOLUME DEFAULT MERCH. SPECS.

    LARGE_TOP = IFOR.ge.4.and.IFOR.le.6
    if (COASTAL) LARGE_TOP = IFOR.ge.7.and.IFOR.le.10
    if (LARGE_TOP) then
       do I = 1,CFG_MAXSP
          if (DBHMIN(I) .le.0.) DBHMIN(I) = 7.0
          if (TOPD(I) .le.0.) TOPD(I) = 5.0
          if (BFTOPD(I) .le.0.0) BFTOPD(I) = 5.0
          if (BFMIND(I) .le.0.0) BFMIND(I) = 7.0
          if (SCFTOPD(I) .le.0.0) SCFTOPD(I) = 5.0
          if (SCFMIND(I) .le.0.0) SCFMIND(I) = 7.0
       end do
    else
       do I = 1,CFG_MAXSP
          if ((DBHMIN(I) .le.0.).and.(I.eq.11)) DBHMIN(I) = 6.0
          if ((BFMIND(I) .le.0.).and.(I.eq.11)) BFMIND(I) = 6.0
          if ((SCFMIND(I) .le.0.).and.(I.eq.11)) SCFMIND(I) = 6.0
          if (DBHMIN(I) .le.0.) DBHMIN(I) = 7.0
          if (TOPD(I) .le.0.) TOPD(I) = 4.5
          if (BFTOPD(I) .le.0.) BFTOPD(I) = 4.5
          if (BFMIND(I) .le.0.) BFMIND(I) = 7.0
          if (SCFTOPD(I) .le.0.) SCFTOPD(I) = 4.5
          if (SCFMIND(I) .le.0.) SCFMIND(I) = 7.0
       end do
    end if

    call SITE_VOLEQS(VARACD)

    !  IF FIA CODES WERE IN INPUT DATA, WRITE TRANSLATION TABLE

    if (LFIA) then
       call FIAHEAD(JOSTND)
       write(JOSTND,211) (NSP(I,1)(1:2),FIAJSP(I),I = 1,CFG_MAXSP)
       211 format ((T12,8(A3,'=',A6,:,'; '),A,'=',A6))
    end if

    !  WRITE VOLUME EQUATION NUMBER TABLE

    call VOLEQHEAD(JOSTND)
    write(JOSTND,230)(NSP(J,1)(1:2),VEQNNC(J),VEQNNB(J),J = 1,CFG_MAXSP)
    230 format(4(2X,A2,4X,A11,1X,A10,1X))

    return
  end subroutine SITSET_PACIFIC

  subroutine SITSET_TETONS_UTAH
    use SITE_VOLEQS_MOD, only: SITE_VOLEQS
    use CONTRL_MOD, only: VARACD
    use VARCFG_MOD, only: CFG_MAXSP
    use SITERANGE_MOD, only: SITERANGE
    use GHEADS_MOD, only: FIAHEAD, VOLEQHEAD
    use VOLSTD_MOD, only: VEQNNB, VEQNNC
    use PLOT_MOD, only: FIAJSP, NSP, ISISP, PMSDIU, SDIDEF, SITEAR
    use CONTRL_MOD, only: LFIA, JOSTND, BAMAX
    implicit none

    !  THIS SUBROUTINE LOADS THE SITEAR ARRAY WITH A SITE INDEX FOR EACH
    !  SPECIES WHICH WAS NOT ASSIGNED A SITE INDEX BY KEYWORD, AND LOADS
    !  THE SDIDEF ARRAY WITH SDI MAXIMUMS FOR EACH SPECIES WHICH WAS NOT
    !  ASSIGNED AN SDI MAXIMUM USING THE SDIMAX KEYWORD.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I,J,JJ,K
    real, pointer :: SDICON(:)
    real, target :: SDICON_TT(18),SDICON_UT(24),TEM,SITELO,SITEHI,SLOSSP,SHISSP

    ! SPECIES ORDER FOR TETONS VARIANT:

    !  1=WB,  2=LM,  3=DF,  4=PM,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
    ! 11=UJ, 12=RM, 13=BI, 14=MM, 15=NC, 16=MC, 17=OS, 18=OH

    ! VARIANT EXPANSION:
    ! BS USES ES EQUATIONS FROM TT
    ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
    ! PP USES PP EQUATIONS FROM CI
    ! UJ AND RM USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
    ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
    ! MM USES MM EQUATIONS FROM IE
    ! NC AND OH USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
    ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
    ! OS USES OT (OTHER SP.) EQUATIONS FROM TT

    data SDICON_TT /&
         &621., 409., 570., 358., 620., 562., 679., 620., 602., 446.,&
         &497., 411., 619., 680., 452., 501., 409., 452./

    data SDICON_UT /&
         &621., 409., 570., 634., 620., 562., 679., 620., 602., 446.,&
         &348., 272., 652., 358., 411., 497., 621., 452., 452., 501.,&
         &619., 344., 409., 652./

    ! IF SITEAR(I) HAS NOT BEEN SET WITH SITECODE KEYWORD, LOAD IT
    ! WITH DEFAULT SITE VALUES.

    if (VARACD.eq.'TT') then
       SDICON => SDICON_TT
       TEM = 50.
    else
       SDICON => SDICON_UT
       TEM = 46.
    end if
    if (ISISP .gt.0) then
       if (SITEAR(ISISP) .gt.0.0) TEM = SITEAR(ISISP)
    end if
    if (ISISP.eq.0) then
       if (VARACD.eq.'TT') then
          ISISP = 3
       else
          ISISP = 7
       end if
    end if

    !  GET THE APPROPRIATE SITE INDEX RANGE VALUES FOR THE SITE SPECIES.

    SLOSSP = 0.
    SHISSP = 999.
    call SITERANGE (1,ISISP,SLOSSP,SHISSP)

    do I = 1,CFG_MAXSP

       !  GET THE APPROPRIATE SITE INDEX RANGE VALUES FOR THIS SPECIES.

       SITELO = 0.
       SITEHI = 999.
       call SITERANGE (1,I,SITELO,SITEHI)

       if (TEM .lt. SLOSSP)TEM = SLOSSP
       if (SITEAR(I) .le.0.0) SITEAR(I) = SITELO +&
            &(TEM-SLOSSP)/(SHISSP-SLOSSP)&
            &*(SITEHI-SITELO)
       10 continue
    end do

    ! LOAD THE SDIDEF ARRAY.

    do I = 1,CFG_MAXSP
       if (SDIDEF(I) .gt.0.0) go to 40
       if (BAMAX .gt.0.) then
          SDIDEF(I) = BAMAX/(0.5454154*(PMSDIU/100.))
       else
          SDIDEF(I) = SDICON(I)
       end if
       40 continue
    end do

    do I = 1,15
       J = (I-1)*10 + 1
       JJ = J+9
       if (JJ.gt.CFG_MAXSP)JJ = CFG_MAXSP
       write(JOSTND,90)(NSP(K,1)(1:2),K = J,JJ)
       90 format(/'SPECIES ',5X,10(A2,6X))
       write(JOSTND,91)(NINT(SDIDEF(K)),K = J,JJ )
       91 format('SDI MAX ',   10I8.0)
       if (JJ .eq. CFG_MAXSP)go to 93
       92 continue
    end do
    93 continue

    call SITE_VOLEQS(VARACD)

    !  IF FIA CODES WERE IN INPUT DATA, WRITE TRANSLATION TABLE

    if (LFIA) then
       call FIAHEAD(JOSTND)
       write(JOSTND,211) (NSP(I,1)(1:2),FIAJSP(I),I = 1,CFG_MAXSP)
       211 format ((T12,8(A3,'=',A6,:,'; '),A,'=',A6))
    end if

    !  WRITE VOLUME EQUATION NUMBER TABLE

    call VOLEQHEAD(JOSTND)
    write(JOSTND,230)(NSP(J,1)(1:2),VEQNNC(J),VEQNNB(J),J = 1,CFG_MAXSP)
    230 format(4(2X,A2,4X,A11,1X,A10,1X))

    return
  end subroutine SITSET_TETONS_UTAH

end module SITSET_SHARED_MOD
