!======================================!
!   Compute large tree height growth   !
!======================================!
! AK $Id$
! AK implementation of HTGF, HTCONS (MOD12 + SP10), renamed HTGF_AK,
! HTCONS_AK. The AK BINDIMPL routine binds them to the dispatcher in
! dispatch/htgf_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module HTGF_AK_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_AK
  implicit none
  private
  public :: HTGF_AK, HTCONS_AK

contains

  subroutine HTGF_AK
    use VARCFG_MOD, only: CFG_MAXSP
    use BRATIO_MOD, only: BRATIO
    use EXMIST_MOD, only: MISHGF
    use DBCHK_MOD, only: DBCHK
    use MULTS_MOD, only: MULTS
    use COEFFS_MOD, only: HTCON
    use HTCAL_MOD, only: LHCOR2, HCOR2
    use MULTCM_MOD, only: XHMULT
    use ARRAYS_MOD, only: DBH, DG, HT, HTG, IND1, PROB
    use PLOT_MOD, only: ELEV, FINT, RMAI, SITEAR
    use CONTRL_MOD, only: LPERM, LTRIP, ICYC, ITRN, JOSTND, ISCT, IY, YR, SIZCAP
    implicit none

    !   THIS SUBROUTINE COMPUTES THE PREDICTED PERIODIC HEIGHT
    !   INCREMENT FOR EACH CYCLE AND LOADS IT INTO THE ARRAY HTG.
    !   CALLED FROM **TREGRO** DURING REGULAR CYCLING.
    !   ENTRY **HTCONS** IS CALLED FROM **RCON** TO LOAD SITE
    !   DEPENDENT CONSTANTS THAT NEED ONLY BE RESOLVED ONCE.

    ! Number  V  Code  Common Name         FIA  PLANTS Scientific Name
    !   1        SF   Pacific silver fir  011  ABAM   Abies amabilis
    !   2        AF   subalpine fir       019  ABLA   Abies lasiocarpa
    !   3        YC   Alaska cedar        042  CANO9  Callitropsis nootkatensis
    !   4     P  TA   tamarack            071  LALA   Larix laricina
    !   5     P  WS   white spruce        094  PIGL   Picea glauca
    !   6     P  LS   Lutz�s spruce            PILU   Picea lutzii
    !   7     P  BE   black spruce        095  PIMA   Picea mariana
    !   8        SS   Sitka spruce        098  PISI   Picea sitchensis
    !   9        LP   lodgepole pine      108  PICO   Pinus contorta
    !  10        RC   western redcedar    242  THPL   Thuja plicata
    !  11        WH   western hemlock     263  TSHE   Tsuga heterophylla
    !  12        MH   mountain hemlock    264  TSME   Tsuga mertensiana
    !  13     P  OS   other softwoods     298  2TN
    !  14        AD   alder species       350  ALNUS  Alnus species
    !  15        RA   red alder           351  ALRU2  Alnus rubra
    !  16     P  PB   paper birch         375  BEPA   Betula papyrifera
    !  17     P  AB   Alaska birch        376  BENE4  Betula neoalaskana
    !  18     P  BA   balsam poplar       741  POBA2  Populus balsamifera
    !  19     P  AS   quaking aspen       746  POTR5  Populus tremuloides
    !  20     P  CW   black cottonwood    747  POBAT  Populus trichocarpa
    !  21     P  WI   willow species      920  SALIX  Salix species
    !  22     P  SU   Scouler�s willow    928  SASC   Salix scouleriana
    !  23     P  OH   other hardwoods     998  2TB

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG

    integer :: I,I1,I2,I3,ISPC,ITFN

    real    :: D
    real    :: H,POTHTG,SCALE
    real    :: TEMHTG,XHT,XSITE,TEMEL
    real    :: NOPERMH1(MAXSP),NOPERMH2(MAXSP),NOPERMH3(MAXSP)
    real    :: NOPERMH4(MAXSP),NOPERMH5(MAXSP),NOPERMH6(MAXSP)
    real    :: PERMH1(MAXSP),PERMH2(MAXSP),PERMH3(MAXSP)
    real    :: PERMH4(MAXSP),PERMH5(MAXSP),PERMH6(MAXSP)
    real    :: B1,B2,B3,B4,B5,B6
    real    :: BASEHG,PFHMOD
    real    :: HTLO(MAXSP),HTHI(MAXSP),HGBND
    real    :: DG10,DGLT,BRAT

    !  DATA STATEMENTS:

    !      BASE HG INTERCEPT COEFFICIENTS
    data NOPERMH1(1:MAXSP_TABLE)/ &
         & -2.18236,  -2.18236,  -2.955092, -0.663746, -0.501134, &
         & -0.501134, -0.663746, -2.18236,  -3.19512,  -2.979661, &
         & -2.404892, -2.770793, -0.501134, -0.174905, -0.710501, &
         & -0.306839, -0.306839, -0.174905, -0.630114, -0.174905, &
         & -0.174905, -0.174905, -0.174905/

    !      BASE HG DBH^2 COEFFICIENTS
    data NOPERMH2(1:MAXSP_TABLE)/ &
         & -0.000447, -0.000447, -0.000447, -0.003814, -0.003814, &
         & -0.003814, -0.003814, -0.000447, -0.000447, -0.000447, &
         & -0.000447, -0.000447, -0.003814, -0.003814, -0.003814, &
         & -0.003814, -0.003814, -0.003814, -0.003814, -0.003814, &
         & -0.003814, -0.003814, -0.003814/

    !      BASE HG LN(DBH) COEFFICIENTS
    data NOPERMH3(1:MAXSP_TABLE)/ &
         & -0.00488,  -0.00488,   0.125393, 0.176358,  0.209621, &
         & 0.209621,  0.176358, -0.00488,  0.166453,  0.130947, &
         & 0.044809,  0.099358,  0.209621, -0.051622,  0.396143, &
         & 0.062956,  0.062956, -0.051622, 0.068496, -0.051622, &
         & -0.051622, -0.051622, -0.051622/

    !      BASE HG ELEV COEFFICIENTS
    data NOPERMH4(1:MAXSP_TABLE)/ &
         & 0.0,       0.0,       0.0,      -0.000075, -0.000075, &
         & -0.000075, -0.000075,  0.0,       0.0,       0.0, &
         & 0.0,       0.0,      -0.000075, -0.000075, -0.000075, &
         & -0.000075, -0.000075, -0.000075, -0.000075, -0.000075, &
         & -0.000075, -0.000075, -0.000075/

    !      BASE HG LN(SITEINDEX) COEFFICIENTS
    data NOPERMH5(1:MAXSP_TABLE)/ &
         & 0.429243, 0.429243, 0.429243, 0.0,      0.0, &
         & 0.0,      0.0,      0.429243, 0.429243, 0.429243, &
         & 0.429243, 0.429243, 0.0,      0.0,      0.0, &
         & 0.0,      0.0,      0.0,      0.0,      0.0, &
         & 0.0,      0.0,      0.0/

    !      BASE HG LN(DG) COEFFICIENTS
    data NOPERMH6(1:MAXSP_TABLE)/ &
         & 0.489281, 0.489281, 0.376732, 0.560124, 0.517799, &
         & 0.517799, 0.560124, 0.489281, 0.342411, 0.374658, &
         & 0.469563, 0.408836, 0.517799, 0.539313, 0.195472, &
         & 0.392915, 0.392915, 0.539313, 0.367413, 0.539313, &
         & 0.539313, 0.539313, 0.539313/

    !      HG PERMAFROST MOD INTERCEPT COEFFICIENTS
    data PERMH1(1:MAXSP_TABLE)/ &
         & 0.0,       0.0,       0.0,      -0.661722, -0.509243, &
         & -0.509243, -0.661722,  0.0,       0.0,       0.0, &
         & 0.0,       0.0,      -0.509243,  0.0,       0.0, &
         & -0.299268, -0.299268, -0.148618, -0.617425, -0.148618, &
         & -0.148618, -0.148618, -0.148618/

    !      HG PERMAFROST MOD - PERMFROST EFFECT COEFFICIENTS
    data PERMH2(1:MAXSP_TABLE)/ &
         & 0.0,       0.0,       0.0,      -0.130016, -0.130016, &
         & -0.130016, -0.130016,  0.0,       0.0,       0.0, &
         & 0.0,       0.0,      -0.130016,  0.0,       0.0, &
         & -0.130016, -0.130016, -0.130016, -0.130016, -0.130016, &
         & -0.130016, -0.130016, -0.130016/

    !      HG PERMAFROST MOD DBH^2 COEFFICIENTS
    data PERMH3(1:MAXSP_TABLE)/ &
         & 0.0,       0.0,       0.0,      -0.003807, -0.003807, &
         & -0.003807, -0.003807,  0.0,       0.0,       0.0, &
         & 0.0,       0.0,      -0.003807,  0.0,       0.0, &
         & -0.003807, -0.003807, -0.003807, -0.003807, -0.003807, &
         & -0.003807, -0.003807, -0.003807/

    !      HG PERMAFROST MOD LN(DBH) COEFFICIENTS
    data PERMH4(1:MAXSP_TABLE)/ &
         & 0.0,        0.0,       0.0,      0.17915,   0.221303, &
         & 0.221303,   0.17915,   0.0,      0.0,       0.0, &
         & 0.0,        0.0,       0.221303, 0.0,       0.0, &
         & 0.057156,   0.057156, -0.075692, 0.060586, -0.075692, &
         & -0.075692, -0.075692, -0.075692/

    !      HG PERMAFROST ELEV COEFFICIENTS
    data PERMH5(1:MAXSP_TABLE)/ &
         & 0.0,       0.0,       0.0,      -0.000067, -0.000067, &
         & -0.000067, -0.000067,  0.0,       0.0,       0.0, &
         & 0.0,       0.0,      -0.000067,  0.0,       0.0, &
         & -0.000067, -0.000067, -0.000067, -0.000067, -0.000067, &
         & -0.000067, -0.000067, -0.000067/

    !      HG PERMAFROST LN(DG) COEFFICIENTS
    data PERMH6(1:MAXSP_TABLE)/ &
         & 0.0,      0.0,      0.0,      0.537482, 0.509459, &
         & 0.509459, 0.537482, 0.0,      0.0,      0.0, &
         & 0.0,      0.0,      0.509459, 0.0,      0.0, &
         & 0.397696, 0.397696, 0.556616, 0.375558, 0.556616, &
         & 0.556616, 0.556616, 0.556616/

    !  LOWER BOUNDING VALUES FOR HTG BOUNDING. THESE VALUES ARE BASED ON THE
    !  99TH PERCENTILE OF HT VALUES OBSERVED IN THE DATASET USED TO FIT
    !  HEIGHT GROWTH EQUATIONS.
    data HTLO(1:MAXSP_TABLE)/ &
         & 131.0,  83.0,  92.0, 47.0, 78.0, 78.0, 47.0, 131.0, &
         & 70.0, 102.0, 130.0, 83.0, 78.0, 38.0, 86.0,  77.0, &
         & 77.0,  84.0,  76.0, 84.0, 38.0, 55.0, 38.0/

    !  UPPER BOUNDING VALUES USED FOR HTG BOUNDING. THESE VALUES ARE BASED ON
    !  THE MAXIMUM HT VALUES OBSERVED IN THE DATASET USED TO FIT HEIGHT DIAMETER
    !  RELATIONSHIPS.
    data HTHI(1:MAXSP_TABLE)/ &
         & 211.0, 150.0, 139.0,  77.0, 123.0, 123.0,  77.0, 211.0, &
         & 98.0, 151.0, 214.0, 150.0, 123.0,  59.0, 120.0, 102.0, &
         & 102.0, 130.0, 102.0, 130.0,  59.0,  85.0,  59.0/

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'HTGF',4,ICYC)
    if (DEBUG) write(JOSTND,3)ICYC
    3 format(' ENTERING SUBROUTINE HTGF  CYCLE =',I5)

    if (DEBUG)write(JOSTND,*) 'IN HTGF AT BEGINNING,HTCON=', &
         & HTCON(1:CFG_MAXSP),'RMAI=',RMAI,'ELEV=',ELEV

    SCALE = FINT/YR

    !  GET THE HEIGHT GROWTH MULTIPLIERS.

    call MULTS (2,IY(ICYC),XHMULT)

    !  SCALE ELEVATION TERM REQUIRED FOR HG CALCULATION

    TEMEL = ELEV*100

    !   BEGIN SPECIES LOOP:

    do ISPC = 1,CFG_MAXSP
       I1 = ISCT(ISPC,1)
       if (I1 .eq. 0) go to 40
       I2 = ISCT(ISPC,2)
       XSITE = SITEAR(ISPC)
       XHT = XHMULT(ISPC)

       !   BEGIN TREE LOOP WITHIN SPECIES LOOP

       do I3 = I1,I2
          I = IND1(I3)
          H = HT(I)
          D = DBH(I)
          DGLT = DG(I)
          HTG(I) = 0.
          if (DG(I) .le. 0.)DG(I) = 0.0001
          if (PROB(I).le.0.) go to 161

          ! CALCULATE OUTSIDE BARK DIAMETER GROWTH WHICH USED FOR HTG EQUATIONS
          BRAT = BRATIO(ISPC,D,H)
          DG10 = DGLT/BRAT

          ! CONSTRAIN DIAMETER GROWTH TO SMALL VALUE WHEN H OF INCOMING RECORD IS
          ! LESS THAN 4.5 FT.
          if (H .lt. 4.5) DG10 = 0.1

          if (DEBUG)write(JOSTND,*)' I=',I,' ISPC=',ISPC,' D=',D,' BRAT=', &
               & BRAT,' DGLT=',DGLT,' DG10=',DG10

          !  CALCULATE HEIGHT GROWTH FOR ALL SPECIES

          !  ANNUAL HEIGHT INCREMENT (FT/YEAR) IS CALCULATED USING THE FOLLOWING
          !  FUNCTIONAL FORM:

          !  HI = EXP(X)
          !  X = B1 + B2*DBH^2 + B3*LN(DBH) + B4*ELEV + B5*XSITE + B6*DG10

          !  WHERE
          !  HI: ANNUAL HEIGHT INCREMENT
          !  DBH: DIAMETER AT BREAST HEIGHT
          !  ELEV: ELEVATION OF THE STAND
          !  XSITE: SITE INDEX
          !  DG10: 10 YEAR OUTSIDE BARK DIAMETER GROWTH.

          !  HI IS CONVERTED TO 10 YEAR HEIGHT INCREMENT BY HI * 10 (YR)

          !  LOAD HG COEFFICIENTS FOR SPECIES
          B1 = NOPERMH1(ISPC)
          B2 = NOPERMH2(ISPC)
          B3 = NOPERMH3(ISPC)
          B4 = NOPERMH4(ISPC)
          B5 = NOPERMH5(ISPC)
          B6 = NOPERMH6(ISPC)
          BASEHG = EXP(B1 + B2*D**2 + B3*LOG(D) + B4*TEMEL + &
               & B5*LOG(XSITE) + B6*LOG(DG10))

          !  CALCULATE PERMAFROST HEIGHT GROWTH MODIFIER IF LPERM IS TRUE

          !  COMPUTE PERMAFROST MODIFIER BY COMPUTING THE NUMERATOR AND
          !  DENOMINATOR WITH THE EQUATION BELOW. NUMERATOR INCLUDES PERM
          !  FACTOR AND DENOMINATOR DOES NOT. THE RESULTING MODIFIER
          !  SHOULD BE LESS THAN 1.0 IF PERMAFROST IS NOT PRESENT, PFMOD
          !  WILL BE 1.0, NO AFFECT.

          !  HI = EXP(X)
          !  X = B1 + PERM(B2) + B3*DBH^2 + B4*LN(DBH) + B5*ELEV + B6*LOG(DG10)

          !  WHERE
          !  HI: ANNUAL HEIGHT INCREMENT
          !  PERM: PERMAFORST PRESENCE VARIABLE
          !  DBH: DIAMETER AT BREAST HEIGHT
          !  ELEV: ELEVATION OF THE STAND
          !  DG10: 10 YEAR OUTSIDE BARK DIAMETER GROWTH.

          select case (ISPC)
          case (4:7, 13, 16:23)
             B1 = PERMH1(ISPC)
             B2 = PERMH2(ISPC)
             B3 = PERMH3(ISPC)
             B4 = PERMH4(ISPC)
             B5 = PERMH5(ISPC)
             B6 = PERMH6(ISPC)
             if (LPERM) then
                PFHMOD = EXP(B1 + B2 + B3*(D)**2 + B4*LOG(D) + &
                     & B5*TEMEL + B6*LOG(DG10))/BASEHG
                if (PFHMOD.gt.1.0)PFHMOD = 1.0
             else
                PFHMOD = EXP(B1 + B3*(D)**2 + B4*LOG(D) + B5*TEMEL + &
                     & B6*LOG(DG10))/BASEHG
                if (PFHMOD.lt.1.0)PFHMOD = 1.0
             end if
          case default
             PFHMOD = 1.0
          end select
          if (DEBUG)write(JOSTND,*) &
               & 'IN HTGF, ISPC= ',ISPC,' ISCT= ',I1, ' BASEHG=', BASEHG, &
               & ' PFHMOD= ', PFHMOD

          !     ANNUAL HEIGHT GROWTH WITH PERMAFROST MODIFIER
          !     EXPANDED TO PERIOD.
          POTHTG = YR * BASEHG * PFHMOD

          !  ADJUST HEIGHT GROWTH BASED ON SPECIES
          !  AD, WI, OH: ASSUME MULTIPLIER OF 0.45
          !  SU: ASSUME MULTIPLIER OF 0.65
          !  ALL OTHER SPECIES: ASSUME A MULTIPLIER OF 1.00
          select case (ISPC)
          case(14,21,23)
             POTHTG = POTHTG * 0.45
          case(22)
             POTHTG = POTHTG * 0.65
          case default
             POTHTG = POTHTG * 1.00
          end select

          if (DEBUG) write(JOSTND,9) &
               & I, ISPC, DBH(I), HT(I), TEMEL, XSITE, DG10, PFHMOD, POTHTG
          9 format(' IN HTGF: I=',I5,' ISPC=',I5,' DBH=',F7.4,' HT=',F8.4, &
               & ' TEMEL=',F7.2,' XSITE=',F7.2, ' DG10=',F7.4, ' PFHMOD=',F7.4, &
               & ' POTHTG=',F8.4)

          ! BOUND HEIGHT GROWTH BASED ON THE HEIGHT OF THE SPECIES. BOUNDING IS
          ! APPLIED TO AVOID HAVING TREES REACH UNREALISTIC HEIGHTS. HEIGHT GROWTH
          ! IS BOUND BETWEEN VALUES IN HTLO AND HTHI ARRAYS. THE HEIGHT GROWTH
          ! BOUNDING FUNCTION PROPORTIONALLY ADJUSTS HEIGHT GROWTH VALUES SO
          ! HEIGHTS OF SPECIES WILL EVENTUALLY CONVERGE TO THE UPPER HEIGHT
          ! BOUNDING VALUE.

          ! BOUNDING LOGIC:
          ! 1) IF HT IS BETWEEN HTLO AND HTHI VALUES, THEN HEIGHT GROWTH IS
          !    BOUND.
          ! 2) IF THE HT IS BELOW THE HTLO VALUE, THEN HEIGHT GROWTH IS NOT
          !    BOUND.
          ! 3) IF THE HT IS ABOVE THE HTHI VALUE, THEN HEIGHT GROWTH BOUNDING
          !    VALUE IS SET TO 0.1.

          if (HT(I) .ge. HTLO(ISPC) .and. HT(I) .lt. HTHI(ISPC)) then
             HGBND = 1.0 - ((HT(I) - HTLO(ISPC))/(HTHI(ISPC) - HTLO(ISPC)))
             if (HGBND .lt. 0.1) HGBND = 0.1
          else if (HT(I) .lt. HTLO(ISPC)) then
             HGBND = 1.0
          else
             HGBND = 0.1
          end if

          if (DEBUG)write(JOSTND,*)' HT=',HT(I),' HTLO=',HTLO(ISPC),' HTHI=', &
               & HTHI(ISPC),' HGBND=',HGBND

          ! APPLY BOUNDING VALUE TO POTHTG VALUE
          POTHTG = POTHTG * HGBND

          ! ENFORCE MINIMUM HEIGHT GROWTH VALUE IF NECCESARY
          HTG(I) = POTHTG
          if (HTG(I) .le. 0.1) HTG(I) = 0.1

          ! IF SMALL DG THEN MINIMAL HTG

          if (DG(I) .le. 0.04) HTG(I) = 0.1
          if (DEBUG) write(JOSTND,120) &
               & HT(I),HTG(I),DBH(I),DG(I)
          120 format(' HTGF 120F HT,HTG,DBH,DG =',6F10.4)

          161 continue

          !   HEIGHT GROWTH EQUATION, EVALUATED FOR EACH TREE EACH CYCLE
          !   MULTIPLIED BY SCALE TO CHANGE FROM A YR. PERIOD TO FINT AND
          !   MULTIPLIED BY XHT TO APPLY USER SUPPLIED GROWTH MULTIPLIERS.

          HTG(I) = SCALE*XHT*HTG(I)*EXP(HTCON(ISPC))

          !    APPLY DWARF MISTLETOE HEIGHT GROWTH IMPACT HERE,
          !    INSTEAD OF AT EACH FUNCTION IF SPECIAL CASES EXIST.

          HTG(I) = HTG(I)*MISHGF(I,ISPC)
          TEMHTG = HTG(I)

          ! CHECK FOR SIZE CAP COMPLIANCE.

          if ((HT(I)+HTG(I)).gt.SIZCAP(ISPC,4)) then
             HTG(I) = SIZCAP(ISPC,4)-HT(I)
             if (HTG(I) .lt. 0.1) HTG(I) = 0.1
          end if

          if (.not.LTRIP) go to 30
          ITFN = ITRN+2*I-1
          HTG(ITFN) = TEMHTG

          ! CHECK FOR SIZE CAP COMPLIANCE.

          if ((HT(ITFN)+HTG(ITFN)).gt.SIZCAP(ISPC,4)) then
             HTG(ITFN) = SIZCAP(ISPC,4)-HT(ITFN)
             if (HTG(ITFN) .lt. 0.1) HTG(ITFN) = 0.1
          end if

          HTG(ITFN+1) = TEMHTG

          ! CHECK FOR SIZE CAP COMPLIANCE.

          if ((HT(ITFN+1)+HTG(ITFN+1)).gt.SIZCAP(ISPC,4)) then
             HTG(ITFN+1) = SIZCAP(ISPC,4)-HT(ITFN+1)
             if (HTG(ITFN+1) .lt. 0.1) HTG(ITFN+1) = 0.1
          end if

          if (DEBUG) write(JOSTND,9001) HTG(ITFN),HTG(ITFN+1)
          9001 format( ' UPPER HTG =',F8.4,' LOWER HTG =',F8.4)

          !   END OF TREE LOOP

          30 continue
       end do

       !   END OF SPECIES LOOP

       40 continue
    end do
    if (DEBUG)write(JOSTND,9002)ICYC
    9002 format(' LEAVING SUBROUTINE HTGF  CYCLE =',I5)

    return

    entry HTCONS_AK

    !  ENTRY POINT FOR LOADING HEIGHT INCREMENT MODEL COEFFICIENTS THAT
    !  ARE SITE DEPENDENT AND REQUIRE ONE-TIME RESOLUTION.

    !  LOAD OVERALL INTERCEPT FOR EACH SPECIES.

    do ISPC = 1,CFG_MAXSP
       HTCON(ISPC) = 0.0
       if (LHCOR2 .and. HCOR2(ISPC).gt.0.0) HTCON(ISPC) =  &
            & HTCON(ISPC)+ALOG(HCOR2(ISPC))
       50 continue
    end do

    return
  end subroutine HTGF_AK

end module HTGF_AK_MOD
