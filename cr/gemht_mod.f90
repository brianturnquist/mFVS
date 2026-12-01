!================!
!   cr : gemht   !
!================!
! CR $Id$
! Checked home of GEMHT (MOD12f). Internal callers import it from this module,
! so the compiler checks their arguments; cr/gemht.f90 keeps the legacy
! external procedure.
module GEMHT_MOD
  implicit none
  private
  public :: GEMHT

contains

  subroutine GEMHT (IMODTY,HHE,HHU,SI,DP,H,IS,BAT,AP,&
       &BAUTBA,CCF,DGI,BARK,IHTG,HTGI)
    implicit none

    !  FOR SPECIES WHICH HAVE A GENGYM BASES EQUATION,
    !  THIS ROUTINE CALCULATES AN EVEN-AGED HEIGHT GROWTH ESTIMATE,
    !  AND AN UNEVEN-AGED HEIGHT GROWTH ESTIMATE.  THEY GET MESHED
    !  TOGETHER IN HTGF.
    !  FOR SPECIES WHICH USE A SURROGATE EQUATION FROM ANOTHER
    !  VARIANT, THIS ROUTINE CALCULATES A HEIGHT GROWTH ESTIMATE.

    ! Variables
    real    :: AGETEM,HG,HL,RATIO,HTMAX,TEMHT,AGE10,PHG,APTEM,CCFTEM
    real    :: CON,TEMSI,ADJFAC,D10,Y1,Y2,FBY1,FBY2,Z,PSI,H2,HTGI
    real    :: BARK,DGI,CCF,BAUTBA,AP,BAT,H,DP,SI,HHU,HHE,BATEM,HGE
    integer :: IHTG,IS,IMODTY
    IHTG = 0

    !  SPECIES ORDER:
    !   1=AF,  2=CB,  3=DF,  4=GF,  5=WF,  6=MH,  7=RC,  8=WL,  9=BC, 10=LM,
    !  11=LP, 12=PI, 13=PP, 14=WB, 15=SW, 16=UJ, 17=BS, 18=ES, 19=WS, 20=AS,
    !  21=NC, 22=PW, 23=GO, 24=AW, 25=EM, 26=BK, 27=SO, 28=PB, 29=AJ, 30=RM,
    !  31=OJ, 32=ER, 33=PM, 34=PD, 35=AZ, 36=CI, 37=OS, 38=OH

    !  SPECIES EXPANSION:
    !  UJ,AJ,RM,OJ,ER USE CR JU
    !  NC,PW USE CR CO
    !  GO,AW,EM,BK,SO USE CR OA
    !  PB USES CR AS
    !  PM,PD,AZ USE CR PI
    !  CI USES CR PP

    !  COMPUTE EVEN-AGED ESTIMATE AND SET APPROPRIATE BOUNDS
    !  BY MODEL TYPE.

    ! SOUTHWEST MIXED CONIFER TYPE

    if (IMODTY .eq.1) then
       BATEM = BAT * 0.01
       if (BATEM .lt.0.8) BATEM = 0.8

       ! COMPUTE EVEN-AGED HEIGHT GROWTH ESTIMATES -- SWMC
       ! SITE CURVE BREAST HEIGHT AGE, BASE AGE 100 DOUGLAS-FIR
       ! EDMINSTER, MATHIASEN, OLSEN 1991. RES NOTE RM-510.

       AGETEM = AP
       if (AGETEM .gt.210.) AGETEM = 210.
       if (SI .lt.80.) AGETEM = AMAX1(AGETEM,(110.0 - SI))
       HG = 109.559129*(1.0-0.975884*EXP(-0.014377*AGETEM))**1.289266&
            &+ 4.5
       HL = 72.512644*(1.0-0.876961*EXP(-0.020066*AGETEM))**2.016632
       HHE = -((HG - HL) * ((82.488 - SI) / 26.279)) + HG
       if (SI .lt.80.) then
          if (AP .lt. AGETEM) HHE = ((HHE - 4.5) / AGETEM) * AP + 4.5
       else
          if (AP .lt.20.) HHE = (0.02348 * SI - 0.93429) * AP + 4.5
       end if
       RATIO = 1.0 - BAUTBA
       if (RATIO .lt.0.768) RATIO = 0.768
       HHE = HHE * RATIO

       ! SOUTHWEST PONDEROSA PINE TYPE

    else if (IMODTY .eq.2) then
       BATEM = BAT * 0.01
       if (BATEM .lt.0.8) BATEM = 0.8

       ! USE SITE INDEX CURVES FOR HEIGHT IN EVEN-AGED STANDS -- SWPP
       ! SITE CURVE BREAST HEIGHT AGE, BASE AGE 100 PONDEROSA PINE
       ! MINOR 1964.  RES NOTE RM-37.

       AGETEM = AP
       if (AGETEM .gt.210.) AGETEM = 210.
       if (SI .lt.80.) AGETEM = AMAX1(AGETEM,(120.0 - SI))
       HG = 106.493954*(1.0-0.938775*EXP(-0.016066*AGETEM))**1.550720&
            &+ 4.5
       HL = 78.078735*(1.0-0.843715*EXP(-0.020412*AGETEM))**2.280435
       HHE = -((HG - HL) * ((81.5585 - SI) / 21.7149)) + HG
       if (SI .lt.80.) then
          if (AP .lt. AGETEM) HHE = ((HHE-4.5) / AGETEM) * AP + 4.5
       else
          if (AP .lt.20.) HHE = (0.02463 * SI - 1.1025) * AP + 4.5
       end if
       RATIO = 1.0 - BAUTBA
       if (RATIO .lt.0.768) RATIO = 0.768
       HHE = HHE * RATIO

       ! BLACK HILLS PONDEROSA PINE TYPE

    else if (IMODTY .eq.3) then
       BATEM = BAT
       if (BATEM .lt.20.0) BATEM = 20.0

       ! USE SITE INDEX CURVES AS BASIS FOR HEIGHT IN EVEN-AGED STANDS.
       ! CARL'S AMAX FUNCTION BLOWS UP AT AGE 180. THE CONSTANT
       ! 1.2999886 WHICH APPEARS BELOW IS CARL'S FUNCTION EVALUATED
       ! AT AGE 179.  SITE CURVES FLATTEN OFF AT AGE 180.

       ! HH IS A TEN YEAR HEIGHT GROWTH ESTIMATE AND IS SCALED
       ! TO A FINT YEAR BASIS IN HTGF.

       ! COMPUTE EVEN-AGED ESTIMATE OF HEIGHT GROWTH
       ! SITE CURVE TOTAL AGE, BASE AGE 100 PONDEROSA PINE
       ! MEYER 1961. USDA TECH BULL NO 630

       AGETEM = AP
       HTMAX = (SI + 0.3846) * 1.2999886
       if (H .ge. HTMAX) then
          HGE = 0.1
          HHE = H + HGE
          go to 3005
       end if
       if (AGETEM .gt.165.) then
          HGE = 0.1
          HHE = H + HGE
          go to 3005
       end if
       TEMHT = (SI + 0.3846) * (-0.5234 + 1.8234 *&
            &EXP(-(1.0989 - 0.006105 * AGETEM)**2.35))
       AGE10 = AGETEM + 10.0
       HHE = (SI + 0.3846) * (-0.5234 + 1.8234 *&
            &EXP(-(1.0989 - 0.006105 * AGE10 )**2.35))
       RATIO = 1.0 - BAUTBA
       if (RATIO .lt.0.793) RATIO = 0.793
       PHG = HHE - TEMHT
       if (PHG .lt.0.0) PHG = 0.0
       HGE = PHG * RATIO
       HHE = H + HGE
       3005 continue

       !  COMPUTE EVEN-AGED ASPEN ESTIMATE FOR ASPEN

       !       IF(IS .EQ. 20) THEN
       !         AGETEM=AP
       !         IF(AGETEM .LT. 20.) AGETEM=20.
       !         HHE = 4.5 + 2.07151*(SI-4.5)
       !    &          * ((1.0 - EXP(-0.007719*AGETEM))**0.93972)
       !         IF(AP .LT. AGETEM) HHE = ((HHE-4.5)/AGETEM)*AP + 4.5
       !         RATIO = 1.0 - BAUTBA
       !         IF(RATIO .LT. 0.75) RATIO=0.75
       !         PHG = HHE - TEMHT
       !         IF(PHG .LT. 0.0) PHG = 0.0
       !         HGE = PHG * RATIO
       !         HHE = H + HGE
       !       ENDIF

       ! SPRUCE-FIR TYPE

    else if (IMODTY .eq.4) then
       BATEM = BAT
       if (BATEM .lt.20.0) BATEM = 20.0

       !  USE SITE INDEX CURVES AS BASIS FOR HEIGHT IN EVEN-AGED STANDS
       !  SITE CURVE BREAST HEIGHT AGE, BASE AGE 100 ENG SPRUCE/SALPINE FIR
       !  ALEXANDER 1967.  RES PAPER RM32

       AGETEM = AP
       if (AGETEM .lt.30.0) AGETEM = 30.0
       HHE = (2.75780*SI**0.83312) * ((1.0 - EXP(-0.015701*AGETEM))&
            &**(22.71944*SI**(-0.63557))) + 4.5
       if (AP .lt. AGETEM) HHE = ((HHE - 4.5) / AGETEM) * AP+4.5
       RATIO = 1.0 - BAUTBA
       if (RATIO .lt.0.728) RATIO = 0.728
       HHE = HHE * RATIO

       !  LODGEPOLE PINE TYPE

    else if (IMODTY .eq.5) then
       BATEM = BAT
       if (BATEM .lt.20.0) BATEM = 20.0

       !  USE SITE INDEX CURVES AS BASIS FOR HEIGHT IN EVEN-AGED STANDS
       !  SITE CURVE TOTAL AGE, BASE AGE 100 LODGEPOLE PINE
       !  ALEXANDER, TACKLE, DAHMS 1967. RES PAPER RM-29.

       AGETEM = AP
       APTEM = AGETEM
       if (AGETEM .lt.30.0) AGETEM = 30.0
       if (AGETEM .gt.200.0) AGETEM = 200.0
       CCFTEM = CCF - 125.0
       if (CCFTEM .lt.0.0) CCFTEM = 0.0
       HHE = 9.89331 - 0.19177 * AGETEM + 0.00124 * AGETEM * AGETEM&
            &- 0.00082 * CCFTEM * SI + 0.01387 * AGETEM * SI&
            &- 0.0000455 * AGETEM * AGETEM * SI
       if (APTEM .le.30.0) HHE = (HHE / AGETEM) * APTEM
       RATIO = 1.0 - BAUTBA
       if (RATIO .le.0.742) RATIO = 0.742
       HHE = HHE * RATIO

       ! SPACE FOR FUTURE MODEL TYPES INCLUDING ASPEN.

    else
       HHE = 0.
    end if

    !  BRANCH TO EQUATIONS FOR APPROPRIATE SPECIES.

    select case(IS)

       !  SUB-ALPINE FIR
       !  CORKBARK FIR

       !  SWMC,SWPP USE CORKBARK EQN FOR GENGYM SWMC
       !  OTHER MODEL TYPES USE AF/CB EQN FROM GENGYM S-F & LP

    case(1:2)
       if (IMODTY .le.2) then
          HHU = 4.514294 * (SI**0.755380) * ((1.0-EXP(-0.080869*DP))&
               &** (1.409884 * BATEM ** (0.003919))) + 4.5
       else
          HHU = (15.5 + 1.1 * SI) * ((1.0 - EXP(-0.097152 * DP))&
               &** (4.698567 * BATEM ** (-0.252630))) + 4.5
       end if

       !  DOUGLAS-FIR

    case(3)
       BATEM = BAT
       if (BATEM .lt.0.8) BATEM = 0.8
       HHU = 13.096420 * (SI**0.480509) * ((1.0-EXP(-0.077408*DP))&
            &** (1.237589 * BATEM ** (-0.063297))) + 4.5

       !  GRAND FIR
       !  EQN FROM CENTRAL IDAHO VARIANT, HABITAT TYPE 520 (ABGR/CLUN)
       !  SAWTOOTH NATIONAL FOREST.
       !  SI ADJUSTMENT ADDED BY DIXON FOR ELEV = 6000 FT

    case(4)
       CON = 2.03035 - 0.6458 - 0.00013358*H*H - 0.09775*ALOG(DP)&
            &+ 0.23315*ALOG(H)
       HTGI = EXP(CON + 0.62144*ALOG(DGI)) + 0.4809
       TEMSI = SI
       if (TEMSI .lt.40.)TEMSI = 40.
       if (TEMSI .gt.120.)TEMSI = 120.
       if (TEMSI .le.80.) then
          ADJFAC = 0.1 + 0.0125*TEMSI
       else
          ADJFAC = -0.7 + 0.0225*TEMSI
       end if
       HTGI = HTGI*ADJFAC
       IHTG = 1

       !  WHITE FIR

    case(5)
       BATEM = BAT
       if (BATEM .lt.0.8) BATEM = 0.8
       HHU = 13.822088 * (SI**0.462393) * ((1.0-EXP(-0.075766*DP))&
            &** (1.312638 * BATEM ** (-0.040708))) + 4.5

       !  MOUNTAIN HEMLOCK
       !  MH EQUATION FROM NI VARIANT, HABITAT TYPE 710 (TSME/XETE)
       !  SI ADJUSTMENT ADDED BY DIXON, FOR ELEV = 6000 FT

    case(6)
       CON = 1.74090 - 0.6458 - 0.0000446*H*H - 0.09775*ALOG(DP)&
            &+ 0.23315*ALOG(H)
       HTGI = EXP(CON + 0.34003*ALOG(DGI)) + 0.4809
       TEMSI = SI
       if (TEMSI .lt.40.)TEMSI = 40.
       if (TEMSI .gt.70.)TEMSI = 70.
       ADJFAC = 0.36 + 0.012*TEMSI
       HTGI = HTGI*ADJFAC
       IHTG = 1

       !  WESTERN RED CEDAR
       !  EQN FROM NI VARIANT, HABITAT TYPE 550 (THPL/OPHO)
       !  SI ADJUSTMENT ADDED BY DIXON FOR ELEV = 6000 FT

    case(7)
       CON = 2.21104 - 0.9941 - 0.00003631*H*H - 0.1219*ALOG(DP)&
            &+ 0.23315*ALOG(H)
       HTGI = EXP(CON + 0.37042*ALOG(DGI)) + 0.4809
       TEMSI = SI
       if (TEMSI .lt.40.)TEMSI = 40.
       if (TEMSI .gt.110.)TEMSI = 110.
       ADJFAC = 0.0875 + 0.01375*TEMSI
       if (ADJFAC .lt.1.0) ADJFAC = 1.0
       HTGI = HTGI*ADJFAC
       IHTG = 1

       !  WESTERN LARCH
       !  EQN FROM NI VARIANT, 260 HABITAT TYPE, BITTERROOT NF
       !  SI ADJUSTMENT ADDED BY DIXON FOR ELEV = 6000 FT

    case(8)
       CON = 1.81759 + 0.1433 - 0.00002607*H*H - 0.3899*ALOG(DP)&
            &+ 0.23315*ALOG(H)
       HTGI = EXP(CON + 0.75756*ALOG(DGI)) + 0.4809
       TEMSI = SI
       if (TEMSI .lt.40.)TEMSI = 40.
       if (TEMSI .gt.120.)TEMSI = 120.
       ADJFAC = 0.23337 + 0.008333*TEMSI
       HTGI = HTGI*ADJFAC
       IHTG = 1

       !  LIMBER PINE
       !  EQN FROM UT VARIANT
       !  SITE ADJUSTMENT ADDED BY DIXON

    case(10)
       IHTG = 1
       D10 = DP+DGI/BARK
       if (DP.gt.45.1.or. H.gt.94.5.or. D10.gt.45.1) then
          HTGI = 0.1
       else
          Y1 = (DP-0.1)/45.
          Y2 = (H-4.5)/90.
          FBY1 = ALOG(Y1/(1.0-Y1))
          FBY2 = ALOG(Y2/(1.0-Y2))
          Z = (0.30546 + 0.94823*FBY2 - 0.70453*(1.64770+1.35015*FBY1))&
               &* (1.0 - 0.70453**2)**(-0.5)
          PSI = 2.46480*((D10-0.1)/(45.1-D10))**1.00316&
               &*(EXP(Z*((1.0-0.70453**2))**0.5/0.94823))
          H2 = ((PSI/(1.0+PSI))*90.)+4.5
          if (H2.lt. H) H2 = H+0.1
          HTGI = H2-H
          TEMSI = SI
          if (TEMSI .lt.20.)TEMSI = 20.
          if (TEMSI .gt.60.)TEMSI = 60.
          if (TEMSI .lt.40) then
             ADJFAC = 0.2 + 0.015*TEMSI
          else
             ADJFAC = -0.1 + 0.0225*TEMSI
          end if
          HTGI = HTGI * ADJFAC
       end if

       !  LODGEPOLE PINE
       !  WHITEBARK PINE

    case(11,14)
       BATEM = BAT
       if (BATEM .lt.20.0) BATEM = 20.0
       HHU = (8.5 + 1.1 * SI) * ((1.0 - EXP(-0.085004 * DP))&
            &** (1.709643 * BATEM ** (-0.163186))) + 4.5

       !  BRISTLECONE PINE
       !  PINYON PINE, SINGLELEAF PINYON, BORDER PINYON, ARIZONA PINYON PINE
       !  UTAH JUNIPER, ALLIGATOR JUNIPER, ROCKY MTN JUNIPER, ONESEED JUNIPER
       !  EASTERN REDCEDAR
       !  GAMBEL OAK, ARIZONA WHITE OAK, EMORY OAK, BUR OAK, SILVERLEAF OAK
       !  OTHER SOFTWOODS

    case(9,12,16,23:27,29:35,37)
       HHU = 42.269377 * (1.0 - EXP(-0.165687 * DP))&
            &** 1.184734 + 4.5

       !  PONDEROSA PINE, CHIHUAHUA PINE
       !  SF AND LP MODEL TYPES USE BHPP EQN

    case(13,36)
       if (IMODTY .eq.1) then
          HHU = 24.244690 * (SI**0.343864) * ((1.0-EXP(-0.069180*DP))&
               &** (1.251384 * BATEM ** (-0.272018))) + 4.5
       else if (IMODTY .eq.2) then
          HHU = 40.78321 * (SI**0.332614) * ((1.0-EXP(-0.021471*DP))&
               &** (0.922811 * BATEM ** (-0.133923))) + 4.5
       else
          BATEM = BAT * 0.01
          if (BATEM .lt.1.0) BATEM = 1.0
          HHU = 32.108633 * (SI**0.276926) * ((1.0-EXP(-0.057766*DP))&
               &** (0.984340 * BATEM ** (-0.169876))) + 4.5
       end if

       !  WESTERN WHITE PINE

    case(15)
       BATEM = BAT
       if (BATEM .lt.0.8) BATEM = 0.8
       HHU = 18.967185 * (SI**0.379790) * ((1.0-EXP(-0.071482*DP))&
            &** (1.159608 * BATEM ** (-0.099449))) + 4.5

       !  BLUE SPRUCE
       !  WHITE SPRUCE

    case(17,19)
       BATEM = BAT
       if (BATEM .lt.0.8) BATEM = 0.8
       HHU = 54.180173 * (SI**0.177962) * ((1.0-EXP(-0.089253*DP))&
            &** (1.533535 * BATEM ** (-0.028852))) + 4.5

       !  ENGELMANN SPRUCE
       !  SWMC & SWPP USE SWMC EQN
       !  ALL OTHER MODEL TYPES USE S-F EQN

    case(18)
       if (IMODTY .le.2) then
          HHU = 10.616238 * (SI**0.549461) * ((1.0-EXP(-0.087283*DP))&
               &** (1.488355 * BATEM ** (-0.027226))) + 4.5
       else
          HHU = (15.5 + 1.1 * SI) * ((1.0 - EXP(-0.110383 * DP))&
               &** (6.262899 * BATEM ** (-0.286055))) + 4.5
       end if

       !  ASPEN, PAPER BIRCH
       !  NARROWLEAF COTTONWOOD, PLAINS COTTONWOOD
       !  OTHER HARDWOODS

       !  SWMC AND SWPP USE SWMC EQN
       !  ALL OTHER MODEL TYPES USE ASPEN MODEL TYPE EQN

    case(20,21:22,28,38)
       if (IMODTY .le.2) then
          HHU = 14.187987 * (SI**0.416525) * ((1.0-EXP(-0.126806*DP))&
               &** (1.310744 * BATEM ** (-0.245126))) + 4.5
       else
          BATEM = BAT
          if (BATEM .lt.10.) BATEM = 10.
          HHU = (-2.04+1.4534*SI) * ((1.0-EXP(-0.058112*DP))&
               &** (1.894400 * BATEM ** (-0.192979))) + 4.5
       end if

       !  PLACE FOR OTHER SPECIES

    case default
       HHU = 0.

    end select

    return
  end subroutine GEMHT

end module GEMHT_MOD
