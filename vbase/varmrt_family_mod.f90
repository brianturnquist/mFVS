!===========================!
!   vbase : varmrt_family   !
!===========================!
! Provenance (USFS FVS c2105365):
!   VARMRT_CA    ca/varmrt.f CA, OC
!   VARMRT_CR    cr/varmrt.f CR
!   VARMRT_EC    ec/varmrt.f EC
!   VARMRT_SN    sn/varmrt.f SN
!   VARMRT_WS    ws/varmrt.f WS
!   VARMRT_VBASE cs/varmrt.f CS, LS, NE | vbase/varmrt_vbase_mod.f90
! The other VBASE banks are from ls/varmrt.f and ne/varmrt.f.
! ON retains its own shade-tolerance and allocation implementation.
module VARMRT_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_CA, MAXSP_CR, MAXSP_CS, MAXSP_EC, &
       &MAXSP_LS, MAXSP_NE, MAXSP_SN, MAXSP_WS
  implicit none
  private
  public :: VARMRT_FAMILY

  integer, parameter :: PERCENTILE = 1, CROWN_RATIO = 2, MIXED_CROWN = 3, RELATIVE_HEIGHT = 4

  ! Keep the tolerance coefficients in native species order. The percentile
  ! equations use the bank as intolerance weights. The relative-height
  ! equation uses one minus the bank's tolerance values.

  ! SPECIES ORDER IN CA VARIANT:
  !  1=PC  2=IC  3=RC  4=WF  5=RF  6=SH  7=DF  8=WH  9=MH 10=WB
  ! 11=KP 12=LP 13=CP 14=LM 15=JP 16=SP 17=WP 18=PP 19=MP 20=GP
  ! 21=JU 22=BR 23=GS 24=PY 25=OS 26=LO 27=CY 28=BL 29=EO 30=WO
  ! 31=BO 32=VO 33=IO 34=BM 35=BU 36=RA 37=MA 38=GC 39=DG 40=FL
  ! 41=WN 42=TO 43=SY 44=AS 45=CW 46=WI 47=CN 48=CL 49=OH 50=RW
  real, parameter :: VARADJ_CA(MAXSP_CA) = [&
         &0.60, 0.60, 0.60, 0.55, 0.50, 0.50, 0.65, 0.65, 0.75, 0.90,&
         &0.90, 0.90, 1.10, 0.90, 0.85, 0.70, 0.75, 0.85, 0.85, 1.10,&
         &1.10, 0.65, 0.80, 0.55, 0.65, 1.00, 1.00, 1.00, 1.00, 1.00,&
         &1.00, 1.00, 1.00, 0.80, 0.80, 1.00, 0.80, 0.80, 0.80, 0.80,&
         &0.80, 0.55, 0.80, 0.80, 0.80, 1.00, 1.00, 1.00, 1.00, 0.80]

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
  real, parameter :: VARADJ_CR(MAXSP_CR) = [&
         &0.10, 0.10, 0.50, 0.30, 0.30, 0.30, 0.10, 0.90, 0.90, 0.90,&
         &0.70, 0.70, 0.70, 0.90, 0.50, 0.70, 0.50, 0.30, 0.30, 0.90,&
         &0.90, 0.90, 0.70, 0.70, 0.70, 0.70, 0.70, 0.90, 0.70, 0.70,&
         &0.70, 0.70, 0.70, 0.70, 0.70, 0.70, 0.70, 0.90]

  !  SPECIES LIST FOR EAST CASCADES VARIANT.
  !   1 = WESTERN WHITE PINE      (WP)    PINUS MONTICOLA
  !   2 = WESTERN LARCH           (WL)    LARIX OCCIDENTALIS
  !   3 = DOUGLAS-FIR             (DF)    PSEUDOTSUGA MENZIESII
  !   4 = PACIFIC SILVER FIR      (SF)    ABIES AMABILIS
  !   5 = WESTERN REDCEDAR        (RC)    THUJA PLICATA
  !   6 = GRAND FIR               (GF)    ABIES GRANDIS
  !   7 = LODGEPOLE PINE          (LP)    PINUS CONTORTA
  !   8 = ENGELMANN SPRUCE        (ES)    PICEA ENGELMANNII
  !   9 = SUBALPINE FIR           (AF)    ABIES LASIOCARPA
  !  10 = PONDEROSA PINE          (PP)    PINUS PONDEROSA
  !  11 = WESTERN HEMLOCK         (WH)    TSUGA HETEROPHYLLA
  !  12 = MOUNTAIN HEMLOCK        (MH)    TSUGA MERTENSIANA
  !  13 = PACIFIC YEW             (PY)    TAXUS BREVIFOLIA
  !  14 = WHITEBARK PINE          (WB)    PINUS ALBICAULIS
  !  15 = NOBLE FIR               (NF)    ABIES PROCERA
  !  16 = WHITE FIR               (WF)    ABIES CONCOLOR
  !  17 = SUBALPINE LARCH         (LL)    LARIX LYALLII
  !  18 = ALASKA CEDAR            (YC)    CALLITROPSIS NOOTKATENSIS
  !  19 = WESTERN JUNIPER         (WJ)    JUNIPERUS OCCIDENTALIS
  !  20 = BIGLEAF MAPLE           (BM)    ACER MACROPHYLLUM
  !  21 = VINE MAPLE              (VN)    ACER CIRCINATUM
  !  22 = RED ALDER               (RA)    ALNUS RUBRA
  !  23 = PAPER BIRCH             (PB)    BETULA PAPYRIFERA
  !  24 = GIANT CHINQUAPIN        (GC)    CHRYSOLEPIS CHRYSOPHYLLA
  !  25 = PACIFIC DOGWOOD         (DG)    CORNUS NUTTALLII
  !  26 = QUAKING ASPEN           (AS)    POPULUS TREMULOIDES
  !  27 = BLACK COTTONWOOD        (CW)    POPULUS BALSAMIFERA var. TRICHOCARPA
  !  28 = OREGON WHITE OAK        (WO)    QUERCUS GARRYANA
  !  29 = CHERRY AND PLUM SPECIES (PL)    PRUNUS sp.
  !  30 = WILLOW SPECIES          (WI)    SALIX sp.
  !  31 = OTHER SOFTWOODS         (OS)
  !  32 = OTHER HARDWOODS         (OH)
  ! SHADE TOLERANCE LEVELS (SEE **HTGF** AND **MORTS**):
  !   VERY TOLERANT: 4=SF,  5=RC, 11=WH, 13=PY, 25=DG
  !                  USE SF FOR WH; USE RC FOR PY AND DG
  !        TOLERANT: 6=GF,  8=ES,  9=AF, 16=WF, 18=YC
  !                  USE GF FOR WF AND YC
  !    INTERMEDIATE: 1=WP,  3=DF, 12=MH, 14=WB, 15=NF, 24=GC, 28=WO, 31=OS
  !                  USE WP FOR WB, NF, GC, WO; USE OS FOR MH
  !      INTOLERANT:10=PP, 19=WJ, 22=RA, 23=PB, 29=PL
  !                  USE PP FOR WJ, RA, PB, PL
  ! VERY INTOLERANT: 2=WL,  7=LP, 17=LL, 20=BM, 21=VN, 26=AS, 27=CW, 30=WI, 32=OH
  !                  USE LP FOR LL, BM, VN, AS, CW, WI, OH
  real, parameter :: VARADJ_EC(MAXSP_EC) = [&
         &0.85, 1.00, 0.55, 0.60, 0.60, 0.50, 0.90, 0.50, 0.60, 0.85,&
         &0.60, 0.75, 0.60, 0.85, 0.85, 0.50, 0.90, 0.50, 0.85, 0.90,&
         &0.90, 0.85, 0.85, 0.85, 0.60, 0.90, 0.90, 0.85, 0.85, 0.90,&
         &0.75, 0.90]

  !  SPECIES ORDER:
  !         1=FR,   2=JU,   3=PI,   4=PU,   5=SP,   6=SA
  !         7=SR,   8=LL,   9=TM,   10=PP,  11=PD,  12=WP
  !         13=LP,  14=VP,  15=BY,  16=PC,  17=HM,  18=FM
  !         19=BE,  20=RM,  21=SV,  22=SM,  23=BU,  24=BB
  !         25=SB,  26=AH,  27=HI,  28=CA,  29=HB,  30=RD
  !         31=DW,  32=PS,  33=AB,  34=AS,  35=WA,  36=BA
  !         37=GA,  38=HL,  39=LB,  40=HA,  41=HY,  42=BN
  !         43=WN,  44=SU,  45=YP,  46=MG,  47=CT,  48=MS
  !         49=MV,  50=ML,  51=AP,  52=MB,  53=WT,  54=BG
  !         55=TS,  56=HH,  57=SD,  58=RA,  59=SY,  60=CW
  !         61=BT,  62=BC,  63=WO,  64=SO,  65=SK,  66=CB
  !         67=TO,  68=LK,  69=OV,  70=BJ,  71=SN,  72=CK
  !         73=WK,  74=CO,  75=RO,  76=QS,  77=PO,  78=BO
  !         79=LO,  80=BK,  81=WI,  82=SS,  83=BW,  84=EL
  !         85=WE,  86=AE,  87=RL,  88=OS,  89=OH,  90=OT
  real, parameter :: VARADJ_SN(MAXSP_SN) = [&
         &0.1,  0.7,  0.3,  0.7,  0.7,  0.7,  0.1,  0.7,  0.7,  0.7,&
         &0.7,  0.5,  0.7,  0.7,  0.5,  0.5,  0.1,  0.3,  0.3,  0.3,&
         &0.3,  0.1,  0.3,  0.7,  0.7,  0.1,  0.5,  0.7,  0.5,  0.3,&
         &0.1,  0.1,  0.1,  0.3,  0.7,  0.7,  0.3,  0.7,  0.3,  0.3,&
         &0.1,  0.7,  0.7,  0.7,  0.7,  0.3,  0.5,  0.3,  0.5,  0.3,&
         &0.7,  0.3,  0.7,  0.3,  0.7,  0.3,  0.3,  0.3,  0.5,  0.9,&
         &0.9,  0.7,  0.5,  0.9,  0.5,  0.7,  0.7,  0.3,  0.5,  0.7,&
         &0.7,  0.7,  0.7,  0.5,  0.5,  0.7,  0.7,  0.5,  0.5,  0.9,&
         &0.9,  0.7,  0.3,  0.5,  0.3,  0.5,  0.3,  0.5,  0.5,  0.5]

  !     SPECIES LIST FOR WESTERN SIERRAS VARIANT.
  !     1 = SUGAR PINE (SP)                   PINUS LAMBERTIANA
  !     2 = DOUGLAS-FIR (DF)                  PSEUDOTSUGA MENZIESII
  !     3 = WHITE FIR (WF)                    ABIES CONCOLOR
  !     4 = GIANT SEQUOIA (GS)                SEQUOIADENDRON GIGANTEAUM
  !     5 = INCENSE CEDAR (IC)                LIBOCEDRUS DECURRENS
  !     6 = JEFFREY PINE (JP)                 PINUS JEFFREYI
  !     7 = CALIFORNIA RED FIR (RF)           ABIES MAGNIFICA
  !     8 = PONDEROSA PINE (PP)               PINUS PONDEROSA
  !     9 = LODGEPOLE PINE (LP)               PINUS CONTORTA
  !    10 = WHITEBARK PINE (WB)               PINUS ALBICAULIS
  !    11 = WESTERN WHITE PINE (WP)           PINUS MONTICOLA
  !    12 = SINGLELEAF PINYON (PM)            PINUS MONOPHYLLA
  !    13 = PACIFIC SILVER FIR (SF)           ABIES AMABILIS
  !    14 = KNOBCONE PINE (KP)                PINUS ATTENUATA
  !    15 = FOXTAIL PINE (FP)                 PINUS BALFOURIANA
  !    16 = COULTER PINE (CP)                 PINUS COULTERI
  !    17 = LIMBER PINE (LM)                  PINUS FLEXILIS
  !    18 = MONTEREY PINE (MP)                PINUS RADIATA
  !    19 = GRAY PINE (GP)                    PINUS SABINIANA
  !         (OR CALIFORNIA FOOTHILL PINE)
  !    20 = WASHOE PINE (WE)                  PINUS WASHOENSIS
  !    21 = GREAT BASIN BRISTLECONE PINE (GB) PINUS LONGAEVA
  !    22 = BIGCONE DOUGLAS-FIR (BD)          PSEUDOTSUGA MACROCARPA
  !    23 = REDWOOD (RW)                      SEQUOIA SEMPERVIRENS
  !    24 = MOUNTAIN HEMLOCK (MH)             TSUGA MERTENSIANA
  !    25 = WESTERN JUNIPER (WJ)              JUNIPERUS OCIDENTALIS
  !    26 = UTAH JUNIPER (UJ)                 JUNIPERUS OSTEOSPERMA
  !    27 = CALIFORNIA JUNIPER (CJ)           JUNIPERUS CALIFORNICA
  !    28 = CALIFORNIA LIVE OAK (LO)          QUERCUS AGRIFOLIA
  !    29 = CANYON LIVE OAK (CY)              QUERCUS CHRYSOLEPSIS
  !    30 = BLUE OAK (BL)                     QUERCUS DOUGLASII
  !    31 = CALIFORNIA BLACK OAK (BO)         QUERQUS KELLOGGII
  !    32 = VALLEY OAK (VO)                   QUERCUS LOBATA
  !         (OR CALIFORNIA WHITE OAK)
  !    33 = INTERIOR LIVE OAK (IO)            QUERCUS WISLIZENI
  !    34 = TANOAK (TO)                       LITHOCARPUS DENSIFLORUS
  !    35 = GIANT CHINQUAPIN (GC)             CHRYSOLEPIS CHRYSOPHYLLA
  !    36 = QUAKING ASPEN (AS)                POPULUS TREMULOIDES
  !    37 = CALIFORNIA-LAUREL (CL)            UMBELLULARIA CALIFORNICA
  !    38 = PACIFIC MADRONE (MA)              ARBUTUS MENZIESII
  !    39 = PACIFIC DOGWOOD (DG)              CORNUS NUTTALLII
  !    40 = BIGLEAF MAPLE (BM)                ACER MACROPHYLLUM
  !    41 = CURLLEAF MOUNTAIN-MAHOGANY (MC)   CERCOCARPUS LEDIFOLIUS
  !    42 = OTHER SOFTWOODS (OS)
  !    43 = OTHER HARDWOODS (OH)
  !  SURROGATE EQUATION ASSIGNMENT:
  !    FROM EXISTING WS EQUATIONS --
  !      USE 1(SP) FOR 11(WP) AND 24(MH)
  !      USE 2(DF) FOR 22(BD)
  !      USE 3(WF) FOR 13(SF)
  !      USE 4(GS) FOR 23(RW)
  !      USE 8(PP) FOR 18(MP)
  !      USE 34(TO) FOR 35(GC), 36(AS), 37(CL), 38(MA), AND 39(DG)
  !      USE 31(BO) FOR 28(LO), 29(CY), 30(BL), 32(VO), 33(IO), 40(BM), AND
  !                     43(OH)
  !    FROM CA VARIANT --
  !      USE CA11(KP) FOR 12(PM), 14(KP), 15(FP), 16(CP), 17(LM), 19(GP), 20(WE),
  !                       25(WJ), 26(WJ), AND 27(CJ)
  !      USE CA12(LP) FOR 9(LP) AND 10(WB)
  !    FROM SO VARIANT --
  !      USE SO30(MC) FOR 41(MC)
  !    FROM UT VARIANT --
  !      USE UT17(GB) FOR 21(GB)
  real, parameter :: VARADJ_WS(MAXSP_WS) = [&
         &0.70, 0.65, 0.55, 0.80, 0.60, 0.85, 0.50, 0.85, 0.90, 0.90,&
         &0.70, 0.90, 0.55, 0.90, 0.90, 0.90, 0.90, 0.85, 0.90, 0.90,&
         &0.90, 0.65, 0.80, 0.70, 0.90, 0.90, 0.90, 1.00, 1.00, 1.00,&
         &1.00, 1.00, 1.00, 0.55, 0.55, 0.55, 0.55, 0.55, 0.55, 1.00,&
         &1.10, 0.75, 1.00]

  !  CS SHADE TOLERANCE.
  real, parameter :: VARADJ_CS(MAXSP_CS) = [&
         &0.20, 0.70, 0.30, 0.30, 0.30, 0.30, 0.50, 0.30, 0.30, 0.30,&
         &0.70, 0.30, 0.30, 0.50, 0.50, 0.90, 0.30, 0.50, 0.50, 0.50,&
         &0.50, 0.50, 0.50, 0.70, 0.30, 0.50, 0.30, 0.10, 0.85, 0.70,&
         &0.70, 0.40, 0.50, 0.50, 0.50, 0.30, 0.50, 0.50, 0.70, 0.50,&
         &0.30, 0.70, 0.90, 0.30, 0.30, 0.70, 0.50, 0.50, 0.50, 0.50,&
         &0.10, 0.70, 0.30, 0.50, 0.50, 0.30, 0.30, 0.70, 0.50, 0.30,&
         &0.30, 0.30, 0.50, 0.30, 0.90, 0.30, 0.70, 0.50, 0.30, 0.30,&
         &0.70, 0.90, 0.70, 0.10, 0.10, 0.10, 0.10, 0.30, 0.50, 0.50,&
         &0.30, 0.30, 0.90, 0.10, 0.30, 0.90, 0.30, 0.90, 0.30, 0.10,&
         &0.30, 0.50, 0.50, 0.30, 0.70, 0.70]

  !  LS SHADE TOLERANCE.
  real, parameter :: VARADJ_LS(MAXSP_LS) = [&
         &0.30, 0.30, 0.30, 0.30, 0.50, 0.50, 0.50, 0.90, 0.70, 0.10,&
         &0.70, 0.70, 0.30, 0.20, 0.30, 0.70, 0.10, 0.70, 0.85, 0.40,&
         &0.50, 0.70, 0.50, 0.50, 0.70, 0.90, 0.10, 0.70, 0.30, 0.50,&
         &0.50, 0.50, 0.30, 0.50, 0.50, 0.90, 0.50, 0.50, 0.50, 0.10,&
         &0.10, 0.10, 0.30, 0.10, 0.30, 0.30, 0.70, 0.10, 0.30, 0.70,&
         &0.90, 0.50, 0.90, 0.90, 0.50, 0.90, 0.30, 0.40, 0.30, 0.50,&
         &0.10, 0.50, 0.30, 0.90, 0.10, 0.50, 0.30, 0.50]

  !  NE SHADE TOLERANCE.
  real, parameter :: VARADJ_NE(MAXSP_NE) = [&
         &0.90, 0.10, 0.50, 0.80, 0.50, 0.70, 0.50, 0.30, 0.50, 0.30,&
         &0.30, 0.70, 0.50, 0.20, 0.50, 0.70, 0.90, 0.30, 0.30, 0.30,&
         &0.30, 0.30, 0.30, 0.30, 0.30, 0.85, 0.90, 0.10, 0.70, 0.50,&
         &0.30, 0.30, 0.30, 0.30, 0.50, 0.50, 0.90, 0.50, 0.30, 0.70,&
         &0.30, 0.30, 0.30, 0.70, 0.50, 0.30, 0.30, 0.50, 0.10, 0.10,&
         &0.10, 0.10, 0.30, 0.40, 0.50, 0.50, 0.30, 0.30, 0.30, 0.10,&
         &0.30, 0.30, 0.30, 0.50, 0.50, 0.30, 0.50, 0.50, 0.50, 0.30,&
         &0.30, 0.70, 0.70, 0.30, 0.50, 0.90, 0.90, 0.30, 0.30, 0.30,&
         &0.70, 0.50, 0.40, 0.30, 0.30, 0.70, 0.30, 0.50, 0.30, 0.10,&
         &0.10, 0.30, 0.70, 0.70, 0.50, 0.50, 0.70, 0.30, 0.70, 0.90,&
         &0.30, 0.50, 0.90, 0.90, 0.30, 0.70, 0.30, 0.10]

contains

  subroutine VARMRT_FAMILY(TOKILL,DEBUG,SUMKIL)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    real    :: TOKILL,SUMKIL
    logical :: DEBUG

    select case (CFG_VARIANTCD)
    case ('CA', 'OC')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_CA,PERCENTILE)
    case ('CR')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_CR,CROWN_RATIO)
    case ('CS')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_CS,RELATIVE_HEIGHT)
    case ('EC')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_EC,PERCENTILE)
    case ('LS')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_LS,RELATIVE_HEIGHT)
    case ('NE')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_NE,RELATIVE_HEIGHT)
    case ('SN')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_SN,PERCENTILE)
    case ('WS')
       call DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ_WS,MIXED_CROWN)
    case default
       call DISPATCH_UNBOUND('VARMRT_FAMILY')
    end select
  end subroutine VARMRT_FAMILY

  subroutine DISTRIBUTE_MORTALITY(TOKILL,DEBUG,SUMKIL,VARADJ,FORM)
    use MORTALLOC_MOD, only: MORTALLOC
    use ARRAYS_MOD, only: HT, ICR, ISP, PCT, PROB, WK2
    use PLOT_MOD, only: AVH
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND
    implicit none

    ! SUBROUTINE TO DISTRIBUTE MORTALITY ACCORDING TO PERCENTILE AND
    ! SPECIES TOLERANCE.

    include 'PRGPRM.f90'

    real, intent(in) :: VARADJ(:)
    integer, intent(in) :: FORM
    real    :: TEMWK2(MAXTRE),EFFTR(MAXTRE),SUMKIL,TOKILL,PEFF,CRI,RELHTA
    integer :: I,JPASS,JSPC,IG
    real    :: TEMKIL,PASS1
    logical :: DEBUG

    ! TOKILL = NUMBER OF TREES TO KILL THIS CYCLE
    ! SUMKIL = RUNNING TOTAL OF NUMBER OF TREES KILLED SO FAR
    !  PASS1 = NUMBER OF TREES KILLED IN ONE PASS THROUGH THE TREELIST
    !          WITH THE SPECIFIED TREE LEVEL MORTALITY EFFICIENCIES
    !  JPASS = VARIABLE TO TRACK THE NUMBER OF PASSES THROUGH THE LOGIC

    if (DEBUG)write(JOSTND,20)ICYC,TOKILL
    20 format('0ENTERING VARMRT CYCLE =',I3,' DENSITY RELATED TOKILL = ',&
         &F6.1)

    ! DETERMINE TOTAL NUMBER OF TREES TO KILL IF BACKGROUND MORTALITY
    ! IS STILL IN EFFECT.

    if (TOKILL .eq.0.0) then
       do I = 1,ITRN
          TOKILL = TOKILL+WK2(I)
       end do
       if (DEBUG)write(JOSTND,*)' BACKGROUND TOKILL = ',TOKILL
    end if

    ! INITIALIZE SCALARS AND ARRAYS.

    TEMKIL = TOKILL
    JPASS = 0
    PASS1 = 0.
    SUMKIL = 0.
    do I = 1,ITRN
       WK2(I) = 0.
       TEMWK2(I) = 0.
       EFFTR(I) = 0.
    end do

    ! PASS THROUGH THE TREELIST AND LOAD MORTALITY EFFICIENCY VALUES FOR
    ! EACH TREE RECORD.
    ! CALCULATE HOW MANY TPA WILL BE KILLED IN ONE PASS THROUGH THE TREELIST
    ! WITH EFFICIENCY VALUES SET AT THIS LEVEL.

    do I = 1,ITRN
       JSPC = ISP(I)
       select case (FORM)
       case (CROWN_RATIO)
          CRI = FLOAT(ICR(I))
          ! CR caps the live crown ratio for species 23 through 27.
          if ((JSPC.ge.23.and. JSPC.le.27) .and. CRI.gt.50)CRI = 50
       case (MIXED_CROWN)
          CRI = FLOAT(ICR(I))
       end select

       select case (FORM)
       case (RELATIVE_HEIGHT)
          RELHTA = 100.
          if (AVH .gt.0.)RELHTA = MIN((HT(I)/AVH),1.0)*100.
          PEFF = 0.84525 - 0.01074*RELHTA + 0.0000002*RELHTA**3.0
       case (PERCENTILE, CROWN_RATIO, MIXED_CROWN)
          PEFF = 0.84525 - 0.01074*PCT(I) + 0.0000002*PCT(I)**3.0
       end select
       if (PEFF .gt.1.0) PEFF = 1.0
       if (PEFF .lt.0.01) PEFF = 0.01

       select case (FORM)
       case (RELATIVE_HEIGHT)
          EFFTR(I) = PEFF * (1.0-VARADJ(JSPC)) * 0.1
       case (CROWN_RATIO)
          EFFTR(I) = PEFF * ((100.-CRI)/100.) * VARADJ(JSPC) * 0.01
       case (MIXED_CROWN)
          select case (JSPC)
          case (21)
             ! Species using the CR equation.
             EFFTR(I) = PEFF * ((100.-CRI)/100.) * VARADJ(JSPC) * 0.01
          case default
             EFFTR(I) = PEFF * VARADJ(JSPC) * 0.1
          end select
       case (PERCENTILE)
          EFFTR(I) = PEFF * VARADJ(JSPC) * 0.1
       end select
       PASS1 = PASS1 + PROB(I)*EFFTR(I)
    end do
    if (DEBUG)write(JOSTND,30)ITRN,(EFFTR(IG),IG = 1,ITRN)
    30 format(' MORTALITY EFFICIENCY VALUES, ITRN = ',I7,&
         &(/10F10.5))
    if (DEBUG)write(JOSTND,*)' TREES KILLED IN ONE PASS = ',PASS1

    ! Use the original allocation passes once efficiencies are set.

    call MORTALLOC(TOKILL,DEBUG,SUMKIL,PASS1,TEMKIL,JPASS,EFFTR,TEMWK2)

    return
  end subroutine DISTRIBUTE_MORTALITY

end module VARMRT_FAMILY_MOD
