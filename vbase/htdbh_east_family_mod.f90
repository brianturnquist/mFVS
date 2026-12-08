!======================================================!
!   Convert diameter and height in CS, LS, NE and ON   !
!======================================================!
! CS, LS and NE use a common Wykoff/Curtis-Arney routine with separate
! species tables. ON continues to use the LS tables.
! Source: cs/htdbh.f, ls/htdbh.f and ne/htdbh.f.
module HTDBH_EAST_FAMILY_MOD
  implicit none
  private
  public :: HTDBH_EAST

contains

  subroutine HTDBH_EAST (IFOR,ISPC,D,H,MODE)
    use DBCHK_MOD, only: DBCHK
    use COEFFS_MOD, only: HT1, HT2
    use CONTRL_MOD, only: ICYC, JOSTND, VARACD
    implicit none

    !  THIS SUBROUTINE CONTAINS THE DEFAULT HEIGHT-DIAMETER RELATIONSHIPS
    !  FROM THE INVENTORY DATA.  IT IS CALLED FROM CRATET TO DUB MISSING
    !  HEIGHTS, AND FROM REGENT TO ESTIMATE DIAMETERS (PROVIDED IN BOTH
    !  CASES THAT LHTDRG IS SET TO .TRUE.).

    !  COEFFICIENTS DEVELOPED FOR THE SN VARIANT USING SOUTHERN TREE DATA.

    !  DEFINITION OF VARIABLES:
    !         D = DIAMETER AT BREAST HEIGHT
    !         H = TOTAL TREE HEIGHT (STUMP TO TIP)
    !         DB= BUDWIDTH(INCHES) AT HEIGHT = 5.51 FT.

    !  LOCAL ARRAYS
    !         SNALL = CURTIS-ARNEY COEFFICIENTS FOR ALL SPECIES.  ALL
    !                 SOUTHERN TREE DATA WERE USED IN DEVELOPMENT OF
    !                 THESE COEFFS.
    !        SNDBAL = BUDWITH, TRANSITION DIAMETER, ESTIMATES FOR ALL
    !                 SPECIES
    !        IWYKCA = 0 IF USING WKYOFF EQNS; 1 IF USING CURTIS-ARNEY

    !      MODE = MODE OF OPERATING THIS SUBROUTINE
    !             0 IF DIAMETER IS PROVIDED AND HEIGHT IS DESIRED
    !             1 IF HEIGHT IS PROVIDED AND DIAMETER IS DESIRED

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: COEFF(3)
    integer :: IWYKCA
    integer :: MODE,ISPC,IFOR,J,I
    real    :: H,D,P2,P3,P4,DB,HAT3
    logical :: DEBUG

    real :: SNALL_CS(3,96),SNDBAL_CS(96)
    integer :: IWYKCA_CS(96)
    real :: SNALL_LS(3,72),SNDBAL_LS(72)
    integer :: IWYKCA_LS(72)
    real :: SNALL_NE(3,108),SNDBAL_NE(108)
    integer :: IWYKCA_NE(108)

    ! CS coefficients, minimum diameters and equation flags in native species order.
    data ((SNALL_CS(I,J),I = 1,3), J = 1,15)/&
         ! 1=EASTERN REDCEDAR       USE SN VIRGINIA PINE (14)
         &926.1802712,     4.46209203,     -0.20053974 ,&
         ! 2=JUNIPER (SP.)          USE SN JUNIPER (SP.) (2)
         &212.7932729,     3.47154903,     -0.3258523  ,&
         ! 3=SHORTLEAF PINE         USE SN SHORTLEAF PINE (5)
         &444.0921666,     4.11876312,     -0.30617043 ,&
         ! 4=VIRGINIA PINE          USE SN VIRGINIA PINE (14)
         &926.1802712,     4.46209203,     -0.20053974 ,&
         ! 5=LOBLOLLY PINE          USE SN LOBLOLLY PINE (13)
         &243.860648,      4.28460566,     -0.47130185 ,&
         ! 6=OTHER SOFTWOODS        USE SN JUNIPER (SP.) (2)
         &212.7932729,     3.47154903,     -0.32585230 ,&
         ! 7=EASTERN WHITE PINE     USE SN EASTERN WHITE PINE (12)
         &2108.844224,     5.65948135,     -0.18563136 ,&
         ! 8=BLACK WALNUT           USE SN BLACK WALNUT (43)
         &93.71042027,     3.6575094,      -0.88246833 ,&
         ! 9=BUTTERNUT              USE SN BUTTERNUT (42)
         &285.8797853,     3.52138815,     -0.3193688  ,&
         ! 10=TUPELO (SP.)          USE SN BLACKGUM/BLACK TUPELO (54)
         &319.9788466,     3.67313408,     -0.30651323 ,&
         ! 11=SWAMP TUPELO          USE SN SWAMP TUPELO (55)
         &252.3566527,     3.24398683,     -0.33343129 ,&
         ! 12=WATER TUPELO          USE SN WATER TUPELO (53)
         &163.9728054,     2.76819717,     -0.44098009 ,&
         ! 13=BLACKGUM/BLACK TUPELO USE SN BLACKGUM/BLACK TUPELO (54)
         &319.9788466,     3.67313408,     -0.30651323 ,&
         ! 14=SELECT HICKORY        USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 15=SHAGBARK HICKORY      USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 /

    data ((SNALL_CS(I,J),I = 1,3), J = 16,30)/&
         ! 16=SHELLBARK HICKORY     USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 17=MOCKERNUT HICKORY     USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 18=PIGNUT HICKORY        USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 19=HICKORY (SP.)         USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 20=WATER HICKORY         USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 21=BITTERNUT HICKORY     USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 22=PECAN                 USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 23=BLACK HICKORY         USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 24=AMERICAN BEECH        USE SN AMERICAN BEECH (33)
         &526.1392688,     3.89232121,     -0.22587084 ,&
         ! 25=BLACK ASH             USE SN BLACK ASH (36)
         &178.9307637,     4.92861465,     -0.63777014 ,&
         ! 26=PUMPKIN ASH           USE SN ASH (34)
         &251.4042514,     3.26919806,     -0.35905996 ,&
         ! 27=BLUE ASH              USE SN ASH (34)
         &251.4042514,     3.26919806,     -0.35905996 ,&
         ! 28=EASTERN COTTONWOOD    USE SN COTTONWOOD (60)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 29=RED MAPLE             USE SN RED MAPLE (20)
         &268.5564351,     3.11432843,     -0.29411156 ,&
         ! 30=BOXELDER              USE SN BUTTERNUT (42)
         &285.8797853,     3.52138815,     -0.3193688  /

    data ((SNALL_CS(I,J),I = 1,3), J = 31,45)/&
         ! 31=SILVER MAPLE          USE SN SILVER MAPLE (21)
         &80.51179925,     26.98331005,     -2.02202808,&
         ! 32=BLACK CHERRY          USE SN BLACK CHERRY (62)
         &364.0247807,     3.55987361,     -0.27263121 ,&
         ! 33=AMERICAN ELM          USE SN AMERICAN ELM (86)
         &418.5941897,     3.17038578,     -0.18964025 ,&
         ! 34=SUGARBERRY            USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 35=HACKBERRY             USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 36=WINGED ELM            USE SN WINGED ELM (85)
         &1001.672885,     4.57310438,     -0.18898217 ,&
         ! 37=ELM (SP.)             USE SN ELM (84)
         &1005.80672,      4.6473994,      -0.20336143 ,&
         ! 38=SIBERIAN ELM          USE SN ELM (84)
         &1005.80672,      4.6473994,      -0.20336143 ,&
         ! 39=SLIPPERY (RED) ELM    USE SN SLIPPERY ELM (87)
         &1337.547184,     4.48953501,     -0.14749529 ,&
         ! 40=ROCK ELM              USE SN ELM (84)
         &1005.80672,      4.6473994,      -0.20336143 ,&
         ! 41=YELLOW-POPLAR         USE SN YELLOW-POPLAR (45)
         &625.7696614,     3.87320571,     -0.23349496 ,&
         ! 42=AMERICAN BASSWOOD     USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 43=SUGAR MAPLE           USE SN SUGAR MAPLE (22)
         &209.8555358,     2.95281334,     -0.36787496 ,&
         ! 44=ASH (SP.)             USE SN ASH (34)
         &251.4042514,     3.26919806,     -0.35905996 ,&
         ! 45=WHITE ASH             USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 /

    data ((SNALL_CS(I,J),I = 1,3), J = 46,60)/&
         ! 46=GREEN ASH             USE SN GREEN ASH (37)
         &404.9692122,     3.39019741,     -0.255096   ,&
         ! 47=WHITE OAK             USE SN WHITE OAK (63)
         &170.1330787,     3.27815866,     -0.48744214 ,&
         ! 48=NORTHERN RED OAK      USE SN NORTHERN RED OAK (75)
         &700.0636452,     4.10607389,     -0.21392785 ,&
         ! 49=SOUTHERN RED OAK      USE SN SOUTHERN RED OAK (65)
         &150.4300023,     3.13270999,     -0.49925872 ,&
         ! 50=BLACK OAK             USE SN BLACK OAK (78)
         &224.716279,      3.11648501,     -0.35982064 ,&
         ! 51=SCARLET OAK           USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 52=BLACKJACK OAK         USE SN BLACKJACK OAK (70)
         &157.4828626,     3.38919504,     -0.39151499 ,&
         ! 53=CHINKAPIN OAK         USE SN CHINKAPIN OAK (72)
         &72.7907469,      3.67065539,     -1.09878979 ,&
         ! 54=SWAMP WHITE OAK       USE SN CHERRYBARK OAK (66)
         &182.6306309,     3.12897883,     -0.46391125 ,&
         ! 55=BUR OAK               USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 56=SWAMP CHESTNUT OAK    USE SN SWAMP CHESTNUT OAK (71)
         &281.3413276,     3.51695826,     -0.3336282  ,&
         ! 57=POST OAK              USE SN POST OAK (77)
         &765.2907525,     4.22375114,     -0.18974706 ,&
         ! 58=DELTA POST OAK        USE SN POST OAK (77)
         &765.2907525,     4.22375114,     -0.18974706 ,&
         ! 59=CHESTNUT OAK          USE SN CHESTNUT OAK (74)
         &94.54465221,     3.42034111,     -0.818759   ,&
         ! 60=PIN OAK               USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 /

    data ((SNALL_CS(I,J),I = 1,3), J = 61,75)/&
         ! 61=CHERRYBARK OAK        USE SN CHERRYBARK OAK (66)
         &182.6306309,     3.12897883,     -0.46391125 ,&
         ! 62=SHINGLE OAK           USE SN CHESTNUT OAK (74)
         &94.54465221,     3.42034111,     -0.818759   ,&
         ! 63=OVERCUP OAK           USE SN OVERCUP OAK (69)
         &184.0856396,     3.49535241,     -0.46211544 ,&
         ! 64=WATER OAK             USE SN WATER OAK (73)
         &470.0617193,     3.78892643,     -0.25123824 ,&
         ! 65=NUTTALL OAK           USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 66=WILLOW OAK            USE SN COTTONWOOD (60)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 67=SHUMARD OAK           USE SN SHUMARD OAK (76)
         &215.0009406,     3.14204012,     -0.39067352 ,&
         ! 68=OTHER UPLAND HDWDS    USE SN WHITE OAK (63)
         &170.1330787,     3.27815866,     -0.48744214 ,&
         ! 69=SASSAFRAS             USE SN SASSAFRAS (82)
         &755.1038099,     4.39496421,     -0.21778831 ,&
         ! 70=OHIO BUCKEYE          USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 71=CATALPA               USE SN CATALPA (28)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 72=COMMON PERSIMMON      USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 73=HONEYLOCUST           USE SN HONEYLOCUST (38)
         &778.9356784,     4.20756452,     -0.18734197 ,&
         ! 74=BALSAM POPLAR         USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 75=BIGTOOTH ASPEN        USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 /

    data ((SNALL_CS(I,J),I = 1,3), J = 76,90)/&
         ! 76=QUAKING ASPEN         USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 77=BLACK LOCUST          USE SN BLACK LOCUST (80)
         &880.2844971,     4.59642097,     -0.21824277 ,&
         ! 78=OTHER LOWLAND SPECIES USE SN RED MAPLE (20)
         &268.5564351,     3.11432843,     -0.29411156 ,&
         ! 79=SYCAMORE              USE SN SYCAMORE (59)
         &644.3567687,     3.92045786,     -0.21444786 ,&
         ! 80=BALDCYPRESS           USE SN BALDCYPRESS (15)
         &119.5749091,     4.13535453,     -0.79625456 ,&
         ! 81=RIVER BIRCH           USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 82=SWEETGUM              USE SN SWEETGUM (44)
         &290.90548,       3.6239536,      -0.3720123  ,&
         ! 83=WILLOW (SP.)          USE SN WILLOW (81)
         &408.2772475,     3.81808285,     -0.27210505 ,&
         ! 84=BLACK WILLOW          USE SN WILLOW (81)
         &408.2772475,     3.81808285,     -0.27210505 ,&
         ! 85=NON-COMM HARDWOODS    USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 86=AMERICAN HORNBEAM     USE SN EASTERN HOPHORNBEAM (56)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 87=EASTERN REDBUD        USE SN EASTERN REDBUD (30)
         &103.1767713,     2.21695491,     -0.3596216  ,&
         ! 88=FLOWERING DOGWOOD     USE SN FLOWERING DOGWOOD (31)
         &863.0501053,     4.38560239,     -0.14812185 ,&
         ! 89=HAWTHORN (SP.)        USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 90=KENTUCKY COFFEETREE   USE SN AMERICAN BEECH (33)
         &526.1392688,     3.89232121,     -0.22587084 /

    data ((SNALL_CS(I,J),I = 1,3), J = 91,96)/&
         ! 91=OSAGE-ORANGE          USE SN MISC HARDWOODS (89)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 92=CUCUMBER TREE         USE SN CUCUMBERTREE (47)
         &660.1996521,     3.92077102,     -0.21124354 ,&
         ! 93=SWEETBAY              USE SN SWEETBAY (49)
         &184.1931837,     2.84569124,     -0.36952511 ,&
         ! 94=MULBERRY (SP.)        USE SN MULBERRY (SP.) (52)
         &750.1823388,     4.14262749,     -0.15940723 ,&
         ! 95=EASTERN HOPHORNBEAM   USE SN EASTERN HOPHORNBEAM (56)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 96=SOURWOOD              USE SN SOURWOOD (57)
         &690.4917743,     4.15983216,     -0.18613455 /

    !  TRANSITION VALUES (INCHES) IN EXTRAPOLATION TO SHORTER HEIGHTS.
    !  THESE CORRESPOND TO THE BUDWIDTH PHYSICAL ATTRIBUTE.  IF THESE
    !  ARE MODIFIED, ALSO MODIFY THE DIAM ARRAY IN THE REGCON ENTRY
    !  IN **REGENT.

    data (SNDBAL_CS(I), I = 1,96)/&
         &0.5, 0.3, 0.5, 0.5, 0.5, 0.3, 0.4, 0.4, 0.3, 0.2,&
         &0.2, 0.2, 0.2, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3,&
         &0.3, 0.3, 0.3, 0.1, 0.2, 0.2, 0.2, 0.1, 0.2, 0.3,&
         &0.2, 0.1, 0.1, 0.3, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1,&
         &0.2, 0.1, 0.2, 0.2, 0.2, 0.2, 0.2, 0.2, 0.1, 0.2,&
         &0.2, 0.2, 0.1, 0.1, 0.2, 0.2, 0.1, 0.1, 0.2, 0.2,&
         &0.1, 0.2, 0.2, 0.1, 0.2, 0.1, 0.1, 0.2, 0.1, 0.1,&
         &0.3, 0.1, 0.1, 0.2, 0.2, 0.3, 0.1, 0.2, 0.1, 0.2,&
         &0.1, 0.2, 0.1, 0.1, 0.1, 0.2, 0.2, 0.1, 0.1, 0.1,&
         &0.2, 0.2, 0.2, 0.2, 0.2, 0.2/

    !  FLAGS WHETHER TO USE WYKOFF EQUATIONS (0), OR CURTIS-ARNEY
    !  EQUATIONS (1).

    data IWYKCA_CS/&
         &0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0,&
         &1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0,&
         &0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0/

    ! LS coefficients, minimum diameters and equation flags in native species order.
    data ((SNALL_LS(I,J),I = 1,3), J = 1,15)/&
         ! 1=JACK PINE              USE SN EASTERN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 2=SCOTCH PINE            USE SN POND PINE (11)
         &142.7468108,     3.97260802,     -0.5870983  ,&
         ! 3=RED PINE NATURAL       USE SN EASTERN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 4=RED PINE PLANTATION    USE SN EASTERN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 5=EASTERN WHITE PINE     USE SN EASTERN WHITE PINE (12)
         &2108.844224,     5.65948135,     -0.18563136 ,&
         ! 6=WHITE SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 7=NORWAY SPRUCE          USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 8=BALSAM FIR             USE SN FIR (1)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 9=BLACK SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 10=TAMARACK              USE SN FIR (1)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 11=NORTHERN WHITE-CEDAR  USE SN FIR (1)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 12=EASTERN HEMLOCK       USE SN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 13=OTHER SOFTWOODS       USE SN JUNIPER (SP.) (2)
         &212.7932729,     3.47154903,     -0.32585230 ,&
         ! 14=EASTERN REDCEDAR      USE SN VIRGINIA PINE (14)
         &926.1802712,     4.46209203,     -0.20053974 ,&
         ! 15=BLACK ASH             USE SN BLACK ASH (36)
         &178.9307637,     4.92861465,     -0.63777014 /

    data ((SNALL_LS(I,J),I = 1,3), J = 16,30)/&
         ! 16=GREEN ASH             USE SN GREEN ASH (37)
         &404.9692122,     3.39019741,     -0.255096   ,&
         ! 17=EASTERN COTTONWOOD    USE SN COTTONWOOD (60)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 18=SILVER MAPLE          USE SN SILVER MAPLE (21)
         &80.51179925,     26.98331005,     -2.02202808,&
         ! 19=RED MAPLE             USE SN RED MAPLE (20)
         &268.5564351,     3.11432843,     -0.29411156 ,&
         ! 20=BLACK CHERRY          USE SN BLACK CHERRY (62)
         &364.0247807,     3.55987361,     -0.27263121 ,&
         ! 21=AMERICAN ELM          USE SN AMERICAN ELM (86)
         &418.5941897,     3.17038578,     -0.18964025 ,&
         ! 22=SLIPPERY ELM          USE SN SLIPPERY ELM (87)
         &1337.547184,     4.48953501,     -0.14749529 ,&
         ! 23=ROCK ELM              USE SN ELM (SP.) (84)
         &1005.80672,      4.6473994,      -0.20336143 ,&
         ! 24=YELLOW BIRCH          USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 25=AMERICAN BASSWOOD     USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 26=SUGAR MAPLE           USE SN SUGAR MAPLE (22)
         &209.8555358,     2.95281334,     -0.36787496 ,&
         ! 27=BLACK MAPLE           USE SN SUGAR MAPLE (22)
         &209.8555358,     2.95281334,     -0.36787496 ,&
         ! 28=AMERICAN BEECH        USE SN AMERICAN BEECH (33)
         &526.1392688,     3.89232121,     -0.22587084 ,&
         ! 29=WHITE ASH             USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 30=WHITE OAK             USE SN WHITE OAK (63)
         &170.1330787,     3.27815866,     -0.48744214 /

    data ((SNALL_LS(I,J),I = 1,3), J = 31,45)/&
         ! 31=SWAMP WHITE OAK       USE SN CHERRYBARK OAK (66)
         &182.6306309,     3.12897883,     -0.46391125 ,&
         ! 32=BUR OAK               USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 33=CHINKAPIN OAK         USE SN CHINKAPIN OAK (72)
         &72.7907469,      3.67065539,     -1.09878979 ,&
         ! 34=NORTHERN RED OAK      USE SN NORTHERN RED OAK (75)
         &700.0636452,     4.10607389,     -0.21392785 ,&
         ! 35=BLACK OAK             USE SN BLACK OAK (78)
         &224.716279,      3.11648501,     -0.35982064 ,&
         ! 36=NORTHERN PIN OAK      USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 37=BITTERNUT HICKORY     USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 38=PIGNUT HICKORY        USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 39=SHAGBARK HICKORY      USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 40=BIGTOOTH ASPEN        USE SN BIGTOOTH ASPEN (61)
         &66.6488871,     135.4825559,     -2.88622709 ,&
         ! 41=QUAKING ASPEN         USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 42=BALSAM POPLAR         USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 43=PAPER BIRCH           USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 44=COMMERCIAL HDWDS      USE SN SUGAR MAPLE (22)
         &209.8555358,     2.95281334,     -0.36787496 ,&
         ! 45=BUTTERNUT             USE SN BUTTERNUT (42)
         &285.8797853,     3.52138815,     -0.3193688  /

    data ((SNALL_LS(I,J),I = 1,3), J = 46,60)/&
         ! 46=BLACK WALNUT          USE SN BLACK WALNUT (43)
         &93.71042027,     3.6575094,      -0.88246833 ,&
         ! 47=EASTERN HOPHORNBEAM   USE SN EASTERN HOPHORNBEAM (56)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 48=BLACK LOCUST          USE SN BLACK LOCUST (80)
         &880.2844971,     4.59642097,     -0.21824277 ,&
         ! 49=NON-COMM HARDWOODS    USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 50=BOXELDER              USE SN BUTTERNUT (42)
         &285.8797853,     3.52138815,     -0.3193688  ,&
         ! 51=STRIPED MAPLE         USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 52=MOUNTAIN MAPLE        USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 53=AMERICAN HORNBEAM     USE SN EASTERN HOPHORNBEAM (56)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 54=AMERICAN CHESTNUT     USE SN COTTONWOOD (60)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 55=HACKBERRY             USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 56=FLOWERING DOGWOOD     USE SN FLOWERING DOGWOOD (31)
         &863.0501053,     4.38560239,     -0.14812185 ,&
         ! 57=HAWTHRON (SP.)        USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 58=APPLE (SP.)           USE SN APPLE (SP.) (51)
         &574.0200612,     3.86373895,     -0.16318776 ,&
         ! 59=BLACKGUM              USE SN BLACKGUM (54)
         &319.9788466,     3.67313408,     -0.30651323 ,&
         ! 60=SYCAMORE              USE SN SYCAMORE (59)
         &644.3567687,     3.92045786,     -0.21444786 /

    data ((SNALL_LS(I,J),I = 1,3), J = 61,68)/&
         ! 61=PIN CHERRY            USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 62=CHOKECHERRY           USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 63=PLUMS, CHERRIES       USE SN APPLE (SP.) (51)
         &574.0200612,     3.86373895,     -0.16318776 ,&
         ! 64=WILLOW (SP.)          USE SN WILLOW (81)
         &408.2772475,     3.81808285,     -0.27210505 ,&
         ! 65=BLACK WILLOW          USE SN WILLOW (81)
         &408.2772475,     3.81808285,     -0.27210505 ,&
         ! 66=DIAMOND WILLOW        USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 67=SASSAFRAS             USE SN SASSAFRAS (82)
         &755.1038099,     4.39496421,     -0.21778831 ,&
         ! 68=AM. MOUNTAIN ASH      USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 /

    ! ONtario species
    data ((SNALL_LS(I,J),I = 1,3), J = 69,72)/&
         ! 1=JACK PINE              USE SN EASTERN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 5=EASTERN WHITE PINE     USE SN EASTERN WHITE PINE (12)
         &2108.844224,     5.65948135,     -0.18563136 ,&
         ! 6=WHITE SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 9=BLACK SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439 /

    !  TRANSITION VALUES (INCHES) IN EXTRAPOLATION TO SHORTER HEIGHTS.
    !  THESE CORRESPOND TO THE BUDWIDTH PHYSICAL ATTRIBUTE.  IF THESE
    !  ARE MODIFIED, ALSO MODIFY THE DIAM ARRAY IN THE REGCON ENTRY
    !  IN **REGENT.

    data (SNDBAL_LS(I), I = 1,72)/&
         &0.1, 0.5, 0.1, 0.1, 0.4, 0.2, 0.2, 0.1, 0.2, 0.1,&
         &0.1, 0.1, 0.3, 0.5, 0.2, 0.2, 0.1, 0.2, 0.2, 0.1,&
         &0.1, 0.1, 0.1, 0.1, 0.1, 0.2, 0.2, 0.1, 0.2, 0.2,&
         &0.1, 0.2, 0.1, 0.2, 0.2, 0.2, 0.3, 0.3, 0.3, 0.2,&
         &0.3, 0.2, 0.1, 0.2, 0.3, 0.4, 0.2, 0.1, 0.1, 0.3,&
         &0.1, 0.1, 0.2, 0.1, 0.1, 0.1, 0.1, 0.2, 0.2, 0.1,&
         &0.1, 0.1, 0.2, 0.1, 0.1, 0.1, 0.1, 0.1,&
         &0.1, 0.4, 0.2, 0.2 /

    !  FLAGS WHETHER TO USE WYKOFF EQUATIONS (0), OR CURTIS-ARNEY
    !  EQUATIONS (1).

    data IWYKCA_LS/&
         &0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0,&
         &0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 1, 0, 0, 0, 1, 0,&
         &1, 0, 0, 0, 0, 0, 1, 0,&
         &0, 1, 1, 1/

    ! NE coefficients, minimum diameters and equation flags in native species order.
    data ((SNALL_NE(I,J),I = 1,3), J = 1,15)/&
         ! 1=BALSAM FIR             USE SN FIR (SP.) (1)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 2=TAMARACK               USE SN FIR (SP.) (1)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 3=WHITE SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 4=RED SPRUCE             USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 5=NORWAY SPRUCE          USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 6=BLACK SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 7=OTHER SPRUCE           USE SN SPRUCE (3)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 8=RED PINE               USE SN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 9=EASTERN WHITE PINE     USE SN EASTERN WHITE PINE (12)
         &2108.844224,     5.65948135,     -0.18563136 ,&
         ! 10=LOBLOLLY PINE         USE SN LOBLOLLY PINE (13)
         &243.860648,      4.28460566,     -0.47130185 ,&
         ! 11=VIRGINIA PINE         USE SN VIRGINIA PINE (14)
         &926.1802712,     4.46209203,     -0.20053974 ,&
         ! 12=N.WHITE CEDAR         USE SN FIR (SP.) (1)
         &2163.946776,     6.26880851,     -0.2161439  ,&
         ! 13=A.WHITE CEDAR         USE SN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 14=EASTERN REDCEDAR      USE SN VIRGINIA PINE (14)
         &926.1802712,     4.46209203,     -0.20053974 ,&
         ! 15=OTHER CEDAR           USE SN VIRGINA PINE (14)
         &926.1802712,     4.46209203,     -0.20053974 /

    data ((SNALL_NE(I,J),I = 1,3), J = 16,30)/&
         ! 16=EASTERN HEMLOCK       USE SN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 17=OTHER HEMLOCK         USE SN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 18=OTHER PINE            USE SN PITCH PINE (10)
         &208.7773185,     3.72806565,     -0.410875   ,&
         ! 19=JACK PINE             USE SN HEMLOCK (17)
         &266.4562239,     3.99313675,     -0.38600287 ,&
         ! 20=SHORTLEAF PINE        USE SN SHORTLEAF PINE (5)
         &444.0921666,     4.11876312,     -0.30617043 ,&
         ! 21=TABLE MTN PINE        USE SN PITCH PINE (10)
         &208.7773185,     3.72806565,     -0.410875   ,&
         ! 22=PITCH PINE            USE SN PITCH PINE (10)
         &208.7773185,     3.72806565,     -0.410875   ,&
         ! 23=POND PINE             USE SN POND PINE (11)
         &142.7468108,     3.97260802,     -0.5870983  ,&
         ! 24=SCOTCH PINE           USE SN POND PINE (11)
         &142.7468108,     3.97260802,     -0.5870983  ,&
         ! 25=OTHER SOFTWOODS       USE SN JUNIPER (SP.) (2)
         &212.7932729,     3.47154903,     -0.32585230 ,&
         ! 26=RED MAPLE             USE SN RED MAPLE (20)
         &268.5564351,     3.11432843,     -0.29411156 ,&
         ! 27=SUGAR MAPLE           USE SN SUGAR MAPLE (22)
         &209.8555358,     2.95281334,     -0.36787496 ,&
         ! 28=BLACK MAPLE           USE SN SUGAR MAPLE (22)
         &209.8555358,     2.95281334,     -0.36787496 ,&
         ! 29=SILVER MAPLE          USE SN SILVER MAPLE (21)
         &80.51179925,     26.98331005,     -2.02202808,&
         ! 30=YELLOW BIRCH          USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 /

    data ((SNALL_NE(I,J),I = 1,3), J = 31,45)/&
         ! 31=SWEET BIRCH           USE SN SWEET BIRCH (25)
         &68.92234069,     43.33832185,     -2.44448482,&
         ! 32=RIVER BIRCH           USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 33=PAPER BIRCH           USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 34=GRAY BIRCH            USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 35=HICKORY               USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 36=PIGNUT HICKORY        USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 37=SHELLBARK HICKORY     USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 38=SHAGBARK HICKORY      USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 39=MOCKERNUT HICKORY     USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 40=AMERICAN BEECH        USE SN AMERICAN BEECH (33)
         &526.1392688,     3.89232121,     -0.22587084 ,&
         ! 41=ASH                   USE SN ASH (34)
         &251.4042514,     3.26919806,     -0.35905996 ,&
         ! 42=WHITE ASH             USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 43=BLACK ASH             USE SN BLACK ASH (36)
         &178.9307637,     4.92861465,     -0.63777014 ,&
         ! 44=GREEN ASH             USE SN GREEN ASH (37)
         &404.9692122,     3.39019741,     -0.255096   ,&
         ! 45=PUMPKIN ASH           USE SN ASH (34)
         &251.4042514,     3.26919806,     -0.35905996 /

    data ((SNALL_NE(I,J),I = 1,3), J = 46,60)/&
         ! 46=YELLOW-POPLAR         USE SN YELLOW-POPLAR (45)
         &625.7696614,     3.87320571,     -0.23349496 ,&
         ! 47=SWEETGUM              USE SN SWEETGUM (44)
         &290.90548,       3.6239536,      -0.3720123  ,&
         ! 48=CUCUMBERTREE          USE SN CUCUMBERTREE (47)
         &660.1996521,     3.92077102,     -0.21124354 ,&
         ! 49=QUAKING ASPEN         USE SN HICKORY (SP.) (27)
         &337.6684758,     3.62726466,     -0.32083172 ,&
         ! 50=BALSAM POPLAR         USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 51=EASTERN COTTONWOOD   USE SN COTTONWOOD (60)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 52=BIGTOOTH ASPEN        USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 53=SWAMP COTTONWOOD      USE SN WHITE ASH (35)
         &91.35276617,     6.99605268,     -1.22937669 ,&
         ! 54=BLACK CHERRY          USE SN BLACK CHERRY (62)
         &364.0247807,     3.55987361,     -0.27263121 ,&
         ! 55=WHITE OAK             USE SN WHITE OAK (63)
         &170.1330787,     3.27815866,     -0.48744214 ,&
         ! 56=BUR OAK               USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 57=CHINKAPIN OAK         USE SN CHINKAPIN OAK (72)
         &72.7907469,      3.67065539,     -1.09878979 ,&
         ! 58=POST OAK              USE SN POST OAK (77)
         &765.2907525,     4.22375114,     -0.18974706 ,&
         ! 59=OTHER OAKS            USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 60=SCARLET OAK           USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 /

    data ((SNALL_NE(I,J),I = 1,3), J = 61,75)/&
         ! 61=SHINGLE OAK           USE SN CHESTNUT OAK (74)
         &94.54465221,     3.42034111,     -0.818759   ,&
         ! 62=WATER OAK             USE SN WATER OAK (73)
         &470.0617193,     3.78892643,     -0.25123824 ,&
         ! 63=PIN OAK               USE SN SCARLET OAK (64)
         &196.0564703,     3.0067167,      -0.38499624 ,&
         ! 64=CHESTNUT OAK          USE SN CHESTNUT OAK (74)
         &94.54465221,     3.42034111,     -0.818759   ,&
         ! 65=SWAMP WHITE OAK       USE SN CHERRYBARK/SWAMP OAK (66)
         &182.6306309,     3.12897883,     -0.46391125 ,&
         ! 66=SWAMP CHESTNUT OAK    USE SN SWAMP CHESTNUT OAK (71)
         &281.3413276,     3.51695826,     -0.3336282  ,&
         ! 67=NORTHERN RED OAK      USE SN NORTHERN RED OAK (75)
         &700.0636452,     4.10607389,     -0.21392785 ,&
         ! 68=SOUTHERN RED OAK      USE SN SOUTHERN RED OAK (65)
         &150.4300023,     3.13270999,     -0.49925872 ,&
         ! 69=BLACK OAK             USE SN BLACK OAK (78)
         &224.716279,      3.11648501,     -0.35982064 ,&
         ! 70=CHERRYBARK OAK        USE SN CHERRYBARK/SWAMP OAK (66)
         &182.6306309,     3.12897883,     -0.46391125 ,&
         ! 71=OTHER HARDWOODS       USE SN MISC HARDWOODS (89)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 72=BUCKEYE               USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 73=YELLOW BUCKEYE        USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 74=WATER BIRCH           USE SN BIRCH (SP.) (24)
         &170.5253403,     2.68833651,     -0.40080716 ,&
         ! 75=HACKBERRY             USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 /

    data ((SNALL_NE(I,J),I = 1,3), J = 76,90)/&
         ! 76=PERSIMMON             USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 77=AMERICAN HOLLY        USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 78=BUTTERNUT             USE SN BUTTERNUT (42)
         &285.8797853,     3.52138815,     -0.3193688  ,&
         ! 79=BLACK WALNUT          USE SN BLACK WALNUT (43)
         &93.71042027,     3.6575094,      -0.88246833 ,&
         ! 80=OSAGE-ORANGE          USE SN MISC HARDWOODS (89)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 81=MAGNOLIA              USE SN MAGNOLIA (SP.) (46)
         &585.6609078,     3.41972033,     -0.17661706 ,&
         ! 82=SWEETBAY              USE SN SWEETBAY (49)
         &184.1931837,     2.84569124,     -0.36952511 ,&
         ! 83=APPLE                 USE SN APPLE (SP.) (51)
         &574.0200612,     3.86373895,     -0.16318776 ,&
         ! 84=WATER TUPELO          USE SN WATER TUPELO (53)
         &163.9728054,     2.76819717,     -0.44098009 ,&
         ! 85=BLACKGUM              USE SN BLACKGUM (54)
         &319.9788466,     3.67313408,     -0.30651323 ,&
         ! 86=SOURWOOD              USE SN SOURWOOD(57)
         &690.4917743,     4.15983216,     -0.18613455 ,&
         ! 87=PAULOWNIA             USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 88=SYCAMORE              USE SN SYCAMORE (59)
         &644.3567687,     3.92045786,     -0.21444786 ,&
         ! 89=WILLOW OAK            USE SN COTTONWOOD (60)
         &190.9797059,     3.69278884,     -0.52730469 ,&
         ! 90=BLACK LOCUST          USE SN BLACK LOCUST (80)
         &880.2844971,     4.59642097,     -0.21824277 /

    data ((SNALL_NE(I,J),I = 1,3), J = 91,105)/&
         ! 91=BLACK WILLOW          USE SN WILLOW (81)
         &408.2772475,     3.81808285,     -0.27210505 ,&
         ! 92=SASSAFRAS             USE SN SASSAFRAS (82)
         &755.1038099,     4.39496421,     -0.21778831 ,&
         ! 93=AMERICAN BASSWOOD     USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 94=WHITE BASSWOOD        USE SN BASSWOOD (83)
         &293.5715132,     3.52261899,     -0.35122247 ,&
         ! 95=OTHER ELM             USE SN ELM (84)
         &1005.80672,      4.6473994,      -0.20336143 ,&
         ! 96=AMERICAN ELM          USE SN AMERICAN ELM (86)
         &418.5941897,     3.17038578,     -0.18964025 ,&
         ! 97=SLIPPERY ELM          USE SN SLIPPERY ELM (87)
         &1337.547184,     4.48953501,     -0.14749529 ,&
         ! 98=NON-COMM HARDWOODS    USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 99=BOXELDER              USE SN BUTTERNUT (42)
         &285.8797853,     3.52138815,     -0.3193688  ,&
         ! 100=STRIPED MAPLE        USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 101=AILANTHUS            USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 102=SERVICEBERRY         USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 ,&
         ! 103=A.HORNBEAM           USE SN EASTERN HOPHORNBEAM (56)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 104=FLOWERING DOGWOOD    USE SN FLOWERING DOGWOOD (31)
         &863.0501053,     4.38560239,     -0.14812185 ,&
         ! 105=HAWTHORN             USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 /

    data ((SNALL_NE(I,J),I = 1,3), J = 106,108)/&
         ! 106=EASTERN HOPHORNBEAM  USE SN EASTERN HOPHORNBEAM (56)
         &109.7324294,     2.25025802,     -0.41297463 ,&
         ! 107=CHERRY, PLUM         USE SN APPLE (SP.) (51)
         &574.0200612,     3.86373895,     -0.16318776 ,&
         ! 108=PIN CHERRY           USE SN HACKBERRY (SP.) (29)
         &484.7529797,     3.93933286,     -0.25998833 /

    !  TRANSITION VALUES (INCHES) IN EXTRAPOLATION TO SHORTER HEIGHTS.
    !  THESE CORRESPOND TO THE BUDWIDTH PHYSICAL ATTRIBUTE.  IF THESE
    !  ARE MODIFIED, ALSO MODIFY THE DIAM ARRAY IN THE REGCON ENTRY
    !  IN **REGENT.

    data (SNDBAL_NE(I), I = 1,108)/&
         &0.1, 0.1, 0.2, 0.2, 0.2, 0.2, 0.2, 0.1, 0.4, 0.5,&
         &0.5, 0.1, 0.1, 0.5, 0.5, 0.1, 0.1, 0.5, 0.1, 0.4,&
         &0.5, 0.5, 0.5, 0.5, 0.3, 0.2, 0.2, 0.2, 0.2, 0.1,&
         &0.1, 0.1, 0.1, 0.1, 0.3, 0.3, 0.3, 0.3, 0.3, 0.1,&
         &0.2, 0.2, 0.2, 0.2, 0.2, 0.2, 0.2, 0.2, 0.3, 0.2,&
         &0.1, 0.2, 0.2, 0.1, 0.2, 0.2, 0.1, 0.1, 0.2, 0.2,&
         &0.2, 0.1, 0.2, 0.2, 0.1, 0.2, 0.2, 0.1, 0.2, 0.1,&
         &0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.3, 0.4, 0.1,&
         &0.2, 0.2, 0.2, 0.2, 0.2, 0.2, 0.1, 0.1, 0.1, 0.1,&
         &0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.3, 0.1,&
         &0.1, 0.1, 0.2, 0.1, 0.1, 0.2, 0.2, 0.1/

    !  FLAGS WHETHER TO USE WYKOFF EQUATIONS (0), OR CURTIS-ARNEY
    !  EQUATIONS (1).

    data IWYKCA_NE/&
         &1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0,&
         &0, 1, 0, 0, 0, 0, 0, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 1, 0, 0, 0, 0, 0/

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'HTDBH',5,ICYC)
    if (DEBUG)write(JOSTND,2) ICYC
    2 format(' ENTERING SUBROUTINE HTDBH CYCLE =',I4)

    ! Select the native species row once for either direction of the curve.
    select case (VARACD)
    case ('CS')
       COEFF = SNALL_CS(:,ISPC)
       DB = SNDBAL_CS(ISPC)
       IWYKCA = IWYKCA_CS(ISPC)
    case ('LS','ON')
       COEFF = SNALL_LS(:,ISPC)
       DB = SNDBAL_LS(ISPC)
       IWYKCA = IWYKCA_LS(ISPC)
    case default ! NE
       COEFF = SNALL_NE(:,ISPC)
       DB = SNDBAL_NE(ISPC)
       IWYKCA = IWYKCA_NE(ISPC)
    end select
    P2 = COEFF(1)
    P3 = COEFF(2)
    P4 = COEFF(3)

    if (MODE .eq.0) H = 0.
    if (MODE .eq.1) D = 0.

    !  PROCESS ACCORDING TO MODE AND WHETHER THE SPECIES IS USING
    !  A WYKOFF EQUATION OR CURTIS-ARNEY EQUATION.

    if (MODE .eq.0) then
       if (IWYKCA .eq.0) then
          H = EXP(HT1(ISPC) + HT2(ISPC)/(D+1.0))+4.5
       else
          if (D .ge.3.) then
             H = 4.5+P2*EXP(-1.*P3*D**P4)
          else
             H = ((4.5+P2*EXP(-1.*P3*(3.**P4))-4.51)*(D-DB)/(3.-DB))+4.51
          end if
       end if
    else
       if (IWYKCA .eq.0) then
          D = (HT2(ISPC)/(ALOG(H-4.5)-HT1(ISPC)))-1.0
       else
          HAT3 = 4.5 + P2 * EXP(-1.*P3*3.0**P4)
          if (H .ge. HAT3) then
             if (DEBUG) write(JOSTND,*)' H= ',H,' HAT3= ',HAT3,' P2= ',P2
             D = EXP(ALOG((ALOG(H-4.5)-ALOG(P2))/(-1.*P3)) * 1./P4)
          else
             D = (((H-4.51)*(3.-DB))/(4.5+P2*EXP(-1.*P3*(3.**P4))-4.51))+DB
          end if
       end if
    end if

    if (MODE.ne.0.and. D.lt.DB)D = DB

    if (DEBUG) then
       write(JOSTND,*) ' IN HTDBH MODE,ISPC,IWYKCA,H,D= ',&
            &MODE,ISPC,IWYKCA,H,D
       write(JOSTND,*) ' IN HTDBH  P2, P3, P4, DB= ', P2, P3, P4, DB
       write(JOSTND,*) ' IN HTDBH  HT1,HT2 = ',HT1(ISPC),HT2(ISPC)
    end if
    return
  end subroutine HTDBH_EAST

end module HTDBH_EAST_FAMILY_MOD
