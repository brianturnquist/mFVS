!=======================================!
!   Crown weights of each tree record   !
!=======================================!
! Each variant maps its species to the crown equations of FMCROWW
! (western) and FMCROWE (eastern) and names the species that use the
! eastern equations; SN uses them for all species and so needs no
! height percentiles. CR maps species 13 to Black Hills ponderosa pine
! in forests 203 and 207 by assigning into its saved map (bug 98), PN
! gives WC western juniper no crown equation, and SO reports each
! record's total crown weight when debugging.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   FMCROW_AK  fire/ak/fmcrow.f         AK
!   FMCROW_BC  canada/fire/bc/fmcrow.f  BC
!   FMCROW_BM  fire/bm/fmcrow.f         BM
!   FMCROW_CA  fire/ca/fmcrow.f         CA, OC
!   FMCROW_CI  fire/ci/fmcrow.f         CI
!   FMCROW_CR  fire/cr/fmcrow.f         CR
!   FMCROW_EC  fire/ec/fmcrow.f         EC
!   FMCROW_EM  fire/em/fmcrow.f         EM
!   FMCROW_IE  fire/ie/fmcrow.f         IE
!   FMCROW_OP  fire/op/fmcrow.f         OP
!   FMCROW_PN  fire/pn/fmcrow.f         PN, WC
!   FMCROW_SN  fire/sn/fmcrow.f         SN
!   FMCROW_SO  fire/so/fmcrow.f         SO
!   FMCROW_TT  fire/tt/fmcrow.f         TT
!   FMCROW_UT  fire/ut/fmcrow.f         UT
!   FMCROW_WS  fire/ws/fmcrow.f         WS
module FMCROW_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_AK, MAXSP_BC, MAXSP_BM, MAXSP_CA, MAXSP_CI, MAXSP_CR, &
       &MAXSP_EC, MAXSP_EM, MAXSP_IE, MAXSP_OP, MAXSP_PN, MAXSP_SN, &
       &MAXSP_SO, MAXSP_TT, MAXSP_UT, MAXSP_WS
  implicit none
  private
  public :: FMCROW_FAMILY

  ! Each species map is a saved table: CR changes its own (bug 98).

  ! AK (formerly FMCROW_AK).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !                                  MAPPPED TO
  !     I   SPECIES                  WEST   EAST
  !     1   pacific silver fir         4
  !     2   subalpine fir              1
  !     3   alaska-cedar               8
  !     4   tamarack                         10
  !     5   white spruce                      6
  !     6   Lutz's spruce                     6
  !     7   black spruce                      9
  !     8   sitka spruce              18
  !     9   lodgepole pine            11
  !    10   western redcedar           7
  !    11   western hemlock            6
  !    12   mountain hemlock          24
  !    13   other softwoods                   6
  !    14   alder species             23
  !    15   red alder                 23
  !    16   paper birch                      43
  !    17   Alaska birch                     43
  !    18   balsam poplar                    42
  !    19   quaking aspen                    41
  !    20   black cottonwood                 17
  !    21   willow species                   64
  !    22   Scouler's willow                 64
  !    23   other hardwoods                  17
  integer :: FMCROW_ISPMAP_AK(MAXSP_AK)
  data FMCROW_ISPMAP_AK(1:MAXSP_AK) / 4,  1, 8, 10,  6,  6,  9, 18, 11,  7,&
       &6, 24, 6, 23, 23, 43, 43, 42, 41, 17,&
       &64, 64, 17 /
  integer, parameter :: FMCROW_EAST_AK(13) = [4, 5, 6, 7, 13, 16, 17, 18, 19, 20, 21, 22, 23]

  ! BC (formerly FMCROW_BC).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WESTERN WHITE PINE       -                15
  !     2 = WESTERN LARCH            -                 8
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = GRAND FIR                -                 4
  !     5 = WESTERN HEMLOCK          -                 6
  !     6 = WESTERN REDCEDAR         -                 7
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = BIRCH (PB)               aspen            43
  !    12 = ASPEN (AS)                                41
  !    13 = COTTONWOOD (CW)          cottonwood sp    17
  !    14 = OTHER CONIFER (OC)       FD                3
  !    15 = OTHER HARDWOOD (OH)      EP               41
  integer :: FMCROW_ISPMAP_BC(MAXSP_BC)
  data FMCROW_ISPMAP_BC(1:MAXSP_BC) /15, 8, 3, 4, 6, 7,11,18, 1,13,&
       &43,41,17, 3,41/
  integer, parameter :: FMCROW_EAST_BC(4) = [11, 12, 13, 15]

  ! BM (formerly FMCROW_BM).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WESTERN WHITE PINE       -                15
  !     2 = WESTERN LARCH            -                 8
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = GRAND FIR                -                 4
  !     5 = MOUNTAIN HEMLOCK         -                24
  !     6 = WESTERN JUNIPER          R Mtn juniper    16
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = WHITEBARK PINE           -                14
  !    12 = LIMBER PINE              lodgepole pine   11
  !    13 = PACIFIC YEW              western redcedar  7
  !    14 = ALASKA CEDAR             western larch     8
  !    15 = QUAKING ASPEN            -                       41
  !    16 = BLACK COTTONWOOD         eastern cottonwood      17
  !    17 = OTHER SOFTWOODS          Ponderosa pine   13
  !    18 = OTHER HARDWOODS          quaking aspen           41
  integer :: FMCROW_ISPMAP_BM(MAXSP_BM)
  data FMCROW_ISPMAP_BM(1:MAXSP_BM) / 15,  8,  3,  4, 24, 16, 11, 18,  1, 13,&
       &14, 11,  7,  8, 41, 17, 13, 41/
  integer, parameter :: FMCROW_EAST_BM(3) = [15, 16, 18]

  ! CA (formerly FMCROW_CA).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = PORT ORFORD CEDAR        western redcedar  7
  !     2 = INCENSE CEDAR            -                20
  !     3 = WESTERN REDCEDAR         -                 7
  !     4 = WHITE FIR                grand fir         4
  !     5 = CALIFORNIA RED FIR       grand fir         4
  !     6 = SHASTA RED FIR           grand fir         4
  !     7 = DOUGLAS-FIR              -                 3
  !     8 = WESTERN HEMLOCK          -                 6
  !     9 = MOUNTAIN HEMLOCK         -                24
  !    10 = WHITEBARK PINE           -                14
  !    11 = KNOBCONE PINE            lodgepole pine   11
  !    12 = LODGEPOLE PINE           -                11
  !    13 = COULTER PINE             lodgepole pine   11
  !    14 = LIMBER PINE              lodgepole pine   11
  !    15 = JEFFREY PINE             w white pine     15
  !    16 = SUGAR PINE               w white pine     15
  !    17 = WESTERN WHITE PINE       -                15
  !    18 = PONDEROSA PINE           -                13
  !    19 = MONTEREY PINE            ponderosa pine   13
  !    20 = GRAY PINE                lodgepole pine   11
  !    21 = WESTERN JUNIPER          R.M. juniper     16
  !    22 = BREWER SPRUCE            Engelmann spruce 18
  !    23 = GIANT SEQUOIA            -                19
  !    24 = PACIFIC YEW              western redcedar  7
  !    25 = OTHER SOFTWOODS          ponderosa pine   13
  !    26 = COAST LIVE OAK           tanoak           17
  !    27 = CANYON LIVE OAK          tanoak           17
  !    28 = BLUE OAK                 Cal black oak    21
  !    29 = ENGELMANN OAK            tanoak           17
  !    30 = OREGON WHITE OAK         Cal black oak    21
  !    31 = CALIFORNIA BLACK OAK     -                21
  !    32 = VALLEY WHITE OAK         Cal black oak    21
  !    33 = INTERIOR LIVE OAK        tanoak           17
  !    34 = BIGLEAF MAPLE            -                 5
  !    35 = CALIFORNIA BUCKEYE       comm. hardwoods          44
  !    36 = RED ALDER                -                23
  !    37 = PACIFIC MADRONE          -                10
  !    38 = GOLDEN CHINKAPIN         tanoak           17
  !    39 = PACIFIC DOGWOOD          flowering dogwood        56
  !    40 = OREGON ASH               white ash                29
  !    41 = WALNUT                   black walnut             46
  !    42 = TANOAK                   -                17
  !    43 = CALIFORNIA SYCAMORE      sycamore                 60
  !    44 = QUAKING ASPEN            -                        41
  !    45 = BLACK COTTONWOOD         eastern cottonwood       17
  !    46 = WILLOW                   willow sp                64
  !    47 = CALIFORNIA NUTMEG        tanoak           17
  !    48 = CALIFORNIA LAUREL        tanoak           17
  !    49 = OTHER HARDWOODS          Cal black oak    21
  !    50 = COAST REDWOOD            -                19
  integer :: FMCROW_ISPMAP_CA(MAXSP_CA)
  data FMCROW_ISPMAP_CA(1:MAXSP_CA) / 7,20, 7, 4, 4, 4, 3, 6,24,14,&
       &11,11,11,11,15,15,15,13,13,11,&
       &16,18,19, 7,11,17,17,21,17,21,&
       &21,21,17, 5,44,23,10,17,56,29,&
       &46,17,60,41,17,64,17,17,21,19/
  integer, parameter :: FMCROW_EAST_CA(8) = [35, 39, 40, 41, 43, 44, 45, 46]

  ! CI (formerly FMCROW_CI).
  !     SPECIES LIST FOR CENTRAL IDAHO VARIANT.
  !     1 = WESTERN WHITE PINE (WP)          PINUS MONTICOLA
  !     2 = WESTERN LARCH (WL)               LARIX OCCIDENTALIS
  !     3 = DOUGLAS-FIR (DF)                 PSEUDOTSUGA MENZIESII
  !     4 = GRAND FIR (GF)                   ABIES GRANDIS
  !     5 = WESTERN HEMLOCK (WH)             TSUGA HETEROPHYLLA
  !     6 = WESTERN REDCEDAR (RC)            THUJA PLICATA
  !     7 = LODGEPOLE PINE (LP)              PINUS CONTORTA
  !     8 = ENGLEMANN SPRUCE (ES)            PICEA ENGELMANNII
  !     9 = SUBALPINE FIR (AF)               ABIES LASIOCARPA
  !    10 = PONDEROSA PINE (PP)              PINUS PONDEROSA
  !    11 = WHITEBARK PINE (WB)              PINUS ALBICAULIS
  !    12 = PACIFIC YEW (PY)                 TAXUS BREVIFOLIA
  !    13 = QUAKING ASPEN (AS)               POPULUS TREMULOIDES
  !    14 = WESTERN JUNIPER (WJ)             JUNIPERUS OCCIDENTALIS
  !    15 = CURLLEAF MOUNTAIN-MAHOGANY (MC)  CERCOCARPUS LEDIFOLIUS
  !    16 = LIMBER PINE (LM)                 PINUS FLEXILIS
  !    17 = BLACK COTTONWOOD (CW)            POPULUS BALSAMIFERA VAR. TRICHOCARPA
  !    18 = OTHER SOFTWOODS (OS)
  !    19 = OTHER HARDWOODS (OH)
  !  SURROGATE EQUATION ASSIGNMENT:
  !  FROM THE IE VARIANT:
  !      USE 17(PY) FOR 12(PY)             (IE17 IS REALLY TT2=LM)
  !      USE 18(AS) FOR 13(AS)             (IE18 IS REALLY UT6=AS)
  !      USE 13(LM) FOR 11(WB) AND 16(LM)  (IE13 IS REALLY TT2=LM)
  !      USE 19(CO) FOR 17(CW) AND 19(OH)  (IE19 IS REALLY CR38=OH)
  !  FROM THE UT VARIANT:
  !      USE 12(WJ) FOR 14(WJ)
  !      USE 20(MC) FOR 15(MC)             (UT20 = SO30=MC, WHICH IS
  !                                                  REALLY WC39=OT)
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WESTERN WHITE PINE       -                15
  !     2 = WESTERN LARCH            -                 8
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = GRAND FIR                -                 4
  !     5 = WESTERN HEMLOCK          -                 6
  !     6 = WESTERN REDCEDAR         -                 7
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = WHITEBARK PINE           -                14
  !    12 = PACIFIC YEW              western redcedar  7
  !    13 = QUAKING ASPEN            -                        41
  !    14 = WESTERN JUNIPER          R Mtn juniper    16
  !    15 = CURLLEAF MTN MAHOGANY    quaking aspen            41
  !    16 = LIMBER PINE              lodgepole pine   11
  !    17 = BLACK COTTONWOOD         eastern cottonwood       17
  !    18 = OTHER SOFTWOODS          mountain hemlock 24
  !    19 = OTHER HARDWOODS          eastern cottonwood       17
  integer :: FMCROW_ISPMAP_CI(MAXSP_CI)
  data FMCROW_ISPMAP_CI(1:MAXSP_CI) /&
       &15,  8,  3,  4,  6,  7, 11, 18,  1, 13,&
       &14,  7, 41, 16, 41, 11, 17, 24, 17/
  integer, parameter :: FMCROW_EAST_CI(4) = [13, 15, 17, 19]

  ! CR (formerly FMCROW_CR).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = SUBALPINE FIR            -                 1
  !     2 = CORKBARK FIR             subalpine         1
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = GRAND FIR                -                 4
  !     5 = WHITE FIR                grand fir         4
  !     6 = MOUNTAIN HEMLOCK         -                24
  !     7 = WESTERN REDCEDAR         -                 7
  !     8 = WESTERN LARCH            -                 8
  !     9 = BRISTLECONE PINE         -                 9
  !    10 = LIMBER PINE              lodgepole pine   11
  !    11 = LODGEPOLE PINE           -                11
  !    12 = PINYON PINE              -                12
  !    13 = PONDEROSA PINE           -                13/25
  !    14 = WHITEBARK PINE           -                14
  !    15 = SOUTHWESTERN WHITE PINE  w white pine     15
  !    16 = UTAH JUNIPER             -                16
  !    17 = BLUE SPRUCE              Engelmann spruce 18
  !    18 = ENGELMANN SPRUCE         -                18
  !    19 = WHITE SPRUCE             Engelmann spruce 18
  !    20 = QUAKING ASPEN            -                       41
  !    21 = NARROWLEAF COTTONWOOD    eastern cottonwood      17
  !    22 = PLAINS COTTONWOOD        eastern cottonwood      17
  !    23 = GAMBEL OAK               Gambel oak       22
  !    24 = ARIZONA WHITE OAK        Gambel oak       22
  !    25 = EMORY OAK                Gambel oak       22
  !    26 = BUR OAK                  Gambel oak       22
  !    27 = SILVERLEAF OAK           Gambel oak       22
  !    28 = PAPER BIRCH              -                       43
  !    29 = ALLIGATOR JUNIPER        Utah juniper     16
  !    30 = ROCKY MOUNTAIN JUNIPER   Utah juniper     16
  !    31 = ONESEED JUNIPER          Utah juniper     16
  !    32 = EASTERN REDCEDAR         Utah juniper     16
  !    33 = SINGLELEAF PINYON        pinyon pine      12
  !    34 = BORDER PINYON            pinyon pine      12
  !    35 = ARIZONA PINYON           pinyon pine      12
  !    36 = CHIHUAHUA PINE           ponderosa pine   13
  !    37 = OTHER SOFTWOODS          lodgepole pine   11
  !    38 = OTHER HARDWOODS          eastern cottonwood      17
  integer :: FMCROW_ISPMAP_CR(MAXSP_CR)
  data FMCROW_ISPMAP_CR(1:MAXSP_CR) /  1,  1,  3,  4,  4, 24,  7,  8,  9, 11,&
       &11, 12, 13, 14, 15, 16, 18, 18, 18, 41,&
       &17, 17, 22, 22, 22, 22, 22, 43, 16, 16,&
       &16, 16, 12, 12, 12, 13, 11, 17/
  integer, parameter :: FMCROW_EAST_CR(5) = [20, 21, 22, 28, 38]

  ! EC (formerly FMCROW_EC).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WESTERN WHITE PINE       -                15
  !     2 = WESTERN LARCH            -                 8
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = PACIFIC SILVER FIR       grand fir         4
  !     5 = WESTERN REDCEDAR         -                 7
  !     6 = GRAND FIR                -                 4
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = WESTERN HEMLOCK          -                 6
  !    12 = MOUNTAIN HEMLOCK         -                24
  !    13 = PACIFIC YEW              western redcedar  7
  !    14 = WHITEBARK PINE           -                14
  !    15 = NOBLE FIR                grand fir         4
  !    16 = WHITE FIR                grand fir         4
  !    17 = SUBALPINE LARCH          subalpine fir     1
  !    18 = ALASKA CEDAR             western larch     8
  !    19 = WESTERN JUNIPER          R.M. juniper     16
  !    20 = BIGLEAF MAPLE            -                 5
  !    21 = VINE MAPLE               bigleaf maple     5
  !    22 = RED ALDER                -                23
  !    23 = PAPER BIRCH              -                        43
  !    24 = GOLDEN CHINKAPIN         tanoak           17
  !    25 = PACIFIC DOGWOOD          flowering dogwood        56
  !    26 = QUAKING ASPEN                                     41
  !    27 = BLACK COTTONWOOD         eastern cottonwood       17
  !    28 = OREGON WHITE OAK         tanoak           17
  !    29 = CHERRY AND PLUM SPECIES  pin cherry               61
  !    30 = WILLOW SPECIES           willow sp                64
  !    31 = OTHER SOFTWOODS          mountain hemlock 24
  !    32 = OTHER HARDWOODS          quaking aspen            41
  integer :: FMCROW_ISPMAP_EC(MAXSP_EC)
  data FMCROW_ISPMAP_EC(1:MAXSP_EC) /&
       &15,  8,  3,  4,  7,  4, 11, 18,  1, 13,&
       &6, 24,  7, 14,  4,  4,  1,  8, 16,  5,&
       &5, 23, 43, 17, 56, 41, 17, 17, 61, 64,&
       &24, 41/
  integer, parameter :: FMCROW_EAST_EC(7) = [23, 25, 26, 27, 29, 30, 32]

  ! EM (formerly FMCROW_EM).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WHITEBARK PINE           -                14
  !     2 = WESTERN LARCH            -                 8
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = LIMBER PINE              lodgepole pine   11
  !     5 = SUBALPINE LARCH          subalpine fir     1
  !     6 = ROCKY MOUNTAIN JUNIPER   western juniper  16
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = GREEN ASH                -                        16
  !    12 = QUAKING ASPEN            -                        41
  !    13 = BLACK COTTONWOOD         eastern cottonwood       17
  !    14 = BALSAM POPLAR            -                        42
  !    15 = PLAINS COTTONWOOD        eastern cottonwood       17
  !    16 = NARROWLEAF COTTONWOOD    eastern cottonwood       17
  !    17 = PAPER BIRCH              -                        43
  !    18 = OTHER SOFTWOODS          R Mtn. juniper   16
  !    19 = OTHER HARDWOODS          eastern cottonwood       17
  integer :: FMCROW_ISPMAP_EM(MAXSP_EM)
  data FMCROW_ISPMAP_EM(1:MAXSP_EM) /14, 8, 3,11, 1,16,11,18, 1,13,&
       &16,41,17,42,17,17,43,16,17/
  integer, parameter :: FMCROW_EAST_EM(8) = [11, 12, 13, 14, 15, 16, 17, 19]

  ! IE (formerly FMCROW_IE).
  !  INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !  EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !  BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !  ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !  'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WESTERN WHITE PINE       -                15
  !     2 = WESTERN LARCH            -                 8
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = GRAND FIR                -                 4
  !     5 = WESTERN HEMLOCK          -                 6
  !     6 = WESTERN REDCEDAR         -                 7
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = MOUNTAIN HEMLOCK         -                24
  !    12 = WHITEBARK PINE           -                14
  !    13 = LIMBER PINE           lodgepole pine      11
  !    14 = SUBALPINE LARCH       subalpine fir        1
  !    15 = PINYON PINE              -                12
  !    16 = ROCKY MOUNTAIN JUNIPER   -                16
  !    17 = PACIFIC YEW           western redcedar     7
  !    18 = QUAKING ASPEN            -                        41
  !    19 = COTTONWOODS           eastern cottonwood          17
  !    20 = MOUNTAIN MAPLE        bigleaf maple        5
  !    21 = PAPER BIRCH              -                        43
  !    22 = OTHER HARDWOODS       red alder           23
  !    23 = OTHER SOFTWOODS     mountain hemlock      24
  integer :: FMCROW_ISPMAP_IE(MAXSP_IE)
  data FMCROW_ISPMAP_IE(1:MAXSP_IE) / 15, 8, 3, 4, 6, 7, 11, 18, 1, 13,&
       &24, 14, 11, 1, 12, 16, 7, 41, 17, 5,&
       &43, 23, 24/
  integer, parameter :: FMCROW_EAST_IE(3) = [18, 19, 21]

  ! OP (formerly FMCROW_OP).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = PACIFIC SILVER FIR       grand fir         4
  !     2 = WHITE FIR                grand fir         4
  !     3 = GRAND FIR                -                 4
  !     4 = SUBALPINE FIR            -                 1
  !     5 = CALIFORNIA RED FIR/      grand fir         4
  !         SHASTA RED FIR
  !     6 = SITKA SPRUCE             Engelmann spruce 18
  !     7 = NOBLE FIR                grand fir         4
  !     8 = ALASKA CEDAR/W LARCH     w larch           8
  !     9 = INCENSE-CEDAR            -                20
  !    10 = ENGELMANN SPRUCE         -                18
  !    11 = LODGEPOLE PINE           -                11
  !    12 = JEFFREY PINE             w white pine     15
  !    13 = SUGAR PINE               w white pine     15
  !    14 = WESTERN WHITE PINE       -                15
  !    15 = PONDEROSA PINE           -                13
  !    16 = DOUGLAS-FIR              -                 3
  !    17 = COAST REDWOOD            giant sequoia    19
  !    18 = WESTERN REDCEDAR         -                 7
  !    19 = WESTERN HEMLOCK          -                 6
  !    20 = MOUNTAIN HEMLOCK         -                24
  !    21 = BIGLEAF MAPLE            -                 5
  !    22 = RED ALDER                -                23
  !    23 = PACIFIC MADRONE          -                10
  !    24 = TANOAK                   -                17
  !    25 = GIANT CHINKAPIN          tanoak           17
  !    26 = QUAKING ASPEN            -                        41
  !    27 = BLACK COTTONWOOD         eastern cottonwood       17
  !    28 = OR.WH OAK/CA.BL OAK      tanoak           17
  !    29 = WESTERN JUNIPER          R.M. juniper     16
  !    30 = SUBALPINE LARCH          subalpine fir     1
  !    31 = WHITEBARK PINE           -                14
  !    32 = KNOBCONE PINE            lodgepole pine   11
  !    33 = PACIFIC YEW              western redcedar  7
  !    34 = PACIFIC DOGWOOD          flowering dogwood        56
  !    35 = HAWTHORN                 hawthorn sp              57
  !    36 = BITTER CHERRY            pin cherry               61
  !    37 = WILLOW                   willow sp                64
  !    38 = ---                      -                         0
  !    39 = OTHER                    quaking aspen            41
  integer :: FMCROW_ISPMAP_OP(MAXSP_OP)
  data FMCROW_ISPMAP_OP(1:MAXSP_OP) / 4, 4, 4, 1, 4,18, 4, 8,20,18,&
       &11,15,15,15,13, 3,19, 7, 6,24,&
       &5,23,10,17,17,41,17,17,16, 1,&
       &14,11, 7,56,57,61,64, 0,41/
  integer, parameter :: FMCROW_EAST_OP(7) = [26, 27, 34, 35, 36, 37, 39]

  ! PN (formerly FMCROW_PN).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = PACIFIC SILVER FIR       grand fir         4
  !     2 = WHITE FIR                grand fir         4
  !     3 = GRAND FIR                -                 4
  !     4 = SUBALPINE FIR            -                 1
  !     5 = CALIFORNIA RED FIR/      grand fir         4
  !         SHASTA RED FIR
  !     6 = SITKA SPRUCE (PN ONLY)   Engelmann spruce 18
  !         (WC: unused; Sitka spruce is part of 10)
  !     7 = NOBLE FIR                grand fir         4
  !     8 = ALASKA CEDAR/W LARCH     w larch           8
  !     9 = INCENSE-CEDAR            -                20
  !    10 = ENGELMANN SPRUCE         -                18
  !    11 = LODGEPOLE PINE           -                11
  !    12 = JEFFREY PINE             w white pine     15
  !    13 = SUGAR PINE               w white pine     15
  !    14 = WESTERN WHITE PINE       -                15
  !    15 = PONDEROSA PINE           -                13
  !    16 = DOUGLAS-FIR              -                 3
  !    17 = COAST REDWOOD            giant sequoia    19
  !    18 = WESTERN REDCEDAR         -                 7
  !    19 = WESTERN HEMLOCK          -                 6
  !    20 = MOUNTAIN HEMLOCK         -                24
  !    21 = BIGLEAF MAPLE            -                 5
  !    22 = RED ALDER                -                23
  !    23 = WH. ALDER/PAC.MADRONE    -                10
  !    24 = PAPER BIRCH              -                        43
  !    25 = GIANT CHINKAPIN/TANOAK   tanoak           17
  !    26 = QUAKING ASPEN            -                        41
  !    27 = BLACK COTTONWOOD         eastern cottonwood       17
  !    28 = OR.WH OAK/CA.BL OAK      tanoak           17
  !    29 = WESTERN JUNIPER          R.M. juniper     16
  !    30 = SUBALPINE LARCH          subalpine fir     1
  !    31 = WHITEBARK PINE           -                14
  !    32 = KNOBCONE PINE            lodgepole pine   11
  !    33 = PACIFIC YEW              western redcedar  7
  !    34 = PACIFIC DOGWOOD          flowering dogwood        56
  !    35 = HAWTHORN                 hawthorn sp              57
  !    36 = BITTER CHERRY            pin cherry               61
  !    37 = WILLOW                   willow sp                64
  !    38 = ---                      -                         0
  !    39 = OTHER                    quaking aspen            41
  integer :: FMCROW_ISPMAP_PN(MAXSP_PN)
  data FMCROW_ISPMAP_PN(1:MAXSP_PN) / 4, 4, 4, 1, 4,18, 4, 8,20,18,&
       &11,15,15,15,13, 3,19, 7, 6,24,&
       &5,23,10,43,17,41,17,17,16, 1,&
       &14,11, 7,56,57,61,64, 0,41/
  integer, parameter :: FMCROW_EAST_PN(8) = [24, 26, 27, 34, 35, 36, 37, 39]

  ! SN (formerly FMCROW_SN).
  !     INDEX TO THE CROWN EQUATIONS USED IN FMCROWE. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE SPECIES NUMBERING;  IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          FMCROWE
  !     1 = fir sp.                  balsam fir           8
  !     2 = redcedar                      -              14
  !     3 = spruce sp.               black spruce         9
  !     4 = sand pine                red pine natural     3
  !     5 = shortleaf pine           red pine natural     3
  !     6 = slash pine               red pine natural     3
  !     7 = spruce pine              red pine natural     3
  !     8 = longleaf pine            red pine natural     3
  !     9 = table mountain pine      red pine natural     3
  !    10 = pitch pine               red pine natural     3
  !    11 = pond pine                red pine natural     3
  !    12 = eastern white pine            -               5
  !    13 = loblolly pine            red pine natural     3
  !    14 = virginia pine            red pine natural     3
  !    15 = baldcypress              eastern redcedar    14
  !    16 = pondcypress              eastern redcedar    14
  !    17 = hemlock                       -              12
  !    18 = Florida maple            sugar maple         26
  !    19 = boxelder                      -              50
  !    20 = red maple                     -              19
  !    21 = silver maple                  -              18
  !    22 = sugar maple                   -              26
  !    23 = buckeye/horsechestnut    comm. hardwoods     44
  !    24 = birch sp.                yellow birch        24
  !    25 = sweet birch              yellow birch        24
  !    26 = american hornbeam             -              53
  !    27 = hickory sp.              shagbark hickory    39
  !    28 = catalpa                  comm. hardwoods     44
  !    29 = hackberry sp.                 -              55
  !    30 = eastern redbud           comm. hardwoods     44
  !    31 = flowering dogwood             -              56
  !    32 = common persimmon         comm. hardwoods     44
  !    33 = american beech                -              28
  !    34 = ash sp.                  green ash           16
  !    35 = white ash                     -              29
  !    36 = black ash                     -              15
  !    37 = green ash                     -              16
  !    38 = honeylocust              comm. hardwoods     44
  !    39 = loblolly-bay             comm. hardwoods     44
  !    40 = silverbell               comm. hardwoods     44
  !    41 = american holly           comm. hardwoods     44
  !    42 = butternut                     -              45
  !    43 = black walnut                  -              46
  !    44 = sweet gum                comm. hardwoods     44
  !    45 = yellow-poplar            comm. hardwoods     44
  !    46 = magnolia sp.             comm. hardwoods     44
  !    47 = cucumbertree             comm. hardwoods     44
  !    48 = southern magnolia        comm. hardwoods     44
  !    49 = sweetbay                 comm. hardwoods     44
  !    50 = bigleaf magnolia         comm. hardwoods     44
  !    51 = apple sp.                     -              58
  !    52 = mulberry sp.             apple sp.           58
  !    53 = water tupelo                  -              59
  !    54 = black gum                     -              59
  !    55 = swamp tupelo                  -              59
  !    56 = e. hophornbeam                -              47
  !    57 = sourwood                 comm. hardwoods     44
  !    58 = redbay                   comm. hardwoods     44
  !    59 = sycamore                      -              60
  !    60 = cottonwood                    -              17
  !    61 = bigtooth aspen                -              40
  !    62 = black cherry                  -              20
  !    63 = white oak                     -              30
  !    64 = scarlet oak              northern red oak    34
  !    65 = southern red oak         northern red oak    34
  !    66 = cherrybark oak           northern red oak    34
  !    67 = turkey oak               northern red oak    34
  !    68 = laurel oak               northern red oak    34
  !    69 = overcup oak              white oak           30
  !    70 = blackjack oak            northern red oak    34
  !    71 = swamp chestnut oak       white oak           30
  !    72 = chinkapin oak                 -              33
  !    73 = water oak                northern red oak    34
  !    74 = chestnut oak             white oak           30
  !    75 = northern red oak              -              34
  !    76 = shumard oak              northern red oak    34
  !    77 = post oak                 white oak           30
  !    78 = black oak                     -              35
  !    79 = live oak                 white oak           30
  !    80 = black locust                  -              48
  !    81 = willow                        -              64
  !    82 = sassafras                     -              67
  !    83 = basswood                      -              25
  !    84 = elm sp.                  slippery elm        22
  !    85 = winged elm               slippery elm        22
  !    86 = american elm                  -              21
  !    87 = slippery elm                  -              22
  !    88 = softwoods, misc.         eastern redcedar    14
  !    89 = hardwoods, misc.         comm. hardwoods     44
  !    90 = unknown/not listed       comm. hardwoods     44
  integer :: FMCROW_ISPMAP_SN(MAXSP_SN)
  data FMCROW_ISPMAP_SN(1:MAXSP_SN) /8,14, 9, 3, 3, 3, 3, 3, 3, 3,&
       &3, 5, 3, 3,14,14,12,26,50,19,&
       &18,26,44,24,24,53,39,44,55,44,&
       &56,44,28,16,29,15,16,44,44,44,&
       &44,45,46,44,44,44,44,44,44,44,&
       &58,58,59,59,59,47,44,44,60,17,&
       &40,20,30,34,34,34,34,34,30,34,&
       &30,33,34,30,34,34,30,35,30,48,&
       &64,67,25,22,22,21,22,14,44,44/
  ! SN uses the eastern equations for all 90 species.
  integer, parameter :: FMCROW_EAST_SN(90) = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, &
       &17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, &
       &33, 34, 35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 45, 46, 47, 48, &
       &49, 50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 61, 62, 63, 64, &
       &65, 66, 67, 68, 69, 70, 71, 72, 73, 74, 75, 76, 77, 78, 79, 80, &
       &81, 82, 83, 84, 85, 86, 87, 88, 89, 90]

  ! SO (formerly FMCROW_SO).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WESTERN WHITE PINE       -                15
  !     2 = SUGAR PINE               w white pine     15
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = WHITE FIR                grand fir         4
  !     5 = MOUNTAIN HEMLOCK         -                24
  !     6 = INCENSE CEDAR            -                20
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = RED FIR                  grand fir         4
  !    10 = PONDEROSA PINE           -                13
  !    11 = WESTERN JUNIPER          R.M. juniper     16
  !    12 = GRAND FIR                                  4
  !    13 = SUBALPINE FIR                              1
  !    14 = PACIFIC SILVER FIR       grand fir         4
  !    15 = NOBLE FIR                grand fir         4
  !    16 = WHITEBARK PINE                            14
  !    17 = WESTERN LARCH                              8
  !    18 = WESTERN REDCEDAR                           7
  !    19 = WESTERN HEMLOCK                            6
  !    20 = PACIFIC YEW              western redcedar  7
  !    21 = WHITE ALDER              red alder        23
  !    22 = RED ALDER                                 23
  !    23 = BIG LEAF MAPLE                             5
  !    24 = QUAKING ASPEN            -                         41
  !    25 = BLACK COTTONWOOD         eastern cottonwood        17
  !    26 = BITTER CHERRY            pin cherry                61
  !    27 = OREGON WHITE OAK         tanoak           17
  !    28 = WILLOW                   willow sp.                64
  !    29 = GIANT CHINKAPIN          tanoak           17
  !    30 = CURL-LF. MT. MAHOG.      quaking aspen             41
  !    31 = BIRCHLEAF MT. MAHOG.     quaking aspen             41
  !    32 = OTHER SOFTWOODS          Douglas-fir       3
  !    33 = OTHER HARDWOODS          quaking aspen             41
  integer :: FMCROW_ISPMAP_SO(MAXSP_SO)
  data FMCROW_ISPMAP_SO(1:MAXSP_SO) /15,15, 3, 4,24,20,11,18, 4,13,&
       &16,4,1,4,4,14,8,7,6,7,&
       &23,23,5,41,17,61,17,64,17,41,&
       &41,3,41/
  integer, parameter :: FMCROW_EAST_SO(7) = [24, 25, 26, 28, 30, 31, 33]

  ! TT (formerly FMCROW_TT).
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
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WHITEBARK PINE           -                14
  !     2 = LIMBER PINE              lodgepole pine   11
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = SINGLELEAF PINYON        -                12
  !     5 = BLUE SPRUCE              -                18
  !     6 = QUAKING ASPEN            -                        41
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = UTAH JUNIPER             R Mtn juniper    16
  !    12 = ROCKY MTN JUNIPER        R Mtn juniper    16
  !    13 = BIGTOOTH MAPLE           bigleaf maple     5
  !    14 = ROCKY MTN MAPLE          bigleaf maple     5
  !    15 = NARROWLEAF COTTONWOOD    eastern cottonwood       17
  !    16 = CURLLEAF MTN-MAHOGANY    quaking aspen            41
  !    17 = OTHER SOFTWOODS          whitebark pine   14
  !    18 = OTHER HARDWOODS          eastern cottonwood       17
  integer :: FMCROW_ISPMAP_TT(MAXSP_TT)
  data FMCROW_ISPMAP_TT(1:MAXSP_TT) /&
       &14, 11,  3, 12, 18, 41, 11, 18,  1, 13,&
       &16, 16,  5,  5, 17, 41, 14, 17/
  integer, parameter :: FMCROW_EAST_TT(4) = [6, 15, 16, 18]

  ! UT (formerly FMCROW_UT).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = WHITEBARK PINE           -                14
  !     2 = LIMBER PINE              lodgepole pine   11
  !     3 = DOUGLAS-FIR              -                 3
  !     4 = WHITE FIR                grand fir         4
  !     5 = BLUE SPRUCE              Engelmann spruce 18
  !     6 = QUAKING ASPEN            -                        41
  !     7 = LODGEPOLE PINE           -                11
  !     8 = ENGELMANN SPRUCE         -                18
  !     9 = SUBALPINE FIR            -                 1
  !    10 = PONDEROSA PINE           -                13
  !    11 = COMMON PINYON            -                12
  !    12 = WESTERN JUNIPER          R Mtn juniper    16
  !    13 = GAMBEL OAK               Gambel oak       22
  !    14 = SINGLELEAF PINYON        common pinyon    12
  !    15 = ROCKY MTN JUNIPER        -                16
  !    16 = UTAH JUNIPER             R Mtn juniper    16
  !    17 = GB BRISTLECONE PINE      -                 9
  !    18 = NARROWLEAF COTTONWOOD    eastern cottonwood       17
  !    19 = FREMONT COTTONWOOD       eastern cottonwood       17
  !    20 = CURLLEAF MTN MAHOGANY    quaking aspen            41
  !    21 = BIGTOOTH MAPLE           bigleaf maple     5
  !    22 = BOX ELDER                -                        50
  !    23 = OTHER SOFTWOODS          whitebark pine   14
  !    24 = OTHER HARDWOODS          Gambel oak       22
  integer :: FMCROW_ISPMAP_UT(MAXSP_UT)
  data FMCROW_ISPMAP_UT(1:MAXSP_UT) /&
       &14, 11,  3,  4, 18, 41, 11, 18,  1, 13,&
       &12, 16, 22, 12, 16, 16,  9, 17, 17, 41,&
       &5, 50, 14, 22/
  integer, parameter :: FMCROW_EAST_UT(5) = [6, 18, 19, 20, 22]

  ! WS (formerly FMCROW_WS).
  !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
  !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
  !     BASED ON LS-FFE; WESTERN ON CR-FFE (BUT ARE NEARLY UNIFORM ACROSS
  !     ALL WESTERN FFE VARIANTS). IN THE TABLE BELOW, A '-' IN THE
  !     'MAPS TO' COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF
  !     I   NAME                     MAPS TO          WEST   EAST
  !     1 = SUGAR PINE               w white pine     15
  !     2 = DOUGLAS-FIR              -                 3
  !     3 = WHITE FIR                grand fir         4
  !     4 = GIANT SEQUOIA            -                19
  !     5 = INCENSE CEDAR            -                20
  !     6 = JEFFREY PINE             w white pine     15
  !     7 = RED FIR                  grand fir         4
  !     8 = PONDEROSA PINE           -                13
  !     9 = LODGEPOLE PINE           -                11
  !    10 = WHITEBARK PINE           -                14
  !    11 = WESTERN WHITE PINE       -                15
  !    12 = SINGLELEAF PINYON        pinyon pine      12
  !    13 = PACIFIC SILVER FIR       grand fir         4
  !    14 = KNOBCONE PINE            lodgepole pine   11
  !    15 = FOXTAIL PINE             lodgepole pine   11
  !    16 = COULTER PINE             lodgepole pine   11
  !    17 = LIMBER PINE              lodgepole pine   11
  !    18 = MONTEREY PINE            ponderosa pine   13
  !    19 = GRAY/CA FOOTHILL PINE    lodgepole pine   11
  !    20 = WASHOE PINE              lodgepole pine   11
  !    21 = GB BRISTLECONE PINE      -                 9
  !    22 = BIGCONE DOUGLAS-FIR      Douglas-fir       3
  !    23 = REDWOOD                  giant sequoia    19
  !    24 = MOUNTAIN HEMLOCK         -                24
  !    25 = WESTERN JUNIPER          juniper          16
  !    26 = UTAH JUNIPER             juniper          16
  !    27 = CALIFORNIA JUNIPER       juniper          16
  !    28 = CALIFORNIA LIVE OAK      tanoak           17
  !    29 = CANYON LIVE OAK          tanoak           17
  !    30 = BLUE OAK                 CA black oak     21
  !    31 = CALIFORNIA BLACK OAK     -                21
  !    32 = CA WHITE/VALLEY OAK      CA black oak     21
  !    33 = INTERIOR LIVE OAK        tanoak           17
  !    34 = TANOAK                   tanoak           17
  !    35 = GIANT CHINKAPIN          tanoak           17
  !    36 = QUAKING ASPEN            -                         41
  !    37 = CALIFORNIA-LAUREL        tanoak           17
  !    38 = PACIFIC MADRONE          -                10
  !    39 = PACIFIC DOGWOOD          flowering dogwood         56
  !    40 = BIGLEAF MAPLE            bigleaf maple     5
  !    41 = CURL-LF. MT. MAHOG.      quaking aspen             41
  !    42 = OTHER SOFTWOODS          lodgepole pine   11
  !    43 = OTHER HARDWOODS          CA black oak     21
  integer :: FMCROW_ISPMAP_WS(MAXSP_WS)
  data FMCROW_ISPMAP_WS(1:MAXSP_WS)/&
       &15,  3,  4, 19, 20, 15,  4, 13, 11, 14,&
       &15, 12,  4, 11, 11, 11, 11, 13, 11, 11,&
       &9,  3, 19, 24, 16, 16, 16, 17, 17, 21,&
       &21, 21, 17, 17, 17, 41, 17, 10, 56,  5,&
       &41, 11, 21/
  integer, parameter :: FMCROW_EAST_WS(3) = [36, 39, 41]

contains

  subroutine FMCROW_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case (CFG_VARIANTCD)
    case ('AK')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_AK,FMCROW_EAST_AK,.true.,.false.,.false.,.false.)
    case ('BC')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_BC,FMCROW_EAST_BC,.true.,.false.,.false.,.false.)
    case ('BM')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_BM,FMCROW_EAST_BM,.true.,.false.,.false.,.false.)
    case ('CA','OC')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_CA,FMCROW_EAST_CA,.true.,.false.,.false.,.false.)
    case ('CI')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_CI,FMCROW_EAST_CI,.true.,.false.,.false.,.false.)
    case ('CR')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_CR,FMCROW_EAST_CR,.true.,.true.,.false.,.false.)
    case ('EC')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_EC,FMCROW_EAST_EC,.true.,.false.,.false.,.false.)
    case ('EM')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_EM,FMCROW_EAST_EM,.true.,.false.,.false.,.false.)
    case ('IE')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_IE,FMCROW_EAST_IE,.true.,.false.,.false.,.false.)
    case ('OP')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_OP,FMCROW_EAST_OP,.true.,.false.,.false.,.false.)
    case ('PN','WC')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_PN,FMCROW_EAST_PN,.true.,.false.,.true.,.false.)
    case ('SN')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_SN,FMCROW_EAST_SN,.false.,.false.,.false.,.false.)
    case ('SO')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_SO,FMCROW_EAST_SO,.true.,.false.,.false.,.true.)
    case ('TT')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_TT,FMCROW_EAST_TT,.true.,.false.,.false.,.false.)
    case ('UT')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_UT,FMCROW_EAST_UT,.true.,.false.,.false.,.false.)
    case ('WS')
      call COMPUTE_CROWN_WEIGHTS(FMCROW_ISPMAP_WS,FMCROW_EAST_WS,.true.,.false.,.false.,.false.)
    case default
      call DISPATCH_UNBOUND('FMCROW_FAMILY')
    end select

  contains

    subroutine COMPUTE_CROWN_WEIGHTS(ISPMAP,EAST,PERCENTILES,CR_FOREST_MAP,WC_JUNIPER,REPORT_TOTAL)
      use PCTILE_MOD, only: PCTILE
      use RDPSRT_MOD, only: RDPSRT
      use FMCROWW_MOD, only: FMCROWW
      use FMCROWE_MOD, only: FMCROWE
      use DBCHK_MOD, only: DBCHK
      use FMCOM_MOD, only: CROWNW, GROW, V2T
      use ARRAYS_MOD, only: DBH, HT, ICR, ISP, ITRUNC, PROB
      use PLOT_MOD, only: KODFOR
      use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND
      implicit none

      !     CALLED FROM: FMSDIT, FMPRUN
      !     CALLS        RDPSRT
      !                  PCTILE
      !  Purpose:
      !     This subroutine calculates CROWNW(tree,size), the weight of
      !     various sizes of crown material that is associated with each tree
      !     record in the current stand.  These weights depend on tree
      !     species, diameter, height, and crown ratio according to the
      !     relationships described in Brown & Johnston, 1976, 'Debris
      !     Prediction System', Fuel Science RWU 2104, which is itself
      !     based primarily on Res Paper INT-197.

      !     NOTE:  The allocation between crown size class 4 and 5 is
      !            somewhat arbitrary, with class 5 currently not receiving any.

      !  Local variable definitions:

      !     D;        Dbh
      !     H:        Height
      !     HPCT:     Height PerCenTile ranking of each tree list element
      !     HPOINT:   Height POINTer: specifies which tree list element has
      !               the tallest trees, next tallest, and so on.
      !     IC:       length of live Crown
      !     SP:       SPecies

      ! Common blocks
      include 'PRGPRM.f90'
      include 'FMPARM.f90'

      ! Variables
      integer, intent(in) :: ISPMAP(:)
      integer, intent(in) :: EAST(:)
      logical, intent(in) :: PERCENTILES,CR_FOREST_MAP,WC_JUNIPER,REPORT_TOTAL
      logical :: DEBUG
      integer :: I,J,IC,HPOINT(MAXTRE)
      integer :: ITR,SPIW,SPIE
      real    :: D,H,HPCT(MAXTRE),HP,SG,JUNK,XV(0:5),CRTOT

      !     CHECK FOR DEBUG

      call DBCHK (DEBUG,'FMCROW',6,ICYC)
      if (DEBUG) write(JOSTND,7) ICYC,ITRN
      7 format(' ENTERING FMCROW CYCLE = ',I2,' ITRN=',I5)

      if (ITRN.eq.0) return

      if (PERCENTILES) then
         !     YOU'LL NEED TO KNOW PERCENTILE HEIGHT OF EACH TREE.
         !     TO GET THIS, MAKE AN ARRAY THAT LISTS THE TREE LIST ELEMENTS
         !     IN DESCENDING ORDER BY THE HEIGHT OF EACH RECORD:

         call RDPSRT(ITRN,HT,HPOINT,.true.)

         !     NOW CALL PCTILE TO GET THE HEIGHT PERCENTILE OF EACH RECORD.
         !     NOTE THAT PCTILE ONLY WORKS IF YOU PASS IT THE DENSITY OF TREES IN
         !     EACH RECORD RATHER THAN THE HEIGHT OF THE RECORD. NOTE ALSO THAT
         !     ANY RECORDS WITH NO TREES WILL NONETHELESS COME BACK WITH THE
         !     PERCENTILE RANKING IMPLIED BY THEIR HEIGHT. SUCH RECORDS WILL NOT
         !     INFLUENCE THE PERCENTILE RANKING OF TREES IN OTHER RECORDS.

         call PCTILE (ITRN, HPOINT, PROB, HPCT, JUNK)
      end if

      do I = 1,ITRN

         !       INCREMENT GROW TO KEEP TRACK OF WHETHER THIS CROWN IS FREE
         !       TO GROW AFTER BEING BURNED IN A FIRE.  SKIP THE REST OF THE LOOP
         !       IF GROW IS STILL LESS THAN 1 AFTER THE INCREMENT.

         if (GROW(I) .lt.1) GROW(I) = GROW(I) + 1
         if (GROW(I) .lt.1) goto 999

         !        ARGUMENTS TO PASS

         SPIW = ISP(I)
         SPIE = ISPMAP(SPIW)
         if (CR_FOREST_MAP) then
            if (SPIW .eq.13.and. (KODFOR .eq.203.or. KODFOR .eq.207)) SPIE = 25
         end if
         if (WC_JUNIPER) then
            if (VARACD .eq. 'WC' .and. SPIW .eq. 6) SPIE = 0
         end if

         D = DBH(I)
         H = HT(I)
         IC = ICR(I)
         if (PERCENTILES) then
            ITR = ITRUNC(I)
            HP = HPCT(I)
         end if
         SG = V2T(SPIW)

         !       INITIALIZE ALL THE CANOPY COMPONENTS TO ZERO, AND SKIP THE REST
         !       OF THIS LOOP IF THE TREE HAS NO DIAMETER, HEIGHT, OR LIVE CROWN.

         do J = 0,5
            XV(J) = 0.0
         end do

         if (any(EAST == SPIW)) then
            call FMCROWE(SPIE,SPIW,D,H,IC,SG,XV)
         else
            call FMCROWW(SPIE,SPIW,D,H,ITR,IC,HP,SG,XV)
         end if

         !       COPY TEMPORARY VALUES TO FFE ARRAY

         do J = 0,5
            CROWNW(I,J) = XV(J)
            if (DEBUG) write(JOSTND,*) 'I=',I,' size=',J,&
                 &' CROWNW=',CROWNW(I,J)
         end do

         if (REPORT_TOTAL) then
            CRTOT = 0
            do J = 0,5
               CRTOT = CROWNW(I,J) + CRTOT
            end do
            if (DEBUG) write(JOSTND,*) 'ISP=',SPIW,' D=',D,' CRTOT=',CRTOT
         end if

         999 continue
      end do

      return
    end subroutine COMPUTE_CROWN_WEIGHTS

  end subroutine FMCROW_FAMILY

end module FMCROW_FAMILY_MOD
