!=====================================!
!   vbase : ecocls (MRG02 family)     !
!=====================================!
! One ECOCLS for BM, CA, EC, NC, OC, OP, PN, SO and WC (MRG02). Before the
! merge, seven implementations (ECOCLS_BM ... ECOCLS_WC) had the same
! lookup and different plant-association tables. Each table is now a
! named constant below, transcribed row for row, with its comments, from
! the original DATA statements. ECOCLS_FAMILY selects the table of the
! variant chosen for the run (CFG_VARIANTCD) and runs the lookup, which
! is unchanged. The SP15 table binds ECOCLS_FAMILY for these nine
! variants; tests/parity/check_merged_families.py checks the tables and
! compares the lookup with the original implementations.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365. Port an upstream change to
! one of these files into its table, or into ECOCLS_LOOKUP if it changes
! the lookup; a port is a model change (MODERNIZATION_PLAN.md, MRG01).
!   ECOCLS_BM  bm/ecocls.f   BM
!   ECOCLS_CA  ca/ecocls.f   CA, OC
!   ECOCLS_EC  ec/ecocls.f   EC
!   ECOCLS_NC  nc/ecocls.f   NC
!   ECOCLS_PN  pn/ecocls.f   OP, PN
!   ECOCLS_SO  so/ecocls.f   SO
!   ECOCLS_WC  wc/ecocls.f   WC
module ECOCLS_FAMILY_MOD
  implicit none
  private
  public :: ECOCLS_FAMILY

  ! One plant association, in the column order of the original DATA
  ! statements. SCIEN is not used by the lookup; it is kept with its row.
  type :: ECOCLS_ROW
    character(len=8) :: PA       ! ECOCLASS CODE
    character(len=6) :: SCIEN    ! SCIENTIFIC NAME CODE OF THE SITE SPECIES
    real    :: SDIMX             ! MAXIMUM SDI
    character(len=4) :: SPC      ! ALPHA SPECIES CODE
    real    :: SITE              ! SITE INDEX
    integer :: NUMBR             ! NUMBER OF SPECIES FOR THE ASSOCIATION
    integer :: IFLAG             ! SITE SPECIES FLAG
    integer :: FVSSEQ            ! FVS SEQUENCE NUMBER
  end type ECOCLS_ROW

  !-----------------------------------------------------------------------
  ! BM: formerly ECOCLS_BM (bm/ecocls_bm_mod.f90; upstream bm/ecocls.f)
  !-----------------------------------------------------------------------
  !  PLANT ASSOCIATION (PA) REFERENCE IS INDICATED FOR EACH FVS ECOCLASS
  !  THE KEY TO THE REFERENCE FOR SDIMAX / SITE INDEX VALUES IS:
  !  P = D.C.POWELL. DECEMBER 2009,UPDATES OF MAXIMUM STAND DENSITY INDEX
  !      AND SITE INDEX FOR THE BLUE MOUNTAINS VARIANT OF THE FOREST
  !      VEGETATION SIMULATOR. ON FILE WITH FMSC
  !  C = N.CROOKSTON. JUNE 2008, MAX SDI VALUES FROM AN R6 ALL CVS DATA
  !      STUDY
  !  H = FRED HALL, R6/NR, PERSONAL COMMUNICATION, SDI MAX VALUES BASED
  !      ON GBA
  type(ECOCLS_ROW), parameter :: ECOCLS_BM(283) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA     SCIEN          ALPHA       NUM  SITE FVS  PA REFERENCE.
         !       ECO      SITE      MAX  SITE  SITE  IN   SPP  SEQ  SDIMAX/SI
         !      CLASS     SPEC      SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE.
         !-----------------------------------------------------------------------
         !    1 = ABLA2/CAGE                                      p. 37
         !    Subalpine fir/elk sedge                             R6 E TP-036-92

         &ECOCLS_ROW('CAG111  ','PSME  ',   0.,'DF  ',  48.,   5,   0,   3),& !  /P
         &ECOCLS_ROW('CAG111  ','LAOC  ',   0.,'WL  ',  65.,   5,   0,   2),& !  /P
         ! old    &'CAG111  ','PICO  ', 346.,'LP  ',  78.,   5,   1,   7,       ! P/P
         &ECOCLS_ROW('CAG111  ','PICO  ', 490.,'LP  ',  78.,   5,   1,   7),& ! P/P
         &ECOCLS_ROW('CAG111  ','PIEN  ',   0.,'ES  ',  66.,   5,   0,   8),& !  /P
         &ECOCLS_ROW('CAG111  ','ABLA2 ', 465.,'AF  ',  62.,   5,   0,   9),& ! P/P
         !-----------------------------------------------------------------------
         !    2 =ABLA2/STOC                                      XXXXXXX
         !    Subalpine fir/elk sedge                            XXXXXXXXXXXXXXXX

         &ECOCLS_ROW('CAG4    ','PSME  ',   0.,'DF  ',  56.,   4,   0,   3),& !  /P
         ! old    &'CAG4    ','PICO  ', 346.,'LP  ',  78.,   4,   1,   7,       ! P/P
         &ECOCLS_ROW('CAG4    ','PICO  ', 490.,'LP  ',  78.,   4,   1,   7),& ! P/P
         &ECOCLS_ROW('CAG4    ','PIEN  ',   0.,'ES  ',  64.,   4,   0,   8),& !  /P
         &ECOCLS_ROW('CAG4    ','ABLA2 ', 465.,'AF  ',  48.,   4,   0,   9),& ! P/P
         !-----------------------------------------------------------------------
         !    3 = PSME/CAGE-BLUE                                  p. 93
         !    Douglas-fir/Geyer's sedge (Blue Mtns)               R6 E TP-036-92

         &ECOCLS_ROW('CDG111  ','PIPO  ', 278.,'PP  ',  77.,   4,   1,  10),& ! P/P
         &ECOCLS_ROW('CDG111  ','PSME  ', 351.,'DF  ',  52.,   4,   0,   3),& ! P/P
         &ECOCLS_ROW('CDG111  ','LAOC  ',   0.,'WL  ',  59.,   4,   0,   2),& !  /P
         &ECOCLS_ROW('CDG111  ','ABGR  ',   0.,'GF  ',  62.,   4,   0,   4),& !  /P
         !----------------------------------------------------------------------
         !    4 = PSME/CARU-BLUE                                  p. 91
         !    Douglas-fir/pinegrass (Blue Mtns)                   R6 E TP-036-92

         &ECOCLS_ROW('CDG112  ','PIPO  ', 329.,'PP  ',  83.,   4,   1,  10),& ! P/P
         &ECOCLS_ROW('CDG112  ','PSME  ', 330.,'DF  ',  53.,   4,   0,   3),& ! P/P
         &ECOCLS_ROW('CDG112  ','LAOC  ',   0.,'WL  ',  55.,   4,   0,   2),& !  /P
         &ECOCLS_ROW('CDG112  ','ABGR  ',   0.,'GF  ',  48.,   4,   0,   4),& !  /P

         !----------------------------------------------------------------------
         !    5 = PSME/CARU                                       p. 332
         !    Douglas-fir/pinegrass                               R6 E TP-255-86

         &ECOCLS_ROW('CDG121  ','PIPO  ', 451.,'PP  ',  86.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CDG121  ','PSME  ', 475.,'DF  ',  55.,   2,   0,   3),& ! P/P
         !----------------------------------------------------------------------
         !    6 = PSME/HODI                                       p. 85
         !    Douglas-fir/oceanspray                              R6 E TP-036-92

         &ECOCLS_ROW('CDS611  ','PIPO  ', 425.,'PP  ',  86.,   2,   0,  10),& ! P/P
         &ECOCLS_ROW('CDS611  ','PSME  ', 319.,'DF  ',  64.,   2,   1,   3),& ! P/P
         !-----------------------------------------------------------------------
         !    7 = PSME/SYAL-WALLO                                 p. 358
         !    Douglas-fir/common snowberry  (Wallowa)             R6 E TP-255-86

         &ECOCLS_ROW('CDS622  ','PIPO  ', 416.,'PP  ',  84.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CDS622  ','PSME  ', 475.,'DF  ',  60.,   2,   0,   3),& ! P/P
         !-----------------------------------------------------------------------
         !    8 = PSME/SYOR-WALLO                                 p. 365
         !    Douglas-fir/mountain snowberry (Wallowa)            R6 E TP-255-86

         &ECOCLS_ROW('CDS623  ','PIPO  ', 451.,'PP  ',  90.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CDS623  ','PSME  ',   0.,'DF  ',  55.,   2,   0,   3),& !  /P
         !-----------------------------------------------------------------------
         !    9 = PSME/SYAL-BLUE                                  p. 87
         !    Douglas-fir/common snowberry (Blue Mtns)            R6 E TP-036-92

         &ECOCLS_ROW('CDS624  ','PIPO  ', 341.,'PP  ',  81.,   4,   0,  10),& ! P/P
         &ECOCLS_ROW('CDS624  ','PSME  ', 309.,'DF  ',  61.,   4,   1,   3),& ! P/P
         &ECOCLS_ROW('CDS624  ','LAOC  ', 256.,'WL  ',   0.,   4,   0,   2),& ! P/
         &ECOCLS_ROW('CDS624  ','PSME  ',   0.,'GF  ',  70.,   4,   0,   4),& !  /P
         !-----------------------------------------------------------------------
         !    10= PSME/SPBE                                       p. 352
         !    Douglas-fir/spiraea                                 R6 E TP-255-86

         &ECOCLS_ROW('CDS634  ','PIPO  ', 441.,'PP  ',  82.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CDS634  ','PSME  ', 464.,'DF  ',  61.,   2,   0,   3),& ! P/P
         !-----------------------------------------------------------------------
         !   11 = PSME/PHMA-BLUE                                  p. 83
         !    Douglas-fir/ninebark                                R6 E TP-036-92

         &ECOCLS_ROW('CDS711  ','PIPO  ', 343.,'PP  ',  87.,   3,   0,  10),& ! P/P
         &ECOCLS_ROW('CDS711  ','PSME  ', 281.,'DF  ',  59.,   3,   1,   3),& ! P/P
         &ECOCLS_ROW('CDS711  ','LAOC  ', 320.,'WL  ',  64.,   3,   0,   2),& ! P/P

         !-----------------------------------------------------------------------
         !   12 = PSME/ACGL-PHMA                                  p. 339
         !    Douglas-fir/Rocky Mtn maple-ninebark                R6 E TP-255-86

         &ECOCLS_ROW('CDS722  ','PIPO  ', 351.,'PP  ',  96.,   2,   0,  10),& ! P/P
         &ECOCLS_ROW('CDS722  ','PSME  ', 346.,'DF  ',  64.,   2,   1,   3),& ! P/P
         !-----------------------------------------------------------------------
         !   13 = PSME/VAME-BLUE                                  p. 81
         !    Douglas-fir/big huckleberry  (Blue Mtns)            R6 E TP-036-92

         &ECOCLS_ROW('CDS821  ','PIPO  ', 241.,'PP  ',  92.,   2,   0,  10),& ! P/P
         &ECOCLS_ROW('CDS821  ','PSME  ', 229.,'DF  ',  53.,   2,   1,   3),& ! P/P
         !-----------------------------------------------------------------------
         !   14 = ABLA2/LIBO2                                     p. 268
         !    Subalpine fir/twinflower                            R6 E TP-255-86

         &ECOCLS_ROW('CEF221  ','LAOC  ', 348.,'WL  ',  62.,   4,   0,   2),& ! P/P
         &ECOCLS_ROW('CEF221  ','PICO  ', 333.,'LP  ',  65.,   4,   1,   7),& ! P/P
         &ECOCLS_ROW('CEF221  ','PIEN  ', 538.,'ES  ',  67.,   4,   0,   8),& ! P/P
         &ECOCLS_ROW('CEF221  ','ABLA2 ', 488.,'AF  ',  40.,   4,   0,   9),& ! P/P
         !-----------------------------------------------------------------------
         !   15 = ABLA2/STAM                                      p. 275
         !    Subalpine fir/twisted stalk                         R6 E TP-255-86

         ! old     &'CEF311  ','PICO  ', 346.,'LP  ',  65.,   4,   1,   7,       ! P/P
         &ECOCLS_ROW('CEF311  ','PICO  ', 359.,'LP  ',  65.,   4,   1,   7),& ! P/P
         &ECOCLS_ROW('CEF311  ','PIEN  ', 586.,'ES  ',  69.,   4,   0,   8),& ! P/P
         &ECOCLS_ROW('CEF311  ','ABGR  ',   0.,'GF  ',  57.,   4,   0,   4),& !  /P
         &ECOCLS_ROW('CEF311  ','ABLA2 ', 443.,'AF  ',  65.,   4,   0,   9),& ! P/P

         !-----------------------------------------------------------------------
         !   16 = ABLA2/TRCA3-BLUE                                p. 25
         !    Subalpine fir/false bugbane (Blue Mtns)             R6 E TP-036-92

         ! old     &'CEF331  ','PICO  ', 346.,'LP  ',  65.,   3,   1,   7,       ! P/P
         &ECOCLS_ROW('CEF331  ','PICO  ', 556.,'LP  ',  65.,   3,   1,   7),& ! P/P
         &ECOCLS_ROW('CEF331  ','PIEN  ', 430.,'ES  ',  60.,   3,   0,   8),& ! P/P
         &ECOCLS_ROW('CEF331  ','ABLA2 ', 478.,'AF  ',   0.,   3,   0,   9),& ! P/

         !----------------------------------------------------------------------
         !   17 = ABLA2/POPU                                     XXXXXXX
         !    Subalpine fir/Jacob's-ladder                       XXXXXXXXXXXXXXX

         &ECOCLS_ROW('CEF411  ','PSME  ', 475.,'DF  ',  59.,   6,   0,   3),& ! P/P
         &ECOCLS_ROW('CEF411  ','LAOC  ', 513.,'WL  ',   0.,   6,   0,   2),& ! P/
         ! old   &'CEF411  ','PICO  ', 346.,'LP  ',  65.,   6,   1,   7,       ! P/P
         &ECOCLS_ROW('CEF411  ','PICO  ', 405.,'LP  ',  65.,   6,   1,   7),& ! P/P
         &ECOCLS_ROW('CEF411  ','PIEN  ', 568.,'ES  ',  58.,   6,   0,   8),& ! P/P
         &ECOCLS_ROW('CEF411  ','ABGR  ',   0.,'GF  ',  54.,   6,   0,   4),& !  /P
         &ECOCLS_ROW('CEF411  ','ABLA2 ', 483.,'AF  ',  54.,   6,   0,   9),& ! P/P
         !-----------------------------------------------------------------------
         !   18 = PIEN/CAEU                            GBA: 230   p. 55
         !    Engelmann spruce/widefruit sedge                    R6 E TP-279-87

         &ECOCLS_ROW('CEM111  ','PIEN  ', 635.,'ES  ',  80.,   1,   1,   8),& ! H/H
         !-----------------------------------------------------------------------
         !   19 = PIEN/EQAR-STRO                       GBA: 258   p. 57
         !    Engelmann spruce/common horsetail-rosy twistedstalk R6 E TP-279-87

         &ECOCLS_ROW('CEM221  ','PIEN  ', 712.,'ES  ',  90.,   1,   1,   8),& ! H/H
         !-----------------------------------------------------------------------
         !   20 = PIEN/CLUN                            GBA: 305   p. 49
         !    Engelmann spruce/queencup beadlily                  R6 E TP-279-87

         &ECOCLS_ROW('CEM222  ','PIEN  ', 842.,'ES  ', 105.,   1,   1,   8),& ! H/H
         !-----------------------------------------------------------------------
         !   21 = PIEN/VAOC2-FORB                      GBA: 233   p. 51
         !    Engelmann spruce/bog blueberry/forb                 R6 E TP-279-87

         &ECOCLS_ROW('CEM311  ','PIEN  ', 643.,'ES  ',  85.,   1,   1,   8),& ! H/H
         !-----------------------------------------------------------------------
         !   22 = PIEN/VAOC2/CAEU                      GBA: 161   p. 53
         !    Engelmann spruce/bog blueberry/widefruit sedge      R6 E TP-279-87

         &ECOCLS_ROW('CEM312  ','PIEN  ', 444.,'ES  ',  76.,   1,   1,   8),& ! H/H
         !-----------------------------------------------------------------------
         !   23 = ABLA2/CLUN                                      p. 262
         !    Subalpine fir/queen's cup                           R6 E TP-255-86

         &ECOCLS_ROW('CES131  ','PIPO  ', 379.,'PP  ',   0.,   5,   0,  10),& ! P/
         &ECOCLS_ROW('CES131  ','LAOC  ', 414.,'WL  ',  83.,   5,   1,   2),& ! P/P
         &ECOCLS_ROW('CES131  ','PIEN  ', 586.,'ES  ',  72.,   5,   0,   8),& ! P/P
         &ECOCLS_ROW('CES131  ','ABGR  ', 681.,'GF  ',  77.,   5,   0,   4),& ! P/P
         &ECOCLS_ROW('CES131  ','ABLA2 ', 429.,'AF  ',  69.,   5,   0,   9),& ! P/P

         !-----------------------------------------------------------------------
         !   24 = ABLA2/MEFE                                      p. 238
         !    Subalpine fir/fool's huckleberry                    R6 E TP-255-86

         &ECOCLS_ROW('CES221  ','PSME  ',   0.,'DF  ',  56.,   4,   0,   3),& !  /P
         ! old     &'CES221  ','PICO  ', 346.,'LP  ',  65.,   4,   1,   7,       ! P/P
         &ECOCLS_ROW('CES221  ','PICO  ', 360.,'LP  ',  65.,   4,   1,   7),& ! P/P
         &ECOCLS_ROW('CES221  ','PIEN  ', 460.,'ES  ',   0.,   4,   0,   8),& ! P/
         &ECOCLS_ROW('CES221  ','ABLA2 ', 410.,'AF  ',   0.,   4,   0,   9),& ! P/
         !----------------------------------------------------------------------
         !   25 = ABLA2/VAME-BLUE                                 p. 33
         !    Subalpine fir/big huckleberry (Blue Mtns)           R6 E TP-036-92

         &ECOCLS_ROW('CES311  ','LAOC  ', 478.,'WL  ',  63.,   5,   0,   2),& ! P/P
         &ECOCLS_ROW('CES311  ','PICO  ', 319.,'LP  ',   0.,   5,   0,   7),& ! P/
         &ECOCLS_ROW('CES311  ','PIEN  ', 478.,'ES  ',  58.,   5,   0,   8),& ! P/P
         &ECOCLS_ROW('CES311  ','ABGR  ',   0.,'GF  ',  72.,   5,   0,   4),& !  /P
         &ECOCLS_ROW('CES311  ','ABLA2 ', 331.,'AF  ',  51.,   5,   1,   9),& ! P/P
         !----------------------------------------------------------------------
         !   26 = ABLA2/CLUN-BLUE                                 p. 27
         !    Subalpine fir/queen's cup beadlily                  R6 E TP-036-92

         &ECOCLS_ROW('CES314  ','LAOC  ', 513.,'WL  ',  79.,   4,   1,   2),& ! P/P
         &ECOCLS_ROW('CES314  ','PIEN  ', 586.,'ES  ',  69.,   4,   0,   8),& ! P/P
         &ECOCLS_ROW('CES314  ','ABGR  ',   0.,'GF  ',  69.,   4,   0,   4),& !  /P
         &ECOCLS_ROW('CES314  ','ABLA2 ', 520.,'AF  ',  53.,   4,   0,   9),& ! P/P
         !----------------------------------------------------------------------
         !   27 = ABLA2/VAME-WALLO                                p. 253
         !    Subalpine fir/big huckleberry (Wallowa)             R6 E TP-255-86

         &ECOCLS_ROW('CES315  ','PSME  ', 475.,'DF  ',  55.,   6,   0,   3),& ! P/P
         &ECOCLS_ROW('CES315  ','LAOC  ', 460.,'WL  ',  62.,   6,   0,   2),& ! P/P
         ! old     &'CES315  ','PICO  ', 346.,'LP  ',  82.,   6,   1,   7,       ! P/P
         &ECOCLS_ROW('CES315  ','PICO  ', 381.,'LP  ',  82.,   6,   1,   7),& ! P/P
         &ECOCLS_ROW('CES315  ','PIEN  ', 573.,'ES  ',  65.,   6,   0,   8),& ! P/P
         &ECOCLS_ROW('CES315  ','ABGR  ',   0.,'GF  ',  55.,   6,   0,   4),& !  /P
         &ECOCLS_ROW('CES315  ','ABLA2 ', 425.,'AF  ',  63.,   6,   0,   9),& ! P/P

         !---------------------------------------------------------------------
         !   28 = ABLA2/VASC-BLUE                                 p. 35
         !    Subalpine fir/grouse huckleberry (Blue Mtns)        R6 E TP-036-92

         &ECOCLS_ROW('CES411  ','PSME  ', 458.,'DF  ',   0.,   7,   0,   3),& ! P/
         &ECOCLS_ROW('CES411  ','LAOC  ', 475.,'WL  ',  46.,   7,   0,   2),& ! P/P
         ! old     &'CES411  ','PICO  ', 346.,'LP  ',  66.,   7,   1,   7,       ! P/P
         &ECOCLS_ROW('CES411  ','PICO  ', 396.,'LP  ',  66.,   7,   1,   7),& ! P/P
         &ECOCLS_ROW('CES411  ','PIEN  ', 458.,'ES  ',  53.,   7,   0,   8),& ! P/P
         &ECOCLS_ROW('CES411  ','ABGR  ',   0.,'GF  ',  61.,   7,   0,   4),& !  /P
         &ECOCLS_ROW('CES411  ','ABLA2 ', 456.,'AF  ',  44.,   7,   0,   9),& ! P/P
         &ECOCLS_ROW('CES411  ','PIAL  ',   0.,'WB  ',  19.,   7,   0,  11),& !  /P
         !---------------------------------------------------------------------
         !   29 = ABLA2/LIBO2                                     p. 29
         !    Subalpine fir/twinflower                            R6 E TP-036-92

         &ECOCLS_ROW('CES414  ','PSME  ',   0.,'DF  ',  64.,   6,   0,   3),& !  /P
         &ECOCLS_ROW('CES414  ','LAOC  ', 513.,'WL  ',  58.,   6,   0,   2),& ! P/P
         &ECOCLS_ROW('CES414  ','PICO  ',   0.,'LP  ',  66.,   6,   0,   7),& !  /P
         &ECOCLS_ROW('CES414  ','PIEN  ', 474.,'ES  ',  60.,   6,   0,   8),& ! P/P
         &ECOCLS_ROW('CES414  ','ABGR  ',   0.,'GF  ',  52.,   6,   0,   4),& !  /P
         &ECOCLS_ROW('CES414  ','ABLA2 ', 419.,'AF  ',  53.,   6,   1,   9),& ! P/P

         !---------------------------------------------------------------------
         !   30 = ABLA2/VASC/POPU                                 p. 244
         !    Subalpine fir/grouse huckleberry/skunk-leaved polem R6 E TP-255-86

         &ECOCLS_ROW('CES415  ','PSME  ', 475.,'DF  ',   0.,   6,   0,   3),& ! P/
         &ECOCLS_ROW('CES415  ','LAOC  ', 513.,'WL  ',  51.,   6,   0,   2),& ! P/P
         ! old     &'CES415  ','PICO  ', 346.,'LP  ',  70.,   6,   1,   7,       ! P/P
         &ECOCLS_ROW('CES415  ','PICO  ', 405.,'LP  ',  70.,   6,   1,   7),& ! P/P
         &ECOCLS_ROW('CES415  ','PIEN  ', 568.,'ES  ',  57.,   6,   0,   8),& ! P/P
         &ECOCLS_ROW('CES415  ','ABGR  ',   0.,'GF  ',  51.,   6,   0,   4),& !  /P
         &ECOCLS_ROW('CES415  ','ABLA2 ', 483.,'AF  ',  48.,   6,   0,   9),& ! P/P
         !---------------------------------------------------------------------
         !   31 = PICO/LIBO2                                      p. 305
         !    Lodgepole pine/twinflower                           R6 E TP-255-86

         &ECOCLS_ROW('CLF211  ','LACO  ',   0.,'WL  ',  55.,   2,   0,   2),& !  /P
         &ECOCLS_ROW('CLF211  ','PICO  ', 690.,'LP  ',  72.,   2,   1,   7),& ! C/P
         !---------------------------------------------------------------------
         !   32 = PICO/CARU-VASC                       GBA: 143   p. 34
         !    Lodgepole pine/pinegrass-grouse huckleberry         R6 AG 3-1-73

         &ECOCLS_ROW('CLG211  ','PICO  ', 395.,'LP  ',  39.,   1,   1,   7),& ! H/H
         !---------------------------------------------------------------------
         !   33 = PICO/POPR                            GBA: 195   p. 29
         !    Lodgepole pine/Kentucky bluegrass                   R6 E TP-279-87

         &ECOCLS_ROW('CLM112  ','PIPO  ', 538.,'PP  ',  97.,   1,   1,  10),& ! H/H
         !---------------------------------------------------------------------
         !   34 = PICO/CAEU                            GBA: 178   p. 41
         !    Lodgepole pine/widefruit sedge                      R6 E TP-279-87

         &ECOCLS_ROW('CLM113  ','PICO  ', 491.,'LP  ',  57.,   1,   1,   7),& ! H/H
         !---------------------------------------------------------------------
         !   35 = PICO/CAAQ                            GBA: 199   p. 43
         !    Lodgepole pine/Aquatic sedge                        R6 E TP-279-87

         &ECOCLS_ROW('CLM114  ','PICO  ', 549.,'LP  ',  45.,   1,   1,   7),& ! H/H
         !----------------------------------------------------------------------
         !   36 = PICO/VAOC2/CAEU                      GBA: 169   p. 39
         !    Lodgepole pine/bog blueberry/widefruit sedge        R6 E TP-279-87

         &ECOCLS_ROW('CLM312  ','PICO  ', 466.,'LP  ',  54.,   1,   1,   7),& ! H/H
         !----------------------------------------------------------------------
         !   37 = PICO/SPDO/FORB                       GBA: 202   p. 33
         !    Lodgepole pine/Douglas spiraea/forb                 R6 E TP-279-87

         &ECOCLS_ROW('CLM313  ','PICO  ', 558.,'LP  ',  51.,   1,   1,   7),& ! H/H
         !----------------------------------------------------------------------
         !   38 = PICO/SPDO/CAEU                       GBA: 188   p. 35
         !    Lodgepole pine/Douglas spiraea/widefruit sedge      R6 E TP-279-87

         &ECOCLS_ROW('CLM314  ','PICO  ', 519.,'LP  ',  59.,   1,   1,   7),& ! H/H
         !----------------------------------------------------------------------
         !   39 = PICO-PIEN/ELPA2                                 p. 45
         !    Lodgepole pine-Engelmann spruce/few-flow spikerush  R6 E TP-279-87

         &ECOCLS_ROW('CLM911  ','PICO  ', 495.,'LP  ',  35.,   1,   1,   7),& ! C/H
         !----------------------------------------------------------------------
         !   40 = PICO/VASC-BLUE                       GBA: 120   p. 36
         !    Lodgepole pine/grouse huckleberry (Blue Mtns)       R6 AG 3-1-73

         &ECOCLS_ROW('CLS411  ','PICO  ', 331.,'LP  ',  34.,   1,   1,   7),& ! H/H

         !---------------------------------------------------------------------
         !   41 = PICO/VASC/POPU-WALLO                            p. 250
         !    Lodgepole pine/grouse huckleberry/skunk-leav polem  R6 E TP-255-86

         &ECOCLS_ROW('CLS415  ','LAOC  ',   0.,'WL  ',  45.,   4,   0,   2),& !  /P
         &ECOCLS_ROW('CLS415  ','PICO  ', 785.,'LP  ',  61.,   4,   1,   7),& ! C/P
         &ECOCLS_ROW('CLS415  ','PIEN  ',   0.,'ES  ',  52.,   4,   0,   8),& !  /P
         &ECOCLS_ROW('CLS415  ','ABLA  ',   0.,'AF  ',  42.,   4,   0,   9),& !  /P
         !-----------------------------------------------------------------------
         !   42 = PICO/CARU                                       p. 79
         !    Lodgepole pine/pinegrass                            R6 E TP-036-92

         &ECOCLS_ROW('CLS416  ','PIPO  ',   0.,'PP  ',  78.,   4,   0,  10),& !  /P
         &ECOCLS_ROW('CLS416  ','PICO  ',   0.,'DF  ',  53.,   4,   0,   3),& !  /P
         &ECOCLS_ROW('CLS416  ','LAOC  ',   0.,'WL  ',  55.,   4,   0,   2),& !  /P
         &ECOCLS_ROW('CLS416  ','PICO  ', 279.,'LP  ',  66.,   4,   1,   7),& ! P/P
         !---------------------------------------------------------------------
         !   43 = PICO(ABGR)/VAME-LIBO2                           XXXXXXX
         !    Lodgepole pine/thinleaf huckleberry/pinegrass       XXXXXXXXXXXXXXX

         &ECOCLS_ROW('CLS5    ','PIPO  ', 456.,'PP  ',   0.,   7,   0,  10),& ! P/
         &ECOCLS_ROW('CLS5    ','PSME  ', 475.,'DF  ',  55.,   7,   0,   3),& ! P/P
         &ECOCLS_ROW('CLS5    ','LAOC  ', 463.,'WL  ',  52.,   7,   0,   2),& ! P/P
         ! old     &'CLS5    ','PICO  ', 346.,'LP  ',  67.,   7,   1,   7,       ! P/P
         &ECOCLS_ROW('CLS5    ','PICO  ', 543.,'LP  ',  67.,   7,   1,   7),& ! P/P
         &ECOCLS_ROW('CLS5    ','PIEN  ', 499.,'ES  ',  56.,   7,   0,   8),& ! P/P
         &ECOCLS_ROW('CLS5    ','ABGR  ', 645.,'GF  ',  52.,   7,   0,   4),& ! P/P
         &ECOCLS_ROW('CLS5    ','ABLA  ', 466.,'AF  ',   0.,   7,   0,   9),& ! P/

         !-----------------------------------------------------------------------
         !   44 = PICO/VAME-BLUE                       GBA: 126   p. 35
         !    Lodgepole pine/big huckleberry (Blue Mtns)          R6 AG 3-1-73

         &ECOCLS_ROW('CLS511  ','PICO  ', 348.,'LP  ',  30.,   1,   1,   7),& ! H/H
         !----------------------------------------------------------------------
         !   45 = PICO/VAME-WALLO                      GBA: 150   p. 259
         !    Lodgepole pine/big huckleberry (Wallowa)            R6 E TP-255-86

         &ECOCLS_ROW('CLS515  ','LAOC  ',   0.,'WL  ',  46.,   3,   0,   2),& !  /P
         &ECOCLS_ROW('CLS515  ','PICO  ', 414.,'LP  ',  65.,   3,   1,   7),& ! H/P
         &ECOCLS_ROW('CLS515  ','PIEN  ',   0.,'ES  ',  46.,   3,   0,   8),& !  /P
         !---------------------------------------------------------------------
         !   46 = PICO(ABGR)/ALSI                                 XXXXXXX
         !    Lodgepole pine/Sitka alders                         XXXXXXXXXXXXXXX

         &ECOCLS_ROW('CLS6    ','PSME  ', 475.,'DF  ',   0.,   5,   0,   3),& ! P/
         &ECOCLS_ROW('CLS6    ','LAOC  ', 513.,'WL  ',  59.,   5,   0,   2),& ! P/P
         &ECOCLS_ROW('CLS6    ','PICO  ', 346.,'LP  ',  65.,   5,   1,   7),& ! P/P
         &ECOCLS_ROW('CLS6    ','PIEN  ', 586.,'ES  ',   0.,   5,   0,   8),& ! P/
         &ECOCLS_ROW('CLS6    ','ABGR  ', 700.,'GF  ',   0.,   5,   0,   4),& ! P/
         !---------------------------------------------------------------------
         !   47 = TSME/VASC-WALLO                                 p. 230
         !    Mountain hemlock/grouse huckleberry (Wallowa)       R6 E TP-255-86

         &ECOCLS_ROW('CMS131  ','PICO  ', 283.,'LP  ',  68.,   4,   1,   7),& ! P/P
         &ECOCLS_ROW('CMS131  ','PIEN  ', 371.,'ES  ',   0.,   4,   0,   8),& ! P/
         &ECOCLS_ROW('CMS131  ','ABLA  ', 520.,'AF  ',   0.,   4,   0,   9),& ! P/
         &ECOCLS_ROW('CMS131  ','TSME  ', 610.,'MH  ',  16.,   4,   0,   5),& ! C/P
         !----------------------------------------------------------------------
         !   48 = TSME/VAME-WALLO                                 p. 230
         !    Mountain hemlock/big huckleberry (Wallowa)          R6 E TP-255-86

         &ECOCLS_ROW('CMS231  ','PICO  ', 283.,'LP  ',  68.,   4,   1,   7),& ! P/P
         &ECOCLS_ROW('CMS231  ','PIEN  ', 371.,'ES  ',   0.,   4,   0,   8),& ! P/
         &ECOCLS_ROW('CMS231  ','ABLA  ', 520.,'AF  ',   0.,   4,   0,   9),& ! P/
         &ECOCLS_ROW('CMS231  ','TSME  ', 745.,'MH  ',  15.,   4,   0,   5),& ! C/P

         !----------------------------------------------------------------------
         !   49 = PIPO/AGSP-BLUE                                  p. 121
         !    Ponderosa pine/bluebunch wheatgrass (Blue Mtns)     R6 E TP-036-92

         &ECOCLS_ROW('CPG111  ','PIPO  ', 166.,'PP  ',  72.,   3,   1,  10),& ! P/P
         &ECOCLS_ROW('CPG111  ','PSME  ',   0.,'DF  ',  52.,   3,   0,   3),& !  /P
         &ECOCLS_ROW('CPG111  ','ABGR  ',   0.,'GF  ',  69.,   3,   0,   4),& !  /P
         !----------------------------------------------------------------------
         !   50 = PIPO/FEID-BLUE                                  p. 119
         !    Ponderosa pine/Idaho fescue (Blue Mtns)             R6 E TP-036-92

         &ECOCLS_ROW('CPG112  ','PIPO  ', 243.,'PP  ',  74.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPG112  ','PSME  ',   0.,'DF  ',  59.,   2,   0,   3),& !  /P
         !----------------------------------------------------------------------
         !   51 = PIPO/FEID-WALLO                                 p. 378
         !    Ponderosa pine/Idaho fescue (Wallowa)               R6 E TP-255-86

         &ECOCLS_ROW('CPG131  ','PIPO  ', 259.,'PP  ',  79.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPG131  ','PSME  ',   0.,'DF  ',  57.,   2,   0,   3),& !  /P
         !----------------------------------------------------------------------
         !   52 = PIPO-AGSP-WALLO                                 p. 383
         !    Ponderosa pine/bluebunch wheatgrass (Wallowa)       R6 E TP-255-86

         &ECOCLS_ROW('CPG132  ','PIPO  ', 233.,'PP  ',  77.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPG132  ','PSME  ',   0.,'DF  ',  62.,   2,   0,   3),& !  /P
         !----------------------------------------------------------------------
         !   53 = PIPO/CARU                                       p. 107
         !    Ponderosa pine/pinegrass                            R6 E TP-036-92

         &ECOCLS_ROW('CPG221  ','PIPO  ', 456.,'PP  ',  77.,   3,   1,  10),& ! P/P
         &ECOCLS_ROW('CPG221  ','PSME  ',   0.,'DF  ',  55.,   3,   0,   3),& !  /P
         &ECOCLS_ROW('CPG221  ','ABGR  ',   0.,'GF  ',  66.,   3,   0,   4),& !  /P
         !----------------------------------------------------------------------
         !   54 = PIPO/CAGE                                       p. 109
         !    Ponderosa pine/elk sedge                            R6 E TP-036-92

         &ECOCLS_ROW('CPG222  ','PIPO  ', 251.,'PP  ',  73.,   3,   1,  10),& ! P/P
         &ECOCLS_ROW('CPG222  ','PSME  ',   0.,'DF  ',  51.,   3,   0,   3),& !  /P
         &ECOCLS_ROW('CPG222  ','PICO  ',   0.,'LP  ',  70.,   3,   0,   7),& !  /P
         !----------------------------------------------------------------------
         !   55 = PIPO/ELGL                            GBA:  85   p. 28
         !    Ponderosa pine/blue wildrye                         R6 AG 3-1-73

         &ECOCLS_ROW('CPM111  ','PIPO  ', 235.,'PP  ',  80.,   1,   1,  10),& ! H/H
         !----------------------------------------------------------------------
         !   56 = PIPO/ARTR/FEID-AGSP                             p. 117
         !    Pon pine/mtn big sagebrush/ID fescue-bluebunch whe  R6 E TP-036-92

         &ECOCLS_ROW('CPS131  ','PIPO  ', 238.,'PP  ',  73.,   1,   1,  10),& ! P/P
         !----------------------------------------------------------------------
         !   57 = PIPO/PUTR/CARO                                  p. 111
         !    Ponderosa pine/bitterbrush/Ross' sedge              R6 E TP-036-92

         &ECOCLS_ROW('CPS221  ','PIPO  ', 304.,'PP  ',  74.,   1,   1,  10),& ! P/P


         !----------------------------------------------------------------------
         !   58 = PIPO/PUTR/CAGE                                  p. 113
         !    Ponderosa pine/bitterbrush/elk sedge                R6 E TP-036-92

         &ECOCLS_ROW('CPS222  ','PIPO  ', 255.,'PP  ',  79.,   1,   1,  10),& ! P/P
         !----------------------------------------------------------------------
         !   59 = PIPO/PUTR/FEID-AGSP                             p. 115
         !    Ponderosa pine/bitterbrush/ID fescue-bluebunch whea R6 E TP-036-92

         &ECOCLS_ROW('CPS226  ','PIPO  ', 231.,'PP  ',  64.,   1,   1,  10),& ! P/P
         !----------------------------------------------------------------------
         !   60 = PIPO/CELE/CAGE                                  p. 97
         !    Ponderosa pine/mountain-mahogany/elk sedge          R6 E TP-036-92

         &ECOCLS_ROW('CPS232  ','PIPO  ', 290.,'PP  ',  65.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPS232  ','PSME  ',   0.,'DF  ',  53.,   2,   0,   3),& !  /P
         !---------------------------------------------------------------------
         !   61 = PIPO/CELE/PONE                                  p. 99
         !    Ponderosa pine/mtn-mahogany/Wheeler's bluegrass     R6 E TP-036-92

         &ECOCLS_ROW('CPS233  ','PIPO  ', 199.,'PP  ',  67.,   1,   1,  10),& ! P/P
         !---------------------------------------------------------------------
         !   62 = PIPO/CELE/FEID-AGSP                             p. 101
         !    Ponderosa pine/mtn-mahogany/ID fescue-bluebunch whe R6 E TP-036-92

         &ECOCLS_ROW('CPS234  ','PIPO  ', 196.,'PP  ',  66.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPS234  ','PSME  ',   0.,'DF  ',  51.,   2,   0,   3),& !  /P
         !---------------------------------------------------------------------
         !   63 = PIPO/SYAL-FLOOD                      GBA: 187   p. 27
         !    Ponderosa pine/common snowberry-floodplain          R6 E TP-279-87

         &ECOCLS_ROW('CPS511  ','PIPO  ', 516.,'PP  ', 101.,   1,   1,  10),& ! H/H
         !---------------------------------------------------------------------
         !   64 = PIPO/SYAL-WALLO                                 p. 372
         !    Ponderosa pine/common snowberry (Wallowa)           R6 E TP-255-86

         &ECOCLS_ROW('CPS522  ','PIPO  ', 301.,'PP  ',  85.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPS522  ','PSME  ',   0.,'DF  ',  70.,   2,   0,   3),& !  /P
         !-------------------------------------------------------------------
         !   65 = PIPO/SPBE                                       p. 377
         !    Ponderosa pine/spiraea                              R6 E TP-255-86

         &ECOCLS_ROW('CPS523  ','PIPO  ', 276.,'PP  ',  96.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPS523  ','PSME  ',   0.,'DF  ',  71.,   2,   0,   3),& !  /P
         !-----------------------------------------------------------------------
         !   66 = PIPO/SYAL                                       p. 103
         !    Ponderosa pine/common snowberry                     R6 E TP-036-92

         &ECOCLS_ROW('CPS524  ','PIPO  ', 398.,'PP  ',  81.,   2,   1,  10),& ! P/P
         &ECOCLS_ROW('CPS524  ','PSME  ',   0.,'DF  ',  56.,   2,   0,   3),& !  /P
         !-----------------------------------------------------------------------
         !   67 = PIPO/SYOR                                       p. 105
         !    Ponderosa pine/mountain snowberry                   R6 E TP-036-92

         &ECOCLS_ROW('CPS525  ','PIPO  ', 325.,'PP  ',  79.,   1,   1,  10),& ! P/P


         !----------------------------------------------------------------------
         !   68 = ABGR/TABR/CLUN                                  p. 51
         !    Grand fir/Pacific yew/queen's cup beadlily          R6 E TP-036-92

         &ECOCLS_ROW('CWC811  ','PIEN  ', 533.,'ES  ',  76.,   2,   1,   8),& ! P/P
         &ECOCLS_ROW('CWC811  ','ABGR  ', 700.,'GF  ',  69.,   2,   0,   4),& ! P/P
         !----------------------------------------------------------------------
         !   69 = ABGR/TABR/LIBO2                                 p. 53
         !    Grand fir/Pacific yew/twinflower                    R6 E TP-036-92

         &ECOCLS_ROW('CWC812  ','PSME  ', 475.,'DF  ',  76.,   4,   0,   3),& ! P/P
         &ECOCLS_ROW('CWC812  ','LAOC  ', 378.,'WL  ',   0.,   4,   0,   2),& ! P/
         &ECOCLS_ROW('CWC812  ','PIEN  ', 374.,'ES  ',  66.,   4,   1,   8),& ! P/P
         &ECOCLS_ROW('CWC812  ','ABGR  ', 700.,'GF  ',  90.,   4,   0,   4),& ! P/P
         !---------------------------------------------------------------------
         !   70 = ABGR/LIBO2                                      p. 298
         !    Grand fir/twinflower                                R6 E TP-255-86

         &ECOCLS_ROW('CWF311  ','PIPO  ',   0.,'PP  ', 104.,   6,   0,  10),& !  /P
         &ECOCLS_ROW('CWF311  ','PSME  ', 475.,'DF  ',  60.,   6,   0,   3),& ! P/P
         &ECOCLS_ROW('CWF311  ','LAOC  ', 511.,'WL  ',  60.,   6,   0,   2),& ! P/P
         ! old     &'CWF311  ','PICO  ', 346.,'LP  ',  73.,   6,   1,   7,       ! P/P
         &ECOCLS_ROW('CWF311  ','PICO  ', 380.,'LP  ',  73.,   6,   1,   7),& ! P/P
         &ECOCLS_ROW('CWF311  ','PIEN  ',   0.,'ES  ',  59.,   6,   0,   8),& !  /P
         &ECOCLS_ROW('CWF311  ','ABGR  ', 700.,'GF  ',  59.,   6,   0,   4),& ! P/P

         !---------------------------------------------------------------------
         !   71 = ABGR/LIBO2-BLUE                                 p. 59
         !    Grand fir/twinflower (Blue Mtns)                    R6 E TP-036-92

         &ECOCLS_ROW('CWF312  ','PIPO  ', 456.,'PP  ',  92.,   7,   0,  10),& ! P/P
         &ECOCLS_ROW('CWF312  ','PSME  ', 475.,'DF  ',  62.,   7,   0,   3),& ! P/P
         &ECOCLS_ROW('CWF312  ','LAOC  ', 463.,'WL  ',  58.,   7,   0,   2),& ! P/P
         ! old     &'CWF312  ','PICO  ', 346.,'LP  ',  72.,   7,   1,   7,       ! P/P
         &ECOCLS_ROW('CWF312  ','PICO  ', 543.,'LP  ',  72.,   7,   1,   7),& ! P/P
         &ECOCLS_ROW('CWF312  ','PIEN  ', 499.,'ES  ',  53.,   7,   0,   8),& ! P/P
         &ECOCLS_ROW('CWF312  ','ABGR  ', 645.,'GF  ',  56.,   7,   0,   4),& ! P/P
         &ECOCLS_ROW('CWF312  ','ABLA  ', 466.,'AF  ',   0.,   7,   0,   9),& ! P/
         !---------------------------------------------------------------------
         !   72 = ABGR/CLUN-WALLO                                 p. 279
         !    Grand fir/queen's cup (Wallowa)                     R6 E TP-255-86

         &ECOCLS_ROW('CWF421  ','PIPO  ', 456.,'PP  ', 111.,   7,   0,  10),& ! P/P
         &ECOCLS_ROW('CWF421  ','PSME  ', 475.,'DF  ',  69.,   7,   0,   3),& ! P/P
         &ECOCLS_ROW('CWF421  ','LAOC  ', 455.,'WL  ',  79.,   7,   0,   2),& ! P/P
         ! old     &'CWF421  ','PICO  ', 346.,'LP  ',  81.,   7,   1,   7,       ! P/P
         &ECOCLS_ROW('CWF421  ','PICO  ', 428.,'LP  ',  81.,   7,   1,   7),& ! P/P
         &ECOCLS_ROW('CWF421  ','PIEN  ', 586.,'ES  ',  72.,   7,   0,   8),& ! P/P
         &ECOCLS_ROW('CWF421  ','ABGR  ', 700.,'GF  ',  74.,   7,   0,   4),& ! P/P
         &ECOCLS_ROW('CWF421  ','PIM03 ',   0.,'WP  ',  40.,   7,   0,   1),& !  /P

         !----------------------------------------------------------------------
         !   73 = ABCO/CLUN                            GBA: 316   p. 47
         !    White fir/queencup beadlily                         R6 E TP-279-87

         &ECOCLS_ROW('CWF431  ','PSME  ', 872.,'DF  ',  77.,   1,   1,   3),& ! H/H
         !----------------------------------------------------------------------
         !   74 = ABGR/TRCA3                                      p. 49
         !    Grand fir/false bugbane                             R6 E TP-036-92

         &ECOCLS_ROW('CWF512  ','PSME  ',   0.,'DF  ',  75.,   4,   0,   3),& !  /P
         &ECOCLS_ROW('CWF512  ','LAOC  ', 498.,'WL  ',   0.,   4,   0,   2),& ! P/
         &ECOCLS_ROW('CWF512  ','PIEN  ', 485.,'ES  ',  72.,   4,   1,   8),& ! P/P
         &ECOCLS_ROW('CWF512  ','ABGR  ', 693.,'GF  ',  79.,   4,   0,   4),& ! P/P
         !---------------------------------------------------------------------
         !   75 = ABGR/GYDR                                       p. 45
         !    Grand fir/oakfern                                   R6 E TP-036-92

         &ECOCLS_ROW('CWF611  ','ABGR  ', 691.,'GF  ',  79.,   1,   1,   4),& ! P/P
         !---------------------------------------------------------------------
         !   76 = ABGR/POMU-ASCA3                                 p. 47
         !    Grand fir/sword fern-ginger                         R6 E TP-036-92

         &ECOCLS_ROW('CWF612  ','LAOC  ', 438.,'WL  ',  79.,   3,   1,   2),& ! P/P
         &ECOCLS_ROW('CWF612  ','PIEN  ', 586.,'ES  ',   0.,   3,   0,   8),& ! P/
         &ECOCLS_ROW('CWF612  ','ABGR  ', 608.,'GF  ',  78.,   3,   0,   4),& ! P/P

         !---------------------------------------------------------------------
         !   77 = ABGR/CAGE-BLUE                                  p. 73
         !    Grand fir/elk sedge (Blue mtns)                     R6 E TP-036-92

         &ECOCLS_ROW('CWG111  ','PIPO  ', 263.,'PP  ',  81.,   6,   1,  10),& ! P/P
         &ECOCLS_ROW('CWG111  ','PSME  ', 376.,'DF  ',  56.,   6,   0,   3),& ! P/P
         &ECOCLS_ROW('CWG111  ','LAOC  ',   0.,'WL  ',  64.,   6,   0,   2),& !  /P
         &ECOCLS_ROW('CWG111  ','PICO  ',   0.,'LP  ',  70.,   6,   0,   7),& !  /P
         &ECOCLS_ROW('CWG111  ','PIEN  ',   0.,'ES  ',  68.,   6,   0,   8),& !  /P
         &ECOCLS_ROW('CWG111  ','ABGR  ', 700.,'GF  ',  50.,   6,   0,   4),& ! P/P

         !---------------------------------------------------------------------
         !   78 = ABGR/CARU                                       p. 320
         !    Grand fir/pinegrass                                 R6 E TP-255-86

         &ECOCLS_ROW('CWG112  ','PIPO  ', 456.,'PP  ',  90.,   5,   1,  10),& ! P/P
         &ECOCLS_ROW('CWG112  ','PSME  ', 475.,'DF  ',  60.,   5,   0,   3),& ! P/P
         &ECOCLS_ROW('CWG112  ','LAOC  ',   0.,'WL  ',  55.,   5,   0,   2),& !  /P
         &ECOCLS_ROW('CWG112  ','PIEN  ',   0.,'ES  ',  75.,   5,   0,   8),& !  /P
         &ECOCLS_ROW('CWG112  ','ABGR  ',   0.,'GF  ',  56.,   5,   0,   4),& !  /P
         !---------------------------------------------------------------------
         !   79 = ABGR/CARU-BLUE                                  p. 71
         !    Grand fir/pinegrass (Blue mtns)                     R6 E TP-036-92

         &ECOCLS_ROW('CWG113  ','PIPO  ', 395.,'PP  ',  80.,   5,   1,  10),& ! P/P
         &ECOCLS_ROW('CWG113  ','PSME  ', 446.,'DF  ',  56.,   5,   0,   3),& ! P/P
         &ECOCLS_ROW('CWG113  ','LAOC  ', 384.,'WL  ',  59.,   5,   0,   2),& ! P/P
         ! old    &'CWG113  ','PICO  ', 346.,'LP  ',  76.,   5,   0,   7,       ! P/P
         &ECOCLS_ROW('CWG113  ','PICO  ', 384.,'LP  ',  76.,   5,   0,   7),& ! P/P
         &ECOCLS_ROW('CWG113  ','ABGR  ', 555.,'GF  ',  52.,   5,   0,   4),& ! P/P
         !-------------------------------------------------------------------
         !   80 = ABGR/BRVU                                       p. 67
         !    Grand fir/Columbia brome                            R6 E TP-036-92

         &ECOCLS_ROW('CWG211  ','LAOC  ', 513.,'WL  ',  79.,   4,   1,   2),& ! P/P
         &ECOCLS_ROW('CWG211  ','PIEN  ', 586.,'ES  ',   0.,   4,   0,   8),& ! P/
         &ECOCLS_ROW('CWG211  ','ABGR  ', 700.,'GF  ',  57.,   4,   0,   4),& ! P/P
         &ECOCLS_ROW('CWG211  ','ABLA  ',   0.,'AF  ',  55.,   4,   0,   9),& !  /P

         !-----------------------------------------------------------------------
         !   81 = ABGR/VAME                                       p. 290
         !    Grand fir/big hucklberry                            R6 E TP-255-86

         &ECOCLS_ROW('CWS211  ','PIPO  ', 424.,'PP  ',  86.,   6,   0,  10),& ! P/P
         &ECOCLS_ROW('CWS211  ','PSME  ', 439.,'DF  ',  66.,   6,   0,   3),& ! P/P
         &ECOCLS_ROW('CWS211  ','LAOC  ', 464.,'WL  ',  84.,   6,   0,   2),& ! P/P
         &ECOCLS_ROW('CWS211  ','PICO  ', 331.,'LP  ',  54.,   6,   1,   7),& ! P/P
         &ECOCLS_ROW('CWS211  ','PIEN  ', 586.,'ES  ',  66.,   6,   0,   8),& ! P/P
         &ECOCLS_ROW('CWS211  ','ABGR  ', 700.,'GF  ',  61.,   6,   0,   4),& ! P/P
         !-----------------------------------------------------------------------
         !   82 = ABGR/VAME-BLUE                                  p. 61
         !    Grand fir/big huckleberry                           R6 E TP-036-92

         &ECOCLS_ROW('CWS212  ','PIPO  ', 365.,'PP  ',  79.,   7,   0,  10),& ! P/P
         &ECOCLS_ROW('CWS212  ','PSME  ', 475.,'DF  ',  61.,   7,   0,   3),& ! P/P
         &ECOCLS_ROW('CWS212  ','LAOC  ', 513.,'WL  ',  57.,   7,   0,   2),& ! P/P
         &ECOCLS_ROW('CWS212  ','PICO  ', 298.,'LP  ',  68.,   7,   1,   7),& ! P/P
         &ECOCLS_ROW('CWS212  ','PIEN  ', 426.,'ES  ',  67.,   7,   0,   8),& ! P/P
         &ECOCLS_ROW('CWS212  ','ABGR  ', 569.,'GF  ',  60.,   7,   0,   4),& ! P/P
         &ECOCLS_ROW('CWS212  ','ABLA  ', 515.,'AF  ',   0.,   7,   0,   9),& ! P/
         !----------------------------------------------------------------------
         !   83 = ABGR/SPBE                                       p. 315
         !    Grand fir/spiraea                                   R6 E TP-255-86

         &ECOCLS_ROW('CWS321  ','PIPO  ', 456.,'PP  ',  92.,   4,   1,  10),& ! P/P
         &ECOCLS_ROW('CWS321  ','PSME  ', 475.,'DF  ',  58.,   4,   0,   3),& ! P/P
         &ECOCLS_ROW('CWS321  ','PICO  ',   0.,'LP  ',  74.,   4,   0,   7),& !  /P
         &ECOCLS_ROW('CWS321  ','ABGR  ',   0.,'GF  ',  65.,   4,   0,   4),& !  /P

         !----------------------------------------------------------------------
         !   84 = ABGR/SPBE-BLUE                                  p. 69
         !    Grand fir/birchleaf spiraea                         R6 E TP-036-92

         &ECOCLS_ROW('CWS322  ','PIPO  ', 319.,'PP  ',  82.,   4,   0,  10),& ! P/P
         &ECOCLS_ROW('CWS322  ','PSME  ', 248.,'DF  ',  57.,   4,   1,   3),& ! P/P
         &ECOCLS_ROW('CWS322  ','PICO  ',   0.,'LP  ',  60.,   4,   0,   7),& !  /P
         &ECOCLS_ROW('CWS322  ','ABGR  ', 443.,'GF  ',  49.,   4,   0,   4),& ! P/P
         !---------------------------------------------------------------------
         !   85 = ABGR/AGGL-PHMA                                  p. 325
         !    Grand fir/Rocky Mountain maple-ninebark             R6 E TP-255-86

         &ECOCLS_ROW('CWS412  ','PIPO  ',   0.,'PP  ', 107.,   4,   0,  10),& !  /P
         &ECOCLS_ROW('CWS412  ','PSME  ', 475.,'DF  ',  66.,   4,   1,   3),& ! P/P
         &ECOCLS_ROW('CWS412  ','LAOC  ', 444.,'WL  ',  79.,   4,   0,   2),& ! P/P
         &ECOCLS_ROW('CWS412  ','ABGR  ', 628.,'GF  ',  65.,   4,   0,   4),& ! P/P
         !---------------------------------------------------------------------
         !   86 = ABGR/ACGL                                       p. 55
         !    Grand fir/Rocky Mountain maple                      R6 E TP-036-92

         &ECOCLS_ROW('CWS541  ','PSME  ', 301.,'DF  ',  70.,   4,   1,   3),& ! P/P
         &ECOCLS_ROW('CWS541  ','LAOC  ', 439.,'WL  ',   0.,   4,   0,   2),& ! P/
         &ECOCLS_ROW('CWS541  ','PIEN  ', 405.,'ES  ',   0.,   4,   0,   8),& ! P/
         &ECOCLS_ROW('CWS541  ','ABGR  ', 576.,'GF  ',  71.,   4,   0,   4),& ! P/P

         !---------------------------------------------------------------------
         !   87 = ABGR/VASC                                       p. 65
         !    Grand fir/grouse huckleberry                        R6 E TP-036-92

         &ECOCLS_ROW('CWS811  ','PIPO  ', 215.,'PP  ', 101.,   6,   0,  10),& ! P/P
         &ECOCLS_ROW('CWS811  ','PSME  ', 343.,'DF  ',  59.,   6,   0,   3),& ! P/P
         &ECOCLS_ROW('CWS811  ','LAOC  ', 380.,'WL  ',  61.,   6,   0,   2),& ! P/P
         ! old     &'CWS811  ','PICO  ', 346.,'LP  ',  65.,   6,   1,   7,       ! P/P
         &ECOCLS_ROW('CWS811  ','PICO  ', 370.,'LP  ',  65.,   6,   1,   7),& ! P/P
         &ECOCLS_ROW('CWS811  ','PIEN  ',   0.,'ES  ',  43.,   6,   0,   8),& ! P/P
         &ECOCLS_ROW('CWS811  ','ABGR  ', 460.,'GF  ',  48.,   6,   0,   4),& ! P/P
         !----------------------------------------------------------------------
         !   88 = ABGR/VASC-LIBO2                                 p. 63
         !    Grand fir/grouse huckleberry-twinflower             R6 E TP-036-92

         &ECOCLS_ROW('CWS812  ','PIPO  ',   0.,'PP  ',  81.,   7,   0,  10),& !  /P
         &ECOCLS_ROW('CWS812  ','PSME  ', 434.,'DF  ',  56.,   7,   0,   3),& ! P/P
         &ECOCLS_ROW('CWS812  ','LAOC  ', 316.,'WL  ',  56.,   7,   1,   2),& ! P/P
         ! old    &'CWS812  ','PICO  ', 346.,'LP  ',  75.,   7,   0,   7,       ! P/P
         &ECOCLS_ROW('CWS812  ','PICO  ', 413.,'LP  ',  75.,   7,   0,   7),& ! P/P
         &ECOCLS_ROW('CWS812  ','PIEN  ', 436.,'ES  ',  70.,   7,   0,   8),& ! P/P
         &ECOCLS_ROW('CWS812  ','ABGR  ', 618.,'GF  ',  56.,   7,   0,   4),& ! P/P
         &ECOCLS_ROW('CWS812  ','ABLA  ', 230.,'AF  ',   0.,   7,   0,   9),& ! P/
         !----------------------------------------------------------------------
         !   89 = ABGR/ACGL                                       p. 310
         !    Grand fir/Rocky Mountain maple                      R6 E TP-255-86

         &ECOCLS_ROW('CWS912  ','PIPO  ', 456.,'PP  ',   0.,   4,   0,  10),& ! P/P
         &ECOCLS_ROW('CWS912  ','PSME  ', 475.,'DF  ',  67.,   4,   1,   3),& ! P/P
         &ECOCLS_ROW('CWS912  ','LAOC  ',   0.,'WL  ',  64.,   4,   0,   2),& !  /P
         &ECOCLS_ROW('CWS912  ','ABGR  ', 700.,'GF  ',  69.,   4,   0,   4),& ! P/P

         !---------------------------------------------------------------------
         !   90 = POTR/ELGL                            GBA: 168   p. 61
         !    Quaking aspen/blue wildrye                          R6 E TP-279-87

         &ECOCLS_ROW('HQM121  ','PICO  ', 464.,'LP  ',  55.,   1,   1,   7),& ! H/H
         !---------------------------------------------------------------------
         !   91 = POTR-PICO/SPDO/CAEU                  GBA: 232   p. 63
         !    Q aspen-lodgepole pine/Doug spiraea/widefruit sedge R6 E TP-279-87

         &ECOCLS_ROW('HQM411  ','PICO  ', 640.,'LP  ',  59.,   1,   1,   7),& ! H/H
         !---------------------------------------------------------------------
         !   92 = POTR/SYAL/ELGL                       GBA: 216   p. 59
         !    Quaking aspen/common snowberry/blue wildrye         R6 E TP-279-87

         &ECOCLS_ROW('HQS221  ','PIPO  ', 596.,'PP  ', 101.,   1,   1,  10)] ! H/H

  !-----------------------------------------------------------------------
  ! CA, OC: formerly ECOCLS_CA (ca/ecocls_ca_mod.f90; upstream ca/ecocls.f)
  !-----------------------------------------------------------------------
  !  THE MAX SDI VALUES FOR THE FOLLOWING PLANT ASSOCIATIONS ARE FROM
  !  AN R6 ALL CVS DATA STUDY, JUNE 2008: 3,4,6-8,10,11,13,14,16-24,
  !  26-28,30-32,36,38,39,41,43-48,50,53,56,58,59,61,62,65-90
  type(ECOCLS_ROW), parameter :: ECOCLS_CA(90) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA     SCIEN         ALPHA        NUM  SITE FVS  PLANT
         !       ECO       SITE     MAX  SITE  SITE  IN   SPP  SEQ  ASSOCIATION
         !      CLASS      SPEC     SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE
         !-----------------------------------------------------------------------

         !    1 =  CDC411 = PSME-ABCO-PIJE             GBA:       p.
         !    Douglas-fir-white fir-Jeffrey pine

         &ECOCLS_ROW('CDC411  ','PSME  ', 899.,'DF  ',  85.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    2 =  CDC412 = PSME-ABCO-PIPO             GBA:       p.
         !    Douglas-fir-white fir-ponderosa pine

         &ECOCLS_ROW('CDC412  ','PSME  ',1155.,'DF  ',  87.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    3 =  CDC421 = PSME-ABCO                  GBA:       p.
         !    Douglas-fir-white fir

         &ECOCLS_ROW('CDC421  ','PSME  ', 720.,'DF  ',  72.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    4 =  CDC431 = PSME-ABCO/HODI             GBA:       p.
         !    Douglas-fir-white fir/creambush oceanspray

         &ECOCLS_ROW('CDC431  ','PSME  ', 765.,'DF  ',  96.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    5 =  CDC432 = PSME-ABCO/BENE             GBA:       p.
         !    Douglas-fir-white fir/dwarf Oregongrape

         &ECOCLS_ROW('CDC432  ','PSME  ',1193.,'DF  ',  93.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    6 =  CDC511 = PSME-PIPO                  GBA:       p.
         !    Douglas-fir-ponderosa pine

         &ECOCLS_ROW('CDC511  ','PSME  ', 735.,'DF  ', 101.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    7 =  CDC521 = PSME-PIJE                  GBA:       p.
         !    Douglas-fir-Jeffrey pine

         &ECOCLS_ROW('CDC521  ','PSME  ', 595.,'DF  ',  71.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    8 =  CDF911 = PSME/DEPAUPERATE           GBA:       p.
         !    Douglas-fir/depauperate

         &ECOCLS_ROW('CDF911  ','PSME  ', 670.,'DF  ',  70.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !    9 =  CDH111 = PSME-LIDE3/GASH            GBA:       p.
         !    Douglas-fir-tanoak/salal

         &ECOCLS_ROW('CDH111  ','PSME  ', 845.,'DF  ',  86.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   10 =  CDH112 = PSME/RHMA                  GBA:       p.
         !    Douglas-fir/Pacific rhododendron

         &ECOCLS_ROW('CDH112  ','PSME  ', 800.,'DF  ',  92.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   11 =  CDH121 = PSME-LIDE3-PILA            GBA:       p.
         !    Douglas-fir-tanoak-sugar pine

         &ECOCLS_ROW('CDH121  ','PSME  ', 720.,'DF  ',  97.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   12 =  CDH131 = PSME-LIDE3                 GBA:       p.
         !    Douglas-fir-tanoak

         &ECOCLS_ROW('CDH131  ','PSME  ',1098.,'DF  ',  81.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   13 =  CDH141 = PSME-LIDE3-QUCH            GBA:       p.
         !    Douglas-fir-tanoak-canyon live oak

         &ECOCLS_ROW('CDH141  ','PSME  ', 780.,'DF  ',  86.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   14 =  CDH142 = PSME-LIDE3/RHDI            GBA:       p.
         !    Douglas-fir-tanoak/poison oak

         &ECOCLS_ROW('CDH142  ','PSME  ',1050.,'DF  ',  82.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   15 =  CDH511 = PSME-QUSA                  GBA:       p.
         !    Douglas-fir-Sadler oak

         &ECOCLS_ROW('CDH511  ','PSME  ',1087.,'DF  ',  95.,   1,   1,   7),&

         !-----------------------------------------------------------------------
         !   16 =  CDS111 = PSME/RHDI-BEPI             GBA:       p.
         !    Douglas-fir/poison oak-Piper's Oregongrape

         &ECOCLS_ROW('CDS111  ','PSME  ', 655.,'DF  ',  77.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   17 =  CDS112 = PSME/RHDI                  GBA:       p.
         !    Douglas-fir/poison oak

         &ECOCLS_ROW('CDS112  ','PSME  ', 630.,'DF  ',  67.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   18 =  CDS511 = PSME/BENE                  GBA:       p.
         !    Douglas-fir/dwarf Oregongrape

         &ECOCLS_ROW('CDS511  ','PSME  ', 635.,'DF  ',  93.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   19 =  CDS521 = PSME/BERE                  GBA:       p.
         !    Douglas-fir/creeping Oregongrape

         &ECOCLS_ROW('CDS521  ','PSME  ', 670.,'DF  ',  85.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   20 =  CHC111 = TSHE-CHLA                  GBA:       p.
         !    Western hemlock-Port-Orford-cedar

         &ECOCLS_ROW('CHC111  ','PSME  ',1215.,'DF  ', 117.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   21 =  CHC412 = TSHE-THPL/HIGH ELEV        GBA:       p.
         !    Western hemlock-western redcedar/high elevation

         &ECOCLS_ROW('CHC412  ','PSME  ', 945.,'DF  ', 108.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   22 =  CHC461 = TSHE-THPL                  GBA:       p.
         !    Western hemlock-western redcedar

         &ECOCLS_ROW('CHC461  ','PSME  ',1105.,'DF  ', 146.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   23 =  CHC611 = TSHE-ABCO                  GBA:       p.
         !    Western hemlock-white fir

         &ECOCLS_ROW('CHC611  ','PSME  ', 890.,'DF  ', 119.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   24 =  CHH111 = TSHE-UMCA                  GBA:       p.
         !    Western hemlock-California laurel

         &ECOCLS_ROW('CHH111  ','PSME  ', 650.,'DF  ', 106.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   25 =  CHH511 = TSHE-QUSA                  GBA:       p.
         !    Western hemlock-Sadler oak

         &ECOCLS_ROW('CHH511  ','PSME  ',1152.,'DF  ', 108.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   26 =  CHS131 = TSHE/GASH (SWO)            GBA:       p.
         !    Western hemlock/salal

         &ECOCLS_ROW('CHS131  ','PSME  ',1050.,'DF  ',  61.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   27 =  CHS331 = TSHE/RHMA (SWO)            GBA:       p.
         !    Western hemlock/Pacific rhododendron

         &ECOCLS_ROW('CHS331  ','PSME  ',1145.,'DF  ', 102.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   28 =  CMF211 = TSME/POPU                  GBA:       p.
         !    Mountain hemlock/skunkleaf polemonium

         &ECOCLS_ROW('CMF211  ','ABMAS ', 555.,'SH  ',  74.,   1,   1,   6),&
         !-----------------------------------------------------------------------
         !   29 =  CPC411 = PIPO-PSME                  GBA:       p.
         !    Ponderosa pine-Douglas-fir

         &ECOCLS_ROW('CPC411  ','PSME  ', 720.,'DF  ',  76.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   30 =  CPC511 = PIJE-PIMO                  GBA:       p.
         !    Jeffrey pine-western white pine

         &ECOCLS_ROW('CPC511  ','PIJE  ', 420.,'JP  ',  52.,   1,   1,  15),&

         !-----------------------------------------------------------------------
         !   31 =  CPG141 = PIJE/FEID                  GBA:       p.
         !    Jeffrey pine/Idaho fescue

         &ECOCLS_ROW('CPG141  ','PIJE  ', 200.,'JP  ',  57.,   1,   1,  15),&
         !-----------------------------------------------------------------------
         !   32 =  CPH411 = PIJE-QUVA                  GBA:       p.
         !    Jeffrey pine-huckleberry oak

         &ECOCLS_ROW('CPH411  ','PIJE  ', 470.,'JP  ',  60.,   1,   1,  15),&
         !-----------------------------------------------------------------------
         !   33 =  CPS321 = PIJE/CEPU                  GBA:       p.
         !    Jeffrey pine/dwarf ceanothus

         &ECOCLS_ROW('CPS321  ','PIJE  ', 364.,'JP  ',  58.,   1,   1,  15),&
         !-----------------------------------------------------------------------
         !   34 =  CPS611 = PIJE/GRASS                 GBA:       p.
         !    Jeffrey pine/grass

         &ECOCLS_ROW('CPS611  ','PIJE  ', 340.,'JP  ',  57.,   1,   1,  15),&
         !-----------------------------------------------------------------------
         !   35 =  CQF111 = PIMO/XETE                  GBA:       p.
         !    Western white pine/beargrass

         &ECOCLS_ROW('CQF111  ','ABCO  ', 436.,'WF  ',  33.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   36 =  CRF211 = ABMAS/POPU                 GBA:       p.
         !    Shasta red fir/skunkleaf polemonium

         &ECOCLS_ROW('CRF211  ','ABMAS ', 675.,'SH  ',  57.,   1,   1,   6),&
         !-----------------------------------------------------------------------
         !   37 =  CRF311 = ABMAS/SHEEP                GBA:       p.
         !    Shasta red fir/sheep    (grazing destroyed understory plants)

         &ECOCLS_ROW('CRF311  ','ABMAS ', 319.,'SH  ',  50.,   1,   1,   6),&
         !-----------------------------------------------------------------------
         !   38 =  CRH111 = ABMAS-QUSA                 GBA:       p.
         !    Shasta red fir-Sadler oak

         &ECOCLS_ROW('CRH111  ','ABMAS ', 470.,'SH  ',  81.,   1,   1,   6),&
         !-----------------------------------------------------------------------
         !   39 =  CRS211 = ABMAS/SYMO                 GBA:       p.
         !    Shasta red fir/creeping snowberry

         &ECOCLS_ROW('CRS211  ','ABMAS ', 755.,'SH  ',  91.,   1,   1,   6),&
         !-----------------------------------------------------------------------
         !   40 =  CTH111 = CHLA-QUVA                  GBA:       p.
         !    Port-Orford-cedar-huckleberry oak

         &ECOCLS_ROW('CTH111  ','PSME  ',1309.,'DF  ',  87.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   41 =  CTH211 = CHLA-ACMA                  GBA:       p.
         !    Port-Orford-cedar-bigleaf maple

         &ECOCLS_ROW('CTH211  ','PSME  ', 760.,'DF  ',  87.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   42 =  CTS111 = CHLA/BENE/ACTR             GBA:       p.
         !    Port-Orford-cedar/dwarf Oregongrape/vanillaleaf

         &ECOCLS_ROW('CTS111  ','PSME  ',1348.,'DF  ',  85.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   43 =  CTS112 = CHLA/BENE/LIBOL            GBA:       p.
         !    Port-Orford-cedar/dwarf Oregongrape/western twinflower

         &ECOCLS_ROW('CTS112  ','PSME  ', 370.,'DF  ',  92.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   44 =  CTS211 = CHLA/GASH                  GBA:       p.
         !    Port-Orford-cedar/salal

         &ECOCLS_ROW('CTS211  ','PSME  ', 990.,'DF  ',  83.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   45 =  CTS311 = CHLA/GABU                  GBA:       p.
         !    Port-Orford-cedar/box-leaved silktassle

         &ECOCLS_ROW('CTS311  ','PSME  ', 660.,'DF  ',  87.,   1,   1,   7),&

         !-----------------------------------------------------------------------
         !   46 =  CWC221 = ABCO-PSME                  GBA:       p.
         !    White fir-Douglas-fir

         &ECOCLS_ROW('CWC221  ','PSME  ', 815.,'DF  ',  92.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   47 =  CWC231 = ABCO-PSME/BENE             GBA:       p.
         !    White fir-Douglas-fir/dwarf Oregongrape

         &ECOCLS_ROW('CWC231  ','PSME  ', 785.,'DF  ',  95.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   48 =  CWC232 = ABCO-PSME/HODI             GBA:       p.
         !    White fir-Douglas-fir/creambush oceanspray

         &ECOCLS_ROW('CWC232  ','PSME  ', 675.,'DF  ',  89.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   49 =  CWC233 = ABCO-PSME/DEPAUPERATE      GBA:       p.
         !    White fir-Douglas-fir/depauperate

         &ECOCLS_ROW('CWC233  ','PSME  ', 988.,'DF  ',  78.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   50 =  CWC241 = ABCO-PIPO                  GBA:       p.
         !    White fir-ponderosa pine

         &ECOCLS_ROW('CWC241  ','PSME  ', 930.,'DF  ',  84.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   51 =  CWC521 = ABCO-PIBR/VAME             GBA:       p.
         !    White fir-Brewer spruce/thin-leaved huckleberry

         &ECOCLS_ROW('CWC521  ','PSME  ', 899.,'DF  ',  57.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   52 =  CWC522 = ABCO-PIBR/GAOV             GBA:       p.
         !    White fir-Brewer spruce/slender salal

         &ECOCLS_ROW('CWC522  ','PSME  ', 874.,'DF  ',  95.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   53 =  CWC523 = ABCO-PIBR/CHUM             GBA:       p.
         !    White fir-Brewer spruce/western prince's-pine

         &ECOCLS_ROW('CWC523  ','PSME  ', 335.,'DF  ',  69.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   54 =  CWC611 = ABCO-CHLA                  GBA:       p.
         !    White fir-Port-Orford-cedar

         &ECOCLS_ROW('CWC611  ','PSME  ',1399.,'DF  ',  99.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   55 =  CWC612 = ABCO-CHLA/DEPAUPERATE      GBA:       p.
         !    White fir-Port-Orford-cedar/depauperate

         &ECOCLS_ROW('CWC612  ','PSME  ',1399.,'DF  ',  99.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   56 =  CWC721 = ABCO-ABMAS/RIBES           GBA:       p.
         !    White fir-Shasta red fir/currant

         &ECOCLS_ROW('CWC721  ','ABCO  ', 665.,'WF  ',  77.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   57 =  CWC722 = ABCO-ABMAS/ROGY            GBA:       p.
         !    White fir-Shasta red fir/baldhip rose

         &ECOCLS_ROW('CWC722  ','PSME  ',1349.,'DF  ',  89.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   58 =  CWC723 = ABCO-ABMAS/SYMO            GBA:       p.
         !    White fir-Shasta red fir/creeping snowberry

         &ECOCLS_ROW('CWC723  ','PSME  ', 945.,'DF  ',  81.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   59 =  CWC811 = ABCO-TABR                  GBA:       p.
         !    White fir-Pacific yew

         &ECOCLS_ROW('CWC811  ','PSME  ', 695.,'DF  ',  96.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   60 =  CWC911 = ABCO-CHNO                  GBA:       p.
         !    White fir-Alaska cedar

         &ECOCLS_ROW('CWC911  ','ABCO  ',1641.,'WF  ',  65.,   1,   1,   4),&

         !-----------------------------------------------------------------------
         !   61 =  CWF911 = ABCO/HERB                  GBA:       p.
         !    White fir/herb

         &ECOCLS_ROW('CWF911  ','PSME  ', 670.,'DF  ',  89.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   62 =  CWH312 = ABCO-LIDE3                 GBA:       p.
         !    White fir-tanoak

         &ECOCLS_ROW('CWH312  ','PSME  ', 815.,'DF  ',  93.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   63 =  CWH413 = ABCO-ACGL                  GBA:       p.
         !    White fir-Rocky Mountain maple

         &ECOCLS_ROW('CWH413  ','PSME  ', 654.,'DF  ', 108.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   64 =  CWH511 = ABCO-QUSA/CHUM             GBA:       p.
         !    White fir-Sadler oak/western prince's-pine

         &ECOCLS_ROW('CWH511  ','PSME  ',1337.,'DF  ',  93.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   65 =  CWH521 = ABCO-QUSA/BENE-PAMY        GBA:       p.
         !    White fir-Sadler oak/dwarf Oregongrape-Oregon boxwood

         &ECOCLS_ROW('CWH521  ','PSME  ', 470.,'DF  ',  96.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   66 =  CWH522 = ABCO-QUSA/BENE             GBA:       p.
         !    White fir-Sadler oak/dwarf Oregongrape

         &ECOCLS_ROW('CWH522  ','PSME  ', 560.,'DF  ', 105.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   67 =  CWH531 = ABCO-QUSA-CACH             GBA:       p.
         !    White fir-Sadler oak-golden chinquapin

         &ECOCLS_ROW('CWH531  ','PSME  ', 810.,'DF  ',  94.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   68 =  CWS331 = ABCO/SYMO                  GBA:       p.
         !    White fir/creeping snowberry

         &ECOCLS_ROW('CWS331  ','PSME  ', 695.,'DF  ',  92.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   69 =  CWS523 = ABCO/BENE                  GBA:       p.
         !    White fir/dwarf Oregongrape

         &ECOCLS_ROW('CWS523  ','PSME  ', 900.,'DF  ', 101.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   70 =  HTC111 = LIDE3-SESE2                GBA:       p.
         !    Tanoak-coast redwood

         &ECOCLS_ROW('HTC111  ','PSME  ', 820.,'DF  ', 125.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   71 =  HTC211 = LIDE3-TSHE                 GBA:       p.
         !    Tanoak-western hemlock

         &ECOCLS_ROW('HTC211  ','PSME  ', 870.,'DF  ', 103.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   72 =  HTC311 = LIDE3-CHLA                 GBA:       p.
         !    Tanoak-Port-Orford-cedar

         &ECOCLS_ROW('HTC311  ','PSME  ', 890.,'DF  ',  98.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   73 =  HTC411 = LIDE3-ABCO-ACCI            GBA:       p.
         !    Tanoak-white fir-vine maple

         &ECOCLS_ROW('HTC411  ','PSME  ', 865.,'DF  ',  90.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   74 =  HTC412 = LIDE3-ABCO                 GBA:       p.
         !    Tanoak-white fir

         &ECOCLS_ROW('HTC412  ','PSME  ', 970.,'DF  ',  99.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   75 =  HTH111 = LIDE3-QUCH                 GBA:       p.
         !    Tanoak-canyon live oak

         &ECOCLS_ROW('HTH111  ','PSME  ', 735.,'DF  ',  96.,   1,   1,   7),&

         !-----------------------------------------------------------------------
         !   76 =  HTH112 = LIDE3-QUCH/BENE            GBA:       p.
         !    Tanoak-canyon live oak/dwarf Oregongrape

         &ECOCLS_ROW('HTH112  ','PSME  ', 650.,'DF  ',  83.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   77 =  HTH211 = LIDE3-UMCA                 GBA:       p.
         !    Tanoak-California laurel

         &ECOCLS_ROW('HTH211  ','PSME  ', 810.,'DF  ', 110.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   78 =  HTH311 = LIDE3-ACCI                 GBA:       p.
         !    Tanoak-vine maple

         &ECOCLS_ROW('HTH311  ','PSME  ', 595.,'DF  ', 104.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   79 =  HTS111 = LIDE3/VAOV2-GASH           GBA:       p.
         !    Tanoak/evergreen huckleberry-salal

         &ECOCLS_ROW('HTS111  ','PSME  ', 910.,'DF  ', 107.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   80 =  HTS112 = LIDE3/VAOV2                GBA:       p.
         !    Tanoak/evergreen huckleberry

         &ECOCLS_ROW('HTS112  ','PSME  ', 915.,'DF  ', 116.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   81 =  HTS221 = LIDE3/RHMA                 GBA:       p.
         !    Tanoak/Pacific rhododendron

         &ECOCLS_ROW('HTS221  ','PSME  ', 830.,'DF  ', 111.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   82 =  HTS222 = LIDE3/RHMA-VAOV2           GBA:       p.
         !    Tanoak/Pacific rhododendron-evergreen huckleberry

         &ECOCLS_ROW('HTS222  ','PSME  ', 815.,'DF  ',  93.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   83 =  HTS223 = LIDE3/RHMA-GASH            GBA:       p.
         !    Tanoak/Pacific rhododendron-salal

         &ECOCLS_ROW('HTS223  ','PSME  ', 840.,'DF  ',  68.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   84 =  HTS311 = LIDE3/BENE                 GBA:       p.
         !    Tanoak/dwarf Oregongrape

         &ECOCLS_ROW('HTS311  ','PSME  ', 805.,'DF  ',  95.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   85 =  HTS312 = LIDE3/BENE-RHDI            GBA:       p.
         !    Tanoak/dwarf Oregongrape-poison oak

         &ECOCLS_ROW('HTS312  ','PSME  ', 785.,'DF  ',  96.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   86 =  HTS321 = LIDE3/GASH                 GBA:       p.
         !    Tanoak/salal

         &ECOCLS_ROW('HTS321  ','PSME  ', 970.,'DF  ', 102.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   87 =  HTS331 = LIDE3/GASH-RHMA            GBA:       p.
         !    Tanoak/salal-Pacific rhododendron

         &ECOCLS_ROW('HTS331  ','PSME  ', 610.,'DF  ',  90.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   88 =  HTS341 = LIDE3/GASH-BENE            GBA:       p.
         !    Tanoak/salal-dwarf Oregongrape

         &ECOCLS_ROW('HTS341  ','PSME  ', 935.,'DF  ', 109.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   89 =  HTS411 = LIDE3/RHDI-LOHI            GBA:       p.
         !    Tanoak/poison oak-hairy honeysuckle

         &ECOCLS_ROW('HTS411  ','PSME  ', 730.,'DF  ',  79.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   90 =  HTS511 = LIDE3/RHCA                 GBA:       p.
         !    Tanoak/California coffeeberry

         &ECOCLS_ROW('HTS511  ','PSME  ', 450.,'DF  ',  50.,   1,   1,   7)]

  !-----------------------------------------------------------------------
  ! EC: formerly ECOCLS_EC (ec/ecocls_ec_mod.f90; upstream ec/ecocls.f)
  !-----------------------------------------------------------------------
  !  THE MAX SDI VALUES FOR THE FOLLOWING PLANT ASSOCIATIONS ARE FROM
  !  AN R6 ALL CVS DATA STUDY, JUNE 2008: 1,2,5-8,11-13,15,17,21,22,
  !  24-33,36-40,42,43,45-54,56,57,59-62,64-72,74,76-78,80,82,84-86,
  !  88-95,97-99,101,102,104,106,107,109-111,114,117-119,123,125,126,
  !  129-140,142-146,148-150,152,153
  type(ECOCLS_ROW), parameter :: ECOCLS_EC(155) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA     SCIEN         ALPHA        NUM  SITE FVS  PLANT
         !       ECO       SITE     MAX  SITE  SITE  IN   SPP  SEQ  ASSOCIATION
         !      CLASS      SPEC     SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE
         !-----------------------------------------------------------------------
         !    1 = PIAL/CARU                            GBA: 101   p. 262
         !    Whitebark pine/pinegrass                            PNW-GTR-360

         &ECOCLS_ROW('CAG112  ','PSME  ', 625.,'DF  ',  25.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    2 = PIAL/VASC/LUHI                       GBA:  65   p. 248
         !    Whitebark pine/grouse huckleberry/smooth woodrush   PNW-GTR-359

         &ECOCLS_ROW('CAS311  ','ABLA2 ', 700.,'AF  ',  45.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !    3 = THPL-ABGR/ACTR                       GBA: 308   p. 115
         !    Western redcedar-grand fir/vanilla leaf             R6 E TP-004-88

         &ECOCLS_ROW('CCF211  ','PSME  ', 850.,'DF  ',  72.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !    4 = THPL/ACTR                            GBA: 368   p. 93
         !    Western redcedar/vanilla leaf                       R6 E TP-006-88

         &ECOCLS_ROW('CCF212  ','ABGR  ',1016.,'GF  ',  71.,   1,   1,   6),&
         !----------------------------------------------------------------------
         !    5 = THPL/CLUN                            GBA: 317   p. 246
         !    Western redcedar/queencup beadily                   PNW-GTR-360

         &ECOCLS_ROW('CCF221  ','PSME  ', 840.,'DF  ',  64.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    6 = THPL/ARNU3                           GBA: 380   p. 240
         !    Western redcedar/wild sarsaparilla                  PNW-GTR-360

         &ECOCLS_ROW('CCF222  ','PSME  ', 670.,'DF  ',  69.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    7 = THPL/OPHO                            GBA: 473   p. 251
         !    Western redcedar/devil's club                       PNW-GTR-360

         &ECOCLS_ROW('CCS211  ','THPL  ', 775.,'RC  ',  96.,   1,   1,   5),&
         !-----------------------------------------------------------------------
         !    8 = THPL/VAME                            GBA: 180   p. 256
         !    Western redcedar/big huckleberry                    PNW-GTR-360

         &ECOCLS_ROW('CCS311  ','PSME  ', 815.,'DF  ',  63.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    9 = PSME/PEFR3                           GBA:  83   p. 82
         !    Douglas-fir/shrubby penstemon                       PNW-GTR-359

         &ECOCLS_ROW('CDF411  ','PSME  ', 229.,'DF  ',  58.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   10 = PSME/ARUV-OKAN                       GBA: 120   p. 27
         !    Douglas-fir/bearberry (Okanogan)                    R6 E 132b-83

         &ECOCLS_ROW('CDG123  ','PSME  ', 331.,'DF  ',  38.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   11 = PSME/CARU-O&C                        GBA: 173   p. 49
         !    Douglas-fir/pinegrass (Okanogan & Colville)         PNW-GTR-360

         &ECOCLS_ROW('CDG131  ','PSME  ', 530.,'DF  ',  58.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   12 = PSME/CAGE-WEN                        GBA: 220   p. 60
         !    Douglas-fir/elk sedge (Wenatchee)                   PNW-GTR-359

         &ECOCLS_ROW('CDG132  ','PSME  ', 550.,'DF  ',  69.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   13 = PSME/CARU-AGSP                       GBA: 115   p. 64
         !    Douglas-fir/pinegrass-bluebunch wheatgrass          PNW-GTR-359

         &ECOCLS_ROW('CDG134  ','PSME  ', 430.,'DF  ',  61.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   14 = PSME/CAGE                            GBA: 160   p. 51
         !    Douglas-fir/elk sedge                               R6 E TP-004-88

         &ECOCLS_ROW('CDG141  ','PSME  ', 442.,'DF  ',  55.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   15 = PIPO-PSME/AGSP                       GBA:  73   p. 44
         !    Ponderosa pine-Douglas-fir/bluebunch wheatgrass     PNW-GTR-360

         &ECOCLS_ROW('CDG311  ','PIPO  ', 270.,'PP  ',  79.,   1,   1,  10),&

         !-----------------------------------------------------------------------
         !   16 = PSME/FEOC                            GBA: 235   p. 55
         !    Douglas-fir/western fescue                          R6 E TP-004-88

         &ECOCLS_ROW('CDG321  ','PSME  ', 649.,'DF  ',  67.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   17 = PSME/AGSP-WEN                        GBA:  79   p. 58
         !    Douglas-fir/bluebunch wheatgrass (Wenatchee)        PNW-GTR-359

         &ECOCLS_ROW('CDG322  ','PSME  ', 235.,'DF  ',  39.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   18 = PSME/AGSP-ASDE                       GBA:  68   p. 80
         !    Douglas-fir/bluebunch wheatgrass-podfern            PNW-GTR-359

         &ECOCLS_ROW('CDG323  ','PSME  ', 188.,'DF  ',  58.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   19 = PSME/HODI/CAGE                       GBA: 245   p. 59
         !    Douglas-fir/oceanspray/elk sedge                    R6 E TP-004-88

         &ECOCLS_ROW('CDS231  ','PSME  ', 676.,'DF  ',  80.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   20 = PSME/ACCI/FEOC                       GBA: 261   p. 45
         !    Douglas-fir/vine maple/western fescue               R6 E TP-006-88

         &ECOCLS_ROW('CDS241  ','PSME  ', 720.,'DF  ',  76.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   21 = PSME/PAMY-OKAN                       GBA: 225   p. 41
         !    Douglas-fir/pachistima (Okanogan)                   R6 E 132b-83

         &ECOCLS_ROW('CDS411  ','PSME  ', 630.,'DF  ',  59.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   22 = PSME/PAMY/CARU                       GBA: 173   p. 81
         !    Douglas-fir/pachistima/pinegrass                    PNW-GTR-359

         &ECOCLS_ROW('CDS412  ','PSME  ', 450.,'DF  ',  57.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   23 = PSME/ARUV-PUTR                       GBA:  84   p. 24
         !    Douglas-fir/bearberry-bitterbrush                   R6 E 132b-83

         &ECOCLS_ROW('CDS631  ','PSME  ', 232.,'DF  ',  45.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   24 = PSME/SYOR-O&C                        GBA: 126   p. 71
         !    Douglas-fir/Mt. snowberry (Okanogan and Colville)   PNW-GTR-360

         &ECOCLS_ROW('CDS632  ','PSME  ', 400.,'DF  ',  54.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   25 = PSME/SYAL                            GBA: 234   p. 66
         !    Douglas-fir/common snowberry                        PNW-GTR-360

         &ECOCLS_ROW('CDS633  ','PSME  ', 475.,'DF  ',  81.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   26 = PSME/SYAL-WEN                        GBA: 244   p. 72
         !    Douglas-fir/common snowberry  (Wenatchee)           PNW-GTR-359

         &ECOCLS_ROW('CDS636  ','PSME  ', 580.,'DF  ',  80.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   27 = PSME/SYAL/AGSP                       GBA: 123   p. 74
         !    Douglas-fir/common snowberry/bluebunch wheatgrass   PNW-GTR-359

         &ECOCLS_ROW('CDS637  ','PSME  ', 325.,'DF  ',  67.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   28 = PSME/SYAL/CARU                       GBA: 208   p. 76
         !    Douglas-fir/common snowberry/pinegrass              PNW-GTR-359

         &ECOCLS_ROW('CDS638  ','PSME  ', 425.,'DF  ',  77.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   29 = PSME/SPBEL/CARU                      GBA: 177   p. 70
         !    Douglas-fir/shiny-leaf spirea/pinegrass             PNW-GTR-359

         &ECOCLS_ROW('CDS639  ','PSME  ', 550.,'DF  ',  65.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   30 = PSME/SPBEL                           GBA: 151   p. 82
         !    Douglas-fir/shiny-leaf spirea                       PNW-GTR-359

         &ECOCLS_ROW('CDS640  ','PSME  ', 555.,'DF  ',  68.,   1,   1,   3),&

         !---------------------------------------------------------------------
         !   31 = PSME/ARUV-WEN                        GBA: 173   p. 80
         !    Douglas-fir/bearberry  (Wenatchee)                  PNW-GTR-359

         &ECOCLS_ROW('CDS653  ','PSME  ', 460.,'DF  ',  37.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   32 = PSME/ARUV-PUTR                       GBA:  67   p. 81
         !    Douglas-fir/bearberry-bitterbrush                   PNW-GTR-359

         &ECOCLS_ROW('CDS654  ','PSME  ', 375.,'DF  ',  51.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   33 = PSME/ARUV/CARU                       GBA: 103   p. 80
         !    Douglas-fir/bearberry/pinegrass                     PNW-GTR-359

         &ECOCLS_ROW('CDS655  ','PSME  ', 370.,'DF  ',  40.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   34 = PSME/SYAL-MTH                        GBA: 278   p. 67
         !    Douglas-fir/common snowberry (Mt Hood)              R6 E TP-004-88

         &ECOCLS_ROW('CDS661  ','PSME  ', 767.,'DF  ',  84.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   35 = PSME/ARNE                            GBA: 405   p. 63
         !    Douglas-fir/pinemat manzanita                       R6 E TP-004-88

         &ECOCLS_ROW('CDS662  ','PSME  ',1118.,'DF  ',  51.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   36 = PSME/PUTR                            GBA: 101   p. 82
         !    Douglas-fir/bitterbursh                             PNW-GTR-359

         &ECOCLS_ROW('CDS673  ','PSME  ', 525.,'DF  ',  50.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   37 = PSME/PUTR/AGSP                       GBA: 145   p. 66
         !    Douglas-fir/bitterbursh/bluebunch wheatgrass        PNW-GTR-359

         &ECOCLS_ROW('CDS674  ','PSME  ', 305.,'DF  ',  62.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   38 = PSME/PUTR/CARU                       GBA: 153   p. 68
         !    Douglas-fir/bitterbrush/pinegrass                   PNW-GTR-359

         &ECOCLS_ROW('CDS675  ','PSME  ', 370.,'DF  ',  58.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   39 = PSME/PHMA-O&C                        GBA: 220   p. 55
         !    Douglas-fir/ninebark (Okanogan & Colville)          PNW-GTR-360

         &ECOCLS_ROW('CDS715  ','PSME  ', 470.,'DF  ',  63.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   40 = PSME/PHMA-LIBOL                      GBA: 178   p. 61
         !    Douglas-fir/ninebark-twinflower                     PNW-GTR-360

         &ECOCLS_ROW('CDS716  ','PSME  ', 600.,'DF  ',  60.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   41 = PSME/VACCI                           GBA: 144   p. 33
         !    Douglas-fir/huckleberry                             R6 E 132b-83

         &ECOCLS_ROW('CDS811  ','PSME  ', 397.,'DF  ',  51.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   42 = PSME/VACA-COL                        GBA: 191   p. 76
         !    Douglas-fir/dwarf huckleberry (Colville)            PNW-GTR-360

         &ECOCLS_ROW('CDS813  ','LAOC  ', 600.,'WL  ',  66.,   1,   1,   2),&
         !---------------------------------------------------------------------
         !   43 = PSME/VAME-COLV                       GBA: 185   p. 82
         !    Douglas-fir/big huckleberry (Colville)              PNW-GTR-360

         &ECOCLS_ROW('CDS814  ','PSME  ', 585.,'DF  ',  66.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   44 = PSME/VACA                            GBA: 131   p. 82
         !    Douglas-fir/dwarf huckleberry                       PNW-GTR-359

         &ECOCLS_ROW('CDS831  ','PSME  ', 362.,'DF  ',  60.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   45 = PSME/VAME-WEN                        GBA: 117   p. 83
         !    Douglas-fir/big huckleberry (Wenatchee)             PNW-GTR-359

         &ECOCLS_ROW('CDS832  ','PSME  ', 530.,'DF  ',  53.,   1,   1,   3),&

         !----------------------------------------------------------------------
         !   46 = PSME/VAMY/CARU                       GBA: 166   p. 83
         !    Douglas-fir/low huckleberry/pinegrass               PNW-GTR-359

         &ECOCLS_ROW('CDS833  ','PSME  ', 265.,'DF  ',  48.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   47 = ABLA2/XETE                           GBA: 222   p. 178
         !    Subalpine fir/beargrass                             PNW-GTR-360

         &ECOCLS_ROW('CEF111  ','ABLA2 ', 905.,'AF  ',  54.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   48 = ABLA2/LIBOL-O&C                      GBA: 202   p. 141
         !    Subalpine fir/twinflower (Okanogan & Colville)      PNW-GTR-360

         &ECOCLS_ROW('CEF211  ','ABLA2 ', 685.,'AF  ',  80.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   49 = ABLA2/LIBOL-WEN                      GBA: 298   p. 234
         !    Subalpine fir/twinflower (Wenatchee)                PNW-GTR-359

         &ECOCLS_ROW('CEF222  ','PIEN  ', 700.,'ES  ',  90.,   1,   1,   8),&
         !----------------------------------------------------------------------
         !   50 = ABLA2/CLUN                           GBA: 278   p. 131
         !    Subalpine fir/queencup beadily                      PNW-GTR-360

         &ECOCLS_ROW('CEF421  ','ABLA2 ', 650.,'AF  ',  87.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   51 = ABLA2/TRCA3                          GBA: 242   p. 157
         !    Subalpine fir/false bugbane                         PNW-GTR-360

         &ECOCLS_ROW('CEF422  ','ABLA2 ', 745.,'AF  ',  87.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   52 = ABLA2/COCA                           GBA: 199   p. 136
         !    Subalpine fir/bunchberry dogwood                    PNW-GTR-360

         &ECOCLS_ROW('CEF423  ','ABLA2 ', 675.,'AF  ',  75.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   53 = ABLA2/ARLA-POPU                      GBA: 261   p. 214
         !    Subalpine fir/broadleaf arnica-skunkleaf polemonium PNW-GTR-359

         &ECOCLS_ROW('CEF424  ','ABLA2 ', 880.,'AF  ',  65.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   54 = ABLA2/LUHI-WEN                       GBA: 264   p. 218
         !    Subalpine fir/smooth woodrush (Wenatchee)           PNW-GTR-359

         &ECOCLS_ROW('CEG121  ','ABLA2 ', 785.,'AF  ',  65.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   55 = ABLA2/CARU-WEN                       GBA: 199   p. 216
         !    Subalpine fir/pinegrass  (Wenatchee)                PNW-GTR-359

         &ECOCLS_ROW('CEG310  ','ABLA2 ', 549.,'AF  ',  73.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   56 = ABLA2/CARU-O&C                       GBA: 199   p. 126
         !    Subalpine fir/pinegrass (Okanogan & Colville)       PNW-GTR-360

         &ECOCLS_ROW('CEG311  ','ABLA2 ', 655.,'AF  ',  77.,   1,   1,   9),&
         !---------------------------------------------------------------------
         !   57 = PIEN/EQAR                            GBA: 191   p. 184
         !    Engelmann spruce/horsetail                          PNW-GTR-360

         &ECOCLS_ROW('CEM211  ','PIEN  ', 535.,'ES  ',  72.,   1,   1,   8),&
         !---------------------------------------------------------------------
         !   58 = ABLA2/PAMY-OKAN                      GBA: 138   p. 52
         !    Subalpine fir/pachistima (Okanogan)                 R6 E 132b-83

         &ECOCLS_ROW('CES111  ','ABLA2 ', 381.,'AF  ',  90.,   1,   1,   9),&
         !---------------------------------------------------------------------
         !   59 = ABLA2/PAMY-WEN                       GBA: 254   p. 234
         !    Subalpine fir/pachistima (Wenatchee)                PNW-GTR-359

         &ECOCLS_ROW('CES113  ','PIEN  ', 820.,'ES  ', 111.,   1,   1,   8),&
         !--------------------------------------------------------------------
         !   60 = ABLA2/RHAL-XETE                      GBA: 211   p. 152
         !    Subalpine fir/Cascades azalea-beargrass             PNW-GTR-360

         &ECOCLS_ROW('CES210  ','ABLA2 ', 790.,'AF  ',  56.,   1,   1,   9),&

         !-------------------------------------------------------------------
         !   61 = ABLA2/RHAL                           GBA: 176   p. 220
         !    Subalpine fir/Cascade azalea                        PNW-GTR-359

         &ECOCLS_ROW('CES211  ','ABLA2 ', 790.,'AF  ',  52.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   62 = ABLA2/RHAL/LUHI                      GBA: 198   p. 222
         !    Subalpine fir/Cascade azalea/smooth woodrush        PNW-GTR-359

         &ECOCLS_ROW('CES213  ','ABLA2 ', 665.,'AF  ',  60.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   63 = ABLA2/VACCI                          GBA: 185   p. 46
         !    Subalpine fir/huckleberry                           R6 E 132b-83

         &ECOCLS_ROW('CES312  ','ABLA2 ', 511.,'AF  ', 102.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   64 = ABLA2/VAME-COLV                      GBA: 259   p. 168
         !    Subalpine fir/big huckleberry (Colville)            PNW-GTR-360

         &ECOCLS_ROW('CES313  ','ABLA2 ', 700.,'AF  ',  76.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   65 = ABLA2/VAME-WEN                       GBA: 265   p. 235
         !    Subalpine fir/big huckleberry (Wenatchee)           PNW-GTR-359

         &ECOCLS_ROW('CES342  ','PSME  ', 810.,'DF  ',  73.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   66 = ABLA2/VASC-O&C                       GBA: 239   p. 173
         !    Subalpine fir/grouse huckleberry (Okan & Colv)      PNW-GTR-360

         &ECOCLS_ROW('CES412  ','ABLA2 ', 780.,'AF  ',  63.,   1,   1,   9),&
         !---------------------------------------------------------------------
         !   67 = ABLA2/VASC/CARU-OKAN                 GBA: 133   p. 236
         !    Subalpine fir/grouse huckleberry/pinegrass (Okan)   PNW-GTR-359

         &ECOCLS_ROW('CES413  ','PIEN  ', 670.,'ES  ',  62.,   1,   1,   8),&
         !---------------------------------------------------------------------
         !   68 = ABLA2/VACA                           GBA:  96   p. 235
         !    Subalpine fir/dwarf huckleberry                     PNW-GTR-359

         &ECOCLS_ROW('CES422  ','PICO  ', 620.,'LP  ',  94.,   1,   1,   7),&
         !----------------------------------------------------------------------
         !   69 = ABLA2/RULA                           GBA: 276   p. 224
         !    Subalpine fir/dwarf bramble                         PNW-GTR-359

         &ECOCLS_ROW('CES423  ','ABLA2 ', 785.,'AF  ',  90.,   1,   1,   9),&
         !----------------------------------------------------------------------
         !   70 = ABLA2/VASC/ARLA                      GBA: 249   p. 230
         !    Subalpine fir/grouse huckleberry/broadleaf arnica   PNW-GTR-359

         &ECOCLS_ROW('CES424  ','ABLA2 ', 785.,'AF  ',  51.,   1,   1,   9),&
         !---------------------------------------------------------------------
         !   71 = ABLA2/VASC/LUHI                      GBA: 146   p. 232
         !    Subalpine fir/grouse huckleberry/smooth woodrush    PNW-GTR-359

         &ECOCLS_ROW('CES425  ','ABLA2 ', 720.,'AF  ',  65.,   1,   1,   9),&
         !---------------------------------------------------------------------
         !   72 = ABLA2/VASC-WEN                       GBA: 423   p. 228
         !    Subalpine fir/grouse huckleberry (Wenatchee)        PNW-GTR-359

         &ECOCLS_ROW('CES426  ','PSME  ', 720.,'DF  ',  69.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   73 = ABAM/TITRU                           GBA: 447   p. 168
         !    Pacific silver fir/coolwort foamflower              PNW-GTR-359

         &ECOCLS_ROW('CFF162  ','ABAM  ',1234.,'SF  ', 143.,   1,   1,   4),&
         !---------------------------------------------------------------------
         !   74 = ABAM/ACTR-WEN                        GBA: 294   p. 158
         !    Pacific silver fir/vanilla leaf  (Wenatchee)        PNW-GTR-359

         &ECOCLS_ROW('CFF254  ','ABAM  ', 935.,'SF  ', 112.,   1,   1,   4),&
         !--------------------------------------------------------------------
         !   75 = ABAM/VAAL-WEN                        GBA: 316   p. 170
         !    Pacific Silver fir/Alaska huckleberry (Wenatchee)   PNW-GTR-359

         &ECOCLS_ROW('CFS232  ','ABAM  ', 872.,'SF  ', 104.,   1,   1,   4),&

         !---------------------------------------------------------------------
         !   76 = ABAM/VAME/CLUN-WEN                   GBA: 254   p. 172
         !    Silver fir/big huckleberry/queencup beadlily (Wen)  PNW-GTR-359

         &ECOCLS_ROW('CFS233  ','ABAM  ',1070.,'SF  ',  79.,   1,   1,   4),&
         !---------------------------------------------------------------------
         !   77 = ABAM/VAME-PYSE                       GBA: 241   p. 174
         !    Pacific silver fir/big huckleberry-sidebells pyrola PNW-GTR-359

         &ECOCLS_ROW('CFS234  ','ABAM  ', 840.,'SF  ',  62.,   1,   1,   4),&
         !--------------------------------------------------------------------
         !   78 = ABAM/MEFE-WEN                        GBA: 342   p. 160
         !    Pacific silver fir/rusty menziesia (Wenatchee)      PNW-GTR-359

         &ECOCLS_ROW('CFS542  ','ABAM  ', 915.,'SF  ',  84.,   1,   1,   4),&
         !---------------------------------------------------------------------
         !   79 = ABAM/RHAL-OKAN                       GBA: 234   p. 75
         !    Pacific silver fir/Cascade azalea (Okanogan)        R6 E 132b-83

         &ECOCLS_ROW('CFS553  ','ABAM  ', 646.,'SF  ',  45.,   1,   1,   4),&
         !---------------------------------------------------------------------
         !   80 = ABAM/RHAL-VAME-WEN                   GBA: 268   p. 164
         !    Pac silver fir/Cascade azalea-big huckleberry (Wen) PNW-GTR-359

         &ECOCLS_ROW('CFS556  ','ABLA2 ', 940.,'AF  ',  40.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   81 = ABAM/PAMY                            GBA: 281   p. 75
         !    Pacific silver fir/pachistima                       R6 E 132b-83

         &ECOCLS_ROW('CFS558  ','PSME  ', 776.,'DF  ',  65.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   82 = ABAM/ACCI                            GBA: 306   p. 156
         !    Pacific silver fir/vine maple                       PNW-GTR-359

         &ECOCLS_ROW('CFS621  ','ABAM  ', 550.,'SF  ', 104.,   1,   1,   4),&
         !----------------------------------------------------------------------
         !   83 = TSHE-ABGR/CLUN                       GBA: 289   p. 111
         !    Western hemlock-grand fir/queencup beadlily         R6 E TP-004-88

         &ECOCLS_ROW('CHC311  ','ABGR  ', 798.,'GF  ',  81.,   1,   1,   6),&
         !----------------------------------------------------------------------
         !   84 = TSHE/ACTR-WEN                        GBA: 271   p. 138
         !   Western hemlock/vanilla leaf (Wenatchee)             PNW-GTR-359

         &ECOCLS_ROW('CHF223  ','PSME  ', 675.,'DF  ',  73.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   85 = TSHE/CLUN                            GBA: 285   p. 204
         !   Western hemlock/queencup beadlily                    PNW-GTR-360

         &ECOCLS_ROW('CHF311  ','PSME  ', 835.,'DF  ',  69.,   1,   1,   3),&
         !--------------------------------------------------------------------
         !   86 = TSHE/ARNU3                           GBA: 287   p. 199
         !    Western hemlock/wild sarsaparilla                   PNW-GTR-360

         &ECOCLS_ROW('CHF312  ','PSME  ', 775.,'DF  ',  75.,   1,   1,   3),&
         !--------------------------------------------------------------------
         !   87 = TSHE/ASCA3                           GBA: 454   p. 142
         !    Western hemlock/wild ginger                         PNW-GTR-359

         &ECOCLS_ROW('CHF313  ','PSME  ',1253.,'DF  ',  85.,   1,   1,   3),&
         !----------------------------------------------------------------------
         !   88 = TSHE/GYDR                            GBA: 506   p. 209
         !    Western hemlock/oak-fern                            PNW-GTR-360

         &ECOCLS_ROW('CHF422  ','PSME  ', 900.,'DF  ',  83.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   89 = TSHE/XETE-COLV                       GBA: 362   p. 226
         !    Western hemlock/beargrass (Colville)                PNW-GTR-360

         &ECOCLS_ROW('CHF521  ','PIEN  ', 830.,'ES  ',  90.,   1,   1,   8),&
         !----------------------------------------------------------------------
         !   90 = TSHE/BENE-WEN                        GBA: 214   p. 144
         !    Western hemlock/Cascade Oregon grape (Wenatchee)    PNW-GTR-359

         &ECOCLS_ROW('CHS142  ','PSME  ', 810.,'DF  ',  82.,   1,   1,   3),&

         !---------------------------------------------------------------------
         !   91 = TSHE/PAMY/CLUN                       GBA: 230   p. 146
         !    Western hemlock/pachistima/queencup beadlily        PNW-GTR-359

         &ECOCLS_ROW('CHS143  ','PSME  ', 855.,'DF  ',  74.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   92 = TSHE/ARNE                            GBA: 147   p. 140
         !    Western hemlock/pinemat manzanita                   PNW-GTR-359

         &ECOCLS_ROW('CHS144  ','PSME  ', 705.,'DF  ',  52.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   93 = TSHE/ACCI/ACTR-WEN                   GBA: 183   p. 132
         !    Western hemlock/vine maple/vanilla leaf (Wenatchee) PNW-GTR-359

         &ECOCLS_ROW('CHS225  ','PSME  ', 565.,'DF  ',  87.,   1,   1,   3),&
         !-------------------------------------------------------------------
         !   94 = TSHE/ACCI/ASCA3                      GBA: 315   p. 134
         !    Western hemlock/vine maple/wild ginger              PNW-GTR-359

         &ECOCLS_ROW('CHS226  ','PSME  ', 720.,'DF  ',  86.,   1,   1,   3),&
         !------------------------------------------------------------------
         !   95 = TSHE/ACCI/CLUN                       GBA: 249   p. 136
         !    Western hemlock/vine maple/queencup beadlily        PNW-GTR-359

         &ECOCLS_ROW('CHS227  ','ABGR  ', 630.,'GF  ',  86.,   1,   1,   6),&
         !----------------------------------------------------------------
         !   96 = TSHE/RUPE                            GBA: 409   p. 221
         !    Western hemlock/five-leaved bramble                 PNW-GTR-360

         &ECOCLS_ROW('CHS411  ','PIEN  ',1129.,'ES  ', 103.,   1,   1,   8),&
         !--------------------------------------------------------------------
         !   97 = TSHE/MEFE                            GBA: 310   p. 215
         !    Western hemlock/rusty menziesia                     PNW-GTR-360

         &ECOCLS_ROW('CHS711  ','PSME  ', 765.,'DF  ',  71.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !   98 = PICO/SHCA                            GBA: 162   p. 267
         !    Lodgepole pine/russet buffaloberry                  PNW-GTR-360

         &ECOCLS_ROW('CLS521  ','PICO  ', 530.,'LP  ',  96.,   1,   1,   7),&
         !--------------------------------------------------------------------
         !   99 = TSME/XETE-VAMY                       GBA: 245   p. 202
         !    Mountain hemlock/beargrass-low huckleberry          PNW-GTR-359

         &ECOCLS_ROW('CMF131  ','TSME  ', 775.,'OT  ',  23.,   1,   1,  11),&
         !--------------------------------------------------------------------
         !  100 = TSME/LUHI                            GBA: 197   p. 184
         !    Mountain hemlock/smooth woodrush                    PNW-GTR-359

         &ECOCLS_ROW('CMG221  ','TSME  ', 544.,'OT  ',  24.,   1,   1,  11),&
         !--------------------------------------------------------------------
         !  101 = TSME/VASC/LUHI                       GBA: 530   p. 200
         !    Mountain hemlock/grouse huckleberry/smooth woodrush PNW-GTR-359

         &ECOCLS_ROW('CMS121  ','TSME  ', 650.,'OT  ',  23.,   1,   1,  11),&
         !---------------------------------------------------------------------
         !  102 = TSME/RULA                            GBA: 257   p. 194
         !    Mountain hemlock/dwarf bramble                      PNW-GTR-359

         &ECOCLS_ROW('CMS122  ','ABAM  ', 940.,'SF  ',  79.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !  103 = TSME/MEFE-VAAL                       GBA: 269   p. 186
         !    Mountain hemlock/rusty menziesia-Alaska huckleberry PNW-GTR-359

         &ECOCLS_ROW('CMS256  ','ABAM  ', 742.,'SF  ',  94.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !  104 = TSME/MEFE-VAME                       GBA: 302   p. 188
         !    Mountain hemlock/rusty menziesia-big huckleberry    PNW-GTR-359

         &ECOCLS_ROW('CMS257  ','ABAM  ',1115.,'SF  ', 102.,   1,   1,   4),&
         !----------------------------------------------------------------------
         !  105 = TSME/VAAL-WEN                        GBA: 410   p. 196
         !    Mountain hemlock/Alaska huckleberry (Wenatchee)     PNW-GTR-359

         &ECOCLS_ROW('CMS258  ','TSME  ',1132.,'OT  ',  28.,   1,   1,  11),&

         !-----------------------------------------------------------------------
         !  106 = TSME/VAME-WEN                        GBA: 226   p. 198
         !    Mountain hemlock/big huckleberry (Wenatchee)        PNW-GTR-359

         &ECOCLS_ROW('CMS259  ','TSME  ', 885.,'OT  ',  20.,   1,   1,  11),&
         !-----------------------------------------------------------------------
         !  107 = TSME/PHEM-VADE                       GBA: 161   p. 190
         !    Mtn hemlock/red mountain heath-Cascade huckleberry  PNW-GTR-359

         &ECOCLS_ROW('CMS354  ','ABLA2 ', 780.,'AF  ',  53.,   1,   1,   9),&
         !---------------------------------------------------------------------
         !  108 = TSME/RHAL-VAAL                       GBA: 196   p. 204
         !    Mountain hemlock/Cascade azalea-Alaska huckleberry  PNW-GTR-359

         &ECOCLS_ROW('CMS355  ','TSME  ', 541.,'OT  ',  26.,   1,   1,  11),&
         !----------------------------------------------------------------------
         !  109 = TSME/RHAL-VAME                       GBA: 242   p. 192
         !    Mountain hemlock/Cascades azalea-big huckleberry    PNW-GTR-359

         &ECOCLS_ROW('CMS356  ','TSME  ', 935.,'OT  ',  20.,   1,   1,  11),&
         !---------------------------------------------------------------------
         !  110 = PIPO/AGSP-WEN                        GBA:  67   p. 42
         !    Ponderosa pine/bluebunch wheatgrass (Wenatchee)     PNW-GTR-359

         &ECOCLS_ROW('CPG141  ','PIPO  ', 200.,'PP  ',  81.,   1,   1,  10),&
         !---------------------------------------------------------------------
         !  111 = PIPO/CARU-AGSP                       GBA:  65   p. 44
         !    Ponderosa pine/pinegrass-bluebunch wheatgrass       PNW-GTR-359

         &ECOCLS_ROW('CPG231  ','PIPO  ', 420.,'PP  ',  49.,   1,   1,  10),&
         !---------------------------------------------------------------------
         !  112 = PIPO-QUGA/BASA                       GBA: 119   p. 43
         !    Ponderosa pine-Or white oak/arrowleaf balsamroot    R6 E TP-004-88

         &ECOCLS_ROW('CPH211  ','PIPO  ', 328.,'PP  ',  65.,   1,   1,  10),&
         !--------------------------------------------------------------------
         !  113 = PIPO-QUGA/PUTR                       GBA: 124   p. 47
         !    Ponderosa pine-Oregon white oak/bitterbrush         R6 E TP-004-88

         &ECOCLS_ROW('CPH212  ','PIPO  ', 342.,'PP  ',  63.,   1,   1,  10),&
         !---------------------------------------------------------------------
         !  114 = PIPO/PUTR/AGSP                       GBA:  86   p. 46
         !    Ponderosa pine/bitterbursh/bluebunch wheatgrass     PNW-GTR-359

         &ECOCLS_ROW('CPS241  ','PIPO  ', 210.,'PP  ',  75.,   1,   1,  10),&
         !----------------------------------------------------------------------
         !  115 = ABGR-PIEN/SMST                       GBA: 352   p. 107
         !    Grand fir-Engelmann spruce/starry solomonseal       R6 E TP-004-88

         &ECOCLS_ROW('CWC511  ','ABGR  ', 972.,'GF  ',  90.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  116 = ABGR/LIBO2                           GBA: 257   p. 87
         !    Grand fir/twinflower                                R6 E TP-004-88

         &ECOCLS_ROW('CWF321  ','ABGR  ', 709.,'GF  ',  83.,   1,   1,   6),&
         !-------------------------------------------------------------------
         !  117 = ABGR/ARCO                            GBA: 272   p. 102
         !    Grand fir/heartleaf arnica                          PNW-GTR-359

         &ECOCLS_ROW('CWF444  ','ABGR  ', 785.,'GF  ',  72.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  118 = ABGR/TRLA2                           GBA: 337   p. 83
         !    Grand fir/starflower                                R6 E TP-004-88

         &ECOCLS_ROW('CWF521  ','ABGR  ', 810.,'GF  ',  91.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  119 = ABGR/ACTR                            GBA: 298   p. 95
         !    Grand fir/vanillaleaf                               R6 E TP-004-88

         &ECOCLS_ROW('CWF522  ','ABGR  ', 710.,'GF  ', 100.,   1,   1,   6),&
         !------------------------------------------------------------------
         !  120 = ABGR/POPU                            GBA: 346   p. 103
         !    Grand fir/skunk-leaved polemonium                   R6 E TP-004-88

         &ECOCLS_ROW('CWF523  ','ABGR  ', 955.,'GF  ',  90.,   1,   1,   6),&

         !-------------------------------------------------------------------
         !  121 = ABGR/ACTR-WEN                        GBA: 349   p. 100
         !   Grand fir/vanilla leaf (Wenatchee)                   PNW-GTR-359

         &ECOCLS_ROW('CWF524  ','ABGR  ', 963.,'GF  ',  86.,   1,   1,   6),&
         !------------------------------------------------------------------
         !  122 = ABGR/CAGE                            GBA: 258   p. 71
         !    Grand fir/elk sedge                                 R6 E TP-004-88

         &ECOCLS_ROW('CWG121  ','ABGR  ', 712.,'GF  ', 104.,   1,   1,   6),&
         !-------------------------------------------------------------------
         !  123 = ABGR/CAGE-GP                         GBA: 509   p. 53
         !    Grand fir/elk sedge (Gifford Pinchot)               R6 E TP-006-88

         &ECOCLS_ROW('CWG122  ','ABGR  ', 810.,'GF  ', 100.,   1,   1,   6),&
         !-------------------------------------------------------------------
         !  124 = ABGR/CARU                            GBA: 641   p. 49
         !    Grand fir/pinegrass                                 R6 E TP-006-88

         &ECOCLS_ROW('CWG123  ','ABGR  ',1769.,'GF  ', 112.,   1,   1,   6),&
         !-------------------------------------------------------------------
         !  125 = ABGR/CARU-WEN                        GBA: 175   p. 110
         !    Grand fir/pinegrass (Wenatchee)                     PNW-GTR-359

         &ECOCLS_ROW('CWG124  ','ABGR  ', 635.,'GF  ',  85.,   1,   1,   6),&
         !-------------------------------------------------------------------
         !  126 = ABGR/CARU-LUPIN                      GBA: 214   p. 112
         !    Grand fir/pinegrass-lupine                          PNW-GTR-359

         &ECOCLS_ROW('CWG125  ','PSME  ', 750.,'DF  ',  58.,   1,   1,   3),&
         !-------------------------------------------------------------------
         !  127 = ABGR/VAME/CLUN-COL                   GBA: 361   p. 110
         !    Grand fir/big huckleberry/queencup beadlily (Colv)  PNW-GTR-360

         &ECOCLS_ROW('CWS214  ','ABGR  ', 996.,'GF  ',  86.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !  128 = ABGR/VAME/LIBO2                      GBA: 281   p. 85
         !    Grand fir/big huckleberry/twinflower                R6 E TP-006-88

         &ECOCLS_ROW('CWS221  ','ABGR  ', 776.,'GF  ', 100.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !  129 = ABGR/VAME/CLUN                       GBA: 344   p. 89
         !    Grand fir/big huckleberry/queencup beadlily         R6 E TP-006-88

         &ECOCLS_ROW('CWS222  ','ABGR  ', 745.,'GF  ', 103.,   1,   1,   6),&
         !----------------------------------------------------------------------
         !  130 = ABGR/RUPA/DIHO                       GBA: 332   p. 81
         !    Grand fir/thimbleberry/fairy bells                  R6 E TP-006-88

         &ECOCLS_ROW('CWS223  ','ABGR  ', 455.,'GF  ', 108.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  131 = ABGR/BENE/ACTR                       GBA: 264   p. 73
         !    Grand fir/dwarf Oregon grape/vanillaleaf            R6 E TP-006-88

         &ECOCLS_ROW('CWS224  ','PSME  ', 650.,'DF  ',  69.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !  132 = ABGR/BENE                            GBA: 249   p. 106
         !    Grand fir/Cascade Oregon grape                      PNW-GTR-359

         &ECOCLS_ROW('CWS225  ','ABGR  ', 845.,'GF  ',  77.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  133 = ABGR/BENE/CARU-WEN                   GBA: 242   p. 108
         !    Grand fir/Cascade Oregon grape/pinegrass-Wenatchee  PNW-GTR-359

         &ECOCLS_ROW('CWS226  ','ABGR  ', 745.,'GF  ',  85.,   1,   1,   6),&
         !-----------------------------------------------------------------------
         !  134 = ABGR/SYMPH                           GBA: 279   p. 79
         !    Grand fir/snowberry                                 R6 E TP-004-88

         &ECOCLS_ROW('CWS331  ','ABGR  ', 695.,'GF  ',  90.,   1,   1,   6),&
         !----------------------------------------------------------------------
         !  135 = ABGR/SYMO/ACTR                       GBA: 392   p. 65
         !    Grand fir/creeping snowberry/vanillaleaf            R6 E TP-006-88

         &ECOCLS_ROW('CWS332  ','ABGR  ', 870.,'GF  ', 108.,   1,   1,   6),&

         !----------------------------------------------------------------------
         !  136 = ABGR/SPEBL/PTAQ                      GBA: 215   p. 116
         !    Grand fir/shiny-leaf spirea/bracken fern            PNW-GTR-359

         &ECOCLS_ROW('CWS335  ','ABGR  ', 655.,'GF  ',  74.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  137 = ABGR/SYAL/CARU                       GBA: 260   p. 118
         !    Grand fir/common snowberry/pinegrass                PNW-GTR-359

         &ECOCLS_ROW('CWS336  ','ABGR  ', 580.,'GF  ',  76.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  138 = ABGR/SYOR                            GBA: 233   p. 120
         !    Grand fir/mountain snowberry                        PNW-GTR-359

         &ECOCLS_ROW('CWS337  ','PSME  ', 360.,'DF  ',  70.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !  139 = ABGR/ARNE                            GBA: 156   p. 104
         !    Grand fir/pinemat manzanita                         PNW-GTR-359

         &ECOCLS_ROW('CWS338  ','PSME  ', 575.,'DF  ',  49.,   1,   1,   3),&
         !---------------------------------------------------------------------
         !  140 = ABGR/PHMA                            GBA: 240   p. 100
         !    Grand fir/ninebark                                  PNW-GTR-360

         &ECOCLS_ROW('CWS421  ','PSME  ', 575.,'DF  ',  79.,   1,   1,   3),&
         !--------------------------------------------------------------------
         !  141 = ABGR/ACGLD/CLUN                      GBA: 456   p. 95
         !    Grand fir/Douglas maple/queencup beadlilly          PNW-GTR-360

         &ECOCLS_ROW('CWS422  ','ABGR  ',1259.,'GF  ',  73.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !  142 = ABGR/HODI                            GBA: 405   p. 75
         !    Grand fir/oceanspray                                R6 E TP-004-88

         &ECOCLS_ROW('CWS531  ','ABGR  ', 860.,'GF  ',  95.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !  143 = ABGR/ACCI/ACTR                       GBA: 264   p. 91
         !    Grand fir/vine maple/vanillaleaf                    R6 E TP-004-88

         &ECOCLS_ROW('CWS532  ','ABGR  ', 780.,'GF  ',  98.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !  144 = ABGR/CACH                            GBA: 214   p. 99
         !    Grand fir/chinquapin                                R6 E TP-004-88

         &ECOCLS_ROW('CWS533  ','PSME  ', 690.,'DF  ',  57.,   1,   1,   3),&
         !-------------------------------------------------------------------
         !  145 = ABGR/HODI-GP                         GBA: 358   p. 61
         !    Grand fir/oceanspray (Gifford Pinchot)              R6 E TP-006-88

         &ECOCLS_ROW('CWS534  ','ABGR  ', 585.,'GF  ', 104.,   1,   1,   6),&
         !------------------------------------------------------------------
         !  146 = ABGR/ACCI-BEAQ/TRLA2                 GBA: 461   p. 57
         !    Grand fir/vine maple-tall Oregongrape/starflower    R6 E TP-006-88

         &ECOCLS_ROW('CWS535  ','ABGR  ', 520.,'GF  ', 116.,   1,   1,   6),&
         !------------------------------------------------------------------
         !  147 = ABGR/COCO2/ACTR                      GBA: 499   p. 69
         !    Grand fir/California hazel/vanillaleaf              R6 E TP-006-88

         &ECOCLS_ROW('CWS536  ','ABGR  ',1377.,'GF  ', 116.,   1,   1,   6),&
         !-------------------------------------------------------------------
         !  148 = ABGR/CONU/ACTR                       GBA: 329   p. 77
         !    Grand fir/pacific dogwood/vanillaleaf               R6 E TP-006-88

         &ECOCLS_ROW('CWS537  ','PSME  ', 650.,'DF  ',  64.,   1,   1,   3),&
         !-------------------------------------------------------------------
         !  149 = ABGR/ACCI-WEN                        GBA: 511   p. 94
         !    Grand fir/vine maple (Wenatchee)                    PNW-GTR-359

         &ECOCLS_ROW('CWS551  ','ABGR  ', 740.,'GF  ', 109.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !  150 = ABGR/ACCI-CHUM                       GBA: 393   p. 96
         !    Grand fir/vine maple-western prince's pine          PNW-GTR-359

         &ECOCLS_ROW('CWS552  ','ABGR  ', 695.,'GF  ', 100.,   1,   1,   6),&

         !--------------------------------------------------------------------
         !  151 = ABGR/ACCI/CLUN                       GBA: 395   p. 98
         !    Grand fir/vine maple/queencup beadlily              PNW-GTR-359

         &ECOCLS_ROW('CWS553  ','ABGR  ',1090.,'GF  ', 104.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !  152 = ABGR/HODI/CARU                       GBA: 258   p. 114
         !    Grand fir/ocean-spray/pinegrass                     PNW-GTR-359

         &ECOCLS_ROW('CWS554  ','PSME  ', 545.,'DF  ',  70.,   1,   1,   3),&
         !--------------------------------------------------------------------
         !  153 = ABGR/VACA                            GBA: 205   p. 105
         !    Grand fir/dwarf huckleberry                         PNW-GTR-360

         &ECOCLS_ROW('CWS821  ','PSME  ', 560.,'DF  ',  74.,   1,   1,   3),&
         !--------------------------------------------------------------------
         !  154 = POTR/CARU                            GBA: 189   p. 75
         !    Quaking aspen/pinegrass                             R6 E 132b-83

         &ECOCLS_ROW('HQG111  ','PICO  ', 522.,'LP  ',  84.,   1,   1,   7),&
         !--------------------------------------------------------------------
         !  155 = POTR/SYAL                            GBA: 120   p. 75
         !    Quaking aspen/common snowberry                      R6 E 132b-83

         &ECOCLS_ROW('HQS211  ','LAOC  ', 331.,'WL  ',  68.,   1,   1 ,  2)]

  !-----------------------------------------------------------------------
  ! NC: formerly ECOCLS_NC (nc/ecocls_nc_mod.f90; upstream nc/ecocls.f)
  !-----------------------------------------------------------------------
  !  THE MAX SDI VALUES FOR THE FOLLOWING PLANT ASSOCIATIONS ARE FROM
  !  AN R6 ALL CVS DATA STUDY, JUNE 2008: 3,4,6-8,10,11,13,14,16-24,
  !  26-28,30-32,36,38,39,41,43-48,50,53,56,58,59,61,62,65-90
  type(ECOCLS_ROW), parameter :: ECOCLS_NC(90) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA     SCIEN         ALPHA        NUM  SITE FVS  PLANT
         !       ECO       SITE     MAX  SITE  SITE  IN   SPP  SEQ  ASSOCIATION
         !      CLASS      SPEC     SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE
         !-----------------------------------------------------------------------

         !    1 =  CDC411 = PSME-ABCO-PIJE             GBA:       p.
         !    Douglas-fir-white fir-Jeffrey pine

         &ECOCLS_ROW('CDC411  ','PSME  ', 899.,'DF  ',  85.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    2 =  CDC412 = PSME-ABCO-PIPO             GBA:       p.
         !    Douglas-fir-white fir-ponderosa pine

         &ECOCLS_ROW('CDC412  ','PSME  ',1155.,'DF  ',  87.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    3 =  CDC421 = PSME-ABCO                  GBA:       p.
         !    Douglas-fir-white fir

         &ECOCLS_ROW('CDC421  ','PSME  ', 720.,'DF  ',  72.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    4 =  CDC431 = PSME-ABCO/HODI             GBA:       p.
         !    Douglas-fir-white fir/creambush oceanspray

         &ECOCLS_ROW('CDC431  ','PSME  ', 765.,'DF  ',  96.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    5 =  CDC432 = PSME-ABCO/BENE             GBA:       p.
         !    Douglas-fir-white fir/dwarf Oregongrape

         &ECOCLS_ROW('CDC432  ','PSME  ',1193.,'DF  ',  93.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    6 =  CDC511 = PSME-PIPO                  GBA:       p.
         !    Douglas-fir-ponderosa pine

         &ECOCLS_ROW('CDC511  ','PSME  ', 735.,'DF  ', 101.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    7 =  CDC521 = PSME-PIJE                  GBA:       p.
         !    Douglas-fir-Jeffrey pine

         &ECOCLS_ROW('CDC521  ','PSME  ', 595.,'DF  ',  71.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    8 =  CDF911 = PSME/DEPAUPERATE           GBA:       p.
         !    Douglas-fir/depauperate

         &ECOCLS_ROW('CDF911  ','PSME  ', 670.,'DF  ',  70.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    9 =  CDH111 = PSME-LIDE3/GASH            GBA:       p.
         !    Douglas-fir-tanoak/salal

         &ECOCLS_ROW('CDH111  ','PSME  ', 845.,'DF  ',  86.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   10 =  CDH112 = PSME/RHMA                  GBA:       p.
         !    Douglas-fir/Pacific rhododendron

         &ECOCLS_ROW('CDH112  ','PSME  ', 800.,'DF  ',  92.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   11 =  CDH121 = PSME-LIDE3-PILA            GBA:       p.
         !    Douglas-fir-tanoak-sugar pine

         &ECOCLS_ROW('CDH121  ','PSME  ', 720.,'DF  ',  97.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   12 =  CDH131 = PSME-LIDE3                 GBA:       p.
         !    Douglas-fir-tanoak

         &ECOCLS_ROW('CDH131  ','PSME  ',1098.,'DF  ',  81.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   13 =  CDH141 = PSME-LIDE3-QUCH            GBA:       p.
         !    Douglas-fir-tanoak-canyon live oak

         &ECOCLS_ROW('CDH141  ','PSME  ', 780.,'DF  ',  86.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   14 =  CDH142 = PSME-LIDE3/RHDI            GBA:       p.
         !    Douglas-fir-tanoak/poison oak

         &ECOCLS_ROW('CDH142  ','PSME  ',1050.,'DF  ',  82.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   15 =  CDH511 = PSME-QUSA                  GBA:       p.
         !    Douglas-fir-Sadler oak

         &ECOCLS_ROW('CDH511  ','PSME  ',1087.,'DF  ',  95.,   1,   1,   3),&

         !-----------------------------------------------------------------------
         !   16 =  CDS111 = PSME/RHDI-BEPI             GBA:       p.
         !    Douglas-fir/poison oak-Piper's Oregongrape

         &ECOCLS_ROW('CDS111  ','PSME  ', 655.,'DF  ',  77.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   17 =  CDS112 = PSME/RHDI                  GBA:       p.
         !    Douglas-fir/poison oak

         &ECOCLS_ROW('CDS112  ','PSME  ', 630.,'DF  ',  67.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   18 =  CDS511 = PSME/BENE                  GBA:       p.
         !    Douglas-fir/dwarf Oregongrape

         &ECOCLS_ROW('CDS511  ','PSME  ', 635.,'DF  ',  93.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   19 =  CDS521 = PSME/BERE                  GBA:       p.
         !    Douglas-fir/creeping Oregongrape

         &ECOCLS_ROW('CDS521  ','PSME  ', 670.,'DF  ',  85.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   20 =  CHC111 = TSHE-CHLA                  GBA:       p.
         !    Western hemlock-Port-Orford-cedar

         &ECOCLS_ROW('CHC111  ','PSME  ',1215.,'DF  ', 117.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   21 =  CHC412 = TSHE-THPL/HIGH ELEV        GBA:       p.
         !    Western hemlock-western redcedar/high elevation

         &ECOCLS_ROW('CHC412  ','PSME  ',945.,'DF  ', 108.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   22 =  CHC461 = TSHE-THPL                  GBA:       p.
         !    Western hemlock-western redcedar

         &ECOCLS_ROW('CHC461  ','PSME  ',1105.,'DF  ', 146.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   23 =  CHC611 = TSHE-ABCO                  GBA:       p.
         !    Western hemlock-white fir

         &ECOCLS_ROW('CHC611  ','PSME  ', 890.,'DF  ', 119.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   24 =  CHH111 = TSHE-UMCA                  GBA:       p.
         !    Western hemlock-California laurel

         &ECOCLS_ROW('CHH111  ','PSME  ', 650.,'DF  ', 106.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   25 =  CHH511 = TSHE-QUSA                  GBA:       p.
         !    Western hemlock-Sadler oak

         &ECOCLS_ROW('CHH511  ','PSME  ',1152.,'DF  ', 108.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   26 =  CHS131 = TSHE/GASH (SWO)            GBA:       p.
         !    Western hemlock/salal

         &ECOCLS_ROW('CHS131  ','PSME  ',1050.,'DF  ',  61.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   27 =  CHS331 = TSHE/RHMA (SWO)            GBA:       p.
         !    Western hemlock/Pacific rhododendron

         &ECOCLS_ROW('CHS331  ','PSME  ',1145.,'DF  ', 102.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   28 =  CMF211 = TSME/POPU                  GBA:       p.
         !    Mountain hemlock/skunkleaf polemonium

         &ECOCLS_ROW('CMF211  ','ABMAS ', 555.,'RF  ',  74.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   29 =  CPC411 = PIPO-PSME                  GBA:       p.
         !    Ponderosa pine-Douglas-fir

         &ECOCLS_ROW('CPC411  ','PSME  ', 720.,'DF  ',  76.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   30 =  CPC511 = PIJE-PIMO                  GBA:       p.
         !    Jeffrey pine-western white pine

         &ECOCLS_ROW('CPC511  ','PIJE  ', 420.,'PP  ',  52.,   1,   1,  10),&

         !-----------------------------------------------------------------------
         !   31 =  CPG141 = PIJE/FEID                  GBA:       p.
         !    Jeffrey pine/Idaho fescue

         &ECOCLS_ROW('CPG141  ','PIJE  ', 200.,'PP  ',  57.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   32 =  CPH411 = PIJE-QUVA                  GBA:       p.
         !    Jeffrey pine-huckleberry oak

         &ECOCLS_ROW('CPH411  ','PIJE  ', 470.,'PP  ',  60.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   33 =  CPS321 = PIJE/CEPU                  GBA:       p.
         !    Jeffrey pine/dwarf ceanothus

         &ECOCLS_ROW('CPS321  ','PIJE  ', 364.,'PP  ',  58.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   34 =  CPS611 = PIJE/GRASS                 GBA:       p.
         !    Jeffrey pine/grass

         &ECOCLS_ROW('CPS611  ','PIJE  ', 340.,'PP  ',  57.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   35 =  CQF111 = PIMO/XETE                  GBA:       p.
         !    Western white pine/beargrass

         &ECOCLS_ROW('CQF111  ','ABCO  ', 436.,'WF  ',  33.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   36 =  CRF211 = ABMAS/POPU                 GBA:       p.
         !    Shasta red fir/skunkleaf polemonium

         &ECOCLS_ROW('CRF211  ','ABMAS ', 675.,'RF  ',  57.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   37 =  CRF311 = ABMAS/SHEEP                GBA:       p.
         !    Shasta red fir/sheep    (grazing destroyed understory plants)

         &ECOCLS_ROW('CRF311  ','ABMAS ', 319.,'RF  ',  50.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   38 =  CRH111 = ABMAS-QUSA                 GBA:       p.
         !    Shasta red fir-Sadler oak

         &ECOCLS_ROW('CRH111  ','ABMAS ', 470.,'RF  ',  81.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   39 =  CRS211 = ABMAS/SYMO                 GBA:       p.
         !    Shasta red fir/creeping snowberry

         &ECOCLS_ROW('CRS211  ','ABMAS ', 755.,'RF  ',  91.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   40 =  CTH111 = CHLA-QUVA                  GBA:       p.
         !    Port-Orford-cedar-huckleberry oak

         &ECOCLS_ROW('CTH111  ','PSME  ',1309.,'DF  ',  87.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   41 =  CTH211 = CHLA-ACMA                  GBA:       p.
         !    Port-Orford-cedar-bigleaf maple

         &ECOCLS_ROW('CTH211  ','PSME  ', 760.,'DF  ',  87.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   42 =  CTS111 = CHLA/BENE/ACTR             GBA:       p.
         !    Port-Orford-cedar/dwarf Oregongrape/vanillaleaf

         &ECOCLS_ROW('CTS111  ','PSME  ',1348.,'DF  ',  85.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   43 =  CTS112 = CHLA/BENE/LIBOL            GBA:       p.
         !    Port-Orford-cedar/dwarf Oregongrape/western twinflower

         &ECOCLS_ROW('CTS112  ','PSME  ', 370.,'DF  ',  92.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   44 =  CTS211 = CHLA/GASH                  GBA:       p.
         !    Port-Orford-cedar/salal

         &ECOCLS_ROW('CTS211  ','PSME  ', 990.,'DF  ',  83.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   45 =  CTS311 = CHLA/GABU                  GBA:       p.
         !    Port-Orford-cedar/box-leaved silktassle

         &ECOCLS_ROW('CTS311  ','PSME  ', 660.,'DF  ',  87.,   1,   1,   3),&

         !-----------------------------------------------------------------------
         !   46 =  CWC221 = ABCO-PSME                  GBA:       p.
         !    White fir-Douglas-fir

         &ECOCLS_ROW('CWC221  ','PSME  ', 815.,'DF  ',  92.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   47 =  CWC231 = ABCO-PSME/BENE             GBA:       p.
         !    White fir-Douglas-fir/dwarf Oregongrape

         &ECOCLS_ROW('CWC231  ','PSME  ', 785.,'DF  ',  95.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   48 =  CWC232 = ABCO-PSME/HODI             GBA:       p.
         !    White fir-Douglas-fir/creambush oceanspray

         &ECOCLS_ROW('CWC232  ','PSME  ', 675.,'DF  ',  89.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   49 =  CWC233 = ABCO-PSME/DEPAUPERATE      GBA:       p.
         !    White fir-Douglas-fir/depauperate

         &ECOCLS_ROW('CWC233  ','PSME  ', 988.,'DF  ',  78.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   50 =  CWC241 = ABCO-PIPO                  GBA:       p.
         !    White fir-ponderosa pine

         &ECOCLS_ROW('CWC241  ','PSME  ', 930.,'DF  ',  84.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   51 =  CWC521 = ABCO-PIBR/VAME             GBA:       p.
         !    White fir-Brewer spruce/thin-leaved huckleberry

         &ECOCLS_ROW('CWC521  ','PSME  ', 899.,'DF  ',  57.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   52 =  CWC522 = ABCO-PIBR/GAOV             GBA:       p.
         !    White fir-Brewer spruce/slender salal

         &ECOCLS_ROW('CWC522  ','PSME  ', 874.,'DF  ',  95.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   53 =  CWC523 = ABCO-PIBR/CHUM             GBA:       p.
         !    White fir-Brewer spruce/western prince's-pine

         &ECOCLS_ROW('CWC523  ','PSME  ', 335.,'DF  ',  69.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   54 =  CWC611 = ABCO-CHLA                  GBA:       p.
         !    White fir-Port-Orford-cedar

         &ECOCLS_ROW('CWC611  ','PSME  ',1399.,'DF  ',  99.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   55 =  CWC612 = ABCO-CHLA/DEPAUPERATE      GBA:       p.
         !    White fir-Port-Orford-cedar/depauperate

         &ECOCLS_ROW('CWC612  ','PSME  ',1399.,'DF  ',  99.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   56 =  CWC721 = ABCO-ABMAS/RIBES           GBA:       p.
         !    White fir-Shasta red fir/currant

         &ECOCLS_ROW('CWC721  ','ABCO  ', 660.,'WF  ',  77.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   57 =  CWC722 = ABCO-ABMAS/ROGY            GBA:       p.
         !    White fir-Shasta red fir/baldhip rose

         &ECOCLS_ROW('CWC722  ','PSME  ',1349.,'DF  ',  89.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   58 =  CWC723 = ABCO-ABMAS/SYMO            GBA:       p.
         !    White fir-Shasta red fir/creeping snowberry

         &ECOCLS_ROW('CWC723  ','PSME  ', 945.,'DF  ',  81.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   59 =  CWC811 = ABCO-TABR                  GBA:       p.
         !    White fir-Pacific yew

         &ECOCLS_ROW('CWC811  ','PSME  ', 695.,'DF  ',  96.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   60 =  CWC911 = ABCO-CHNO                  GBA:       p.
         !    White fir-Alaska cedar

         &ECOCLS_ROW('CWC911  ','ABCO  ',1641.,'WF  ',  65.,   1,   1,   4),&

         !-----------------------------------------------------------------------
         !   61 =  CWF911 = ABCO/HERB                  GBA:       p.
         !    White fir/herb

         &ECOCLS_ROW('CWF911  ','PSME  ', 670.,'DF  ',  89.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   62 =  CWH312 = ABCO-LIDE3                 GBA:       p.
         !    White fir-tanoak

         &ECOCLS_ROW('CWH312  ','PSME  ', 815.,'DF  ',  93.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   63 =  CWH413 = ABCO-ACGL                  GBA:       p.
         !    White fir-Rocky Mountain maple

         &ECOCLS_ROW('CWH413  ','PSME  ', 654.,'DF  ', 108.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   64 =  CWH511 = ABCO-QUSA/CHUM             GBA:       p.
         !    White fir-Sadler oak/western prince's-pine

         &ECOCLS_ROW('CWH511  ','PSME  ',1337.,'DF  ',  93.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   65 =  CWH521 = ABCO-QUSA/BENE-PAMY        GBA:       p.
         !    White fir-Sadler oak/dwarf Oregongrape-Oregon boxwood

         &ECOCLS_ROW('CWH521  ','PSME  ', 470.,'DF  ',  96.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   66 =  CWH522 = ABCO-QUSA/BENE             GBA:       p.
         !    White fir-Sadler oak/dwarf Oregongrape

         &ECOCLS_ROW('CWH522  ','PSME  ', 560.,'DF  ', 105.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   67 =  CWH531 = ABCO-QUSA-CACH             GBA:       p.
         !    White fir-Sadler oak-golden chinquapin

         &ECOCLS_ROW('CWH531  ','PSME  ', 810.,'DF  ',  94.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   68 =  CWS331 = ABCO/SYMO                  GBA:       p.
         !    White fir/creeping snowberry

         &ECOCLS_ROW('CWS331  ','PSME  ', 695.,'DF  ',  92.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   69 =  CWS523 = ABCO/BENE                  GBA:       p.
         !    White fir/dwarf Oregongrape

         &ECOCLS_ROW('CWS523  ','PSME  ', 900.,'DF  ', 101.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   70 =  HTC111 = LIDE3-SESE2                GBA:       p.
         !    Tanoak-coast redwood

         &ECOCLS_ROW('HTC111  ','PSME  ', 820.,'DF  ', 125.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   71 =  HTC211 = LIDE3-TSHE                 GBA:       p.
         !    Tanoak-western hemlock

         &ECOCLS_ROW('HTC211  ','PSME  ', 870.,'DF  ', 103.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   72 =  HTC311 = LIDE3-CHLA                 GBA:       p.
         !    Tanoak-Port-Orford-cedar

         &ECOCLS_ROW('HTC311  ','PSME  ', 890.,'DF  ',  98.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   73 =  HTC411 = LIDE3-ABCO-ACCI            GBA:       p.
         !    Tanoak-white fir-vine maple

         &ECOCLS_ROW('HTC411  ','PSME  ', 865.,'DF  ',  90.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   74 =  HTC412 = LIDE3-ABCO                 GBA:       p.
         !    Tanoak-white fir

         &ECOCLS_ROW('HTC412  ','PSME  ', 970.,'DF  ',  99.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   75 =  HTH111 = LIDE3-QUCH                 GBA:       p.
         !    Tanoak-canyon live oak

         &ECOCLS_ROW('HTH111  ','PSME  ', 735.,'DF  ',  96.,   1,   1,   3),&

         !-----------------------------------------------------------------------
         !   76 =  HTH112 = LIDE3-QUCH/BENE            GBA:       p.
         !    Tanoak-canyon live oak/dwarf Oregongrape

         &ECOCLS_ROW('HTH112  ','PSME  ', 650.,'DF  ',  83.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   77 =  HTH211 = LIDE3-UMCA                 GBA:       p.
         !    Tanoak-California laurel

         &ECOCLS_ROW('HTH211  ','PSME  ', 810.,'DF  ', 110.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   78 =  HTH311 = LIDE3-ACCI                 GBA:       p.
         !    Tanoak-vine maple

         &ECOCLS_ROW('HTH311  ','PSME  ', 595.,'DF  ', 104.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   79 =  HTS111 = LIDE3/VAOV2-GASH           GBA:       p.
         !    Tanoak/evergreen huckleberry-salal

         &ECOCLS_ROW('HTS111  ','PSME  ', 910.,'DF  ', 107.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   80 =  HTS112 = LIDE3/VAOV2                GBA:       p.
         !    Tanoak/evergreen huckleberry

         &ECOCLS_ROW('HTS112  ','PSME  ', 915.,'DF  ', 116.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   81 =  HTS221 = LIDE3/RHMA                 GBA:       p.
         !    Tanoak/Pacific rhododendron

         &ECOCLS_ROW('HTS221  ','PSME  ', 830.,'DF  ', 111.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   82 =  HTS222 = LIDE3/RHMA-VAOV2           GBA:       p.
         !    Tanoak/Pacific rhododendron-evergreen huckleberry

         &ECOCLS_ROW('HTS222  ','PSME  ', 815.,'DF  ',  93.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   83 =  HTS223 = LIDE3/RHMA-GASH            GBA:       p.
         !    Tanoak/Pacific rhododendron-salal

         &ECOCLS_ROW('HTS223  ','PSME  ', 840.,'DF  ',  68.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   84 =  HTS311 = LIDE3/BENE                 GBA:       p.
         !    Tanoak/dwarf Oregongrape

         &ECOCLS_ROW('HTS311  ','PSME  ', 805.,'DF  ',  95.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   85 =  HTS312 = LIDE3/BENE-RHDI            GBA:       p.
         !    Tanoak/dwarf Oregongrape-poison oak

         &ECOCLS_ROW('HTS312  ','PSME  ', 785.,'DF  ',  96.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   86 =  HTS321 = LIDE3/GASH                 GBA:       p.
         !    Tanoak/salal

         &ECOCLS_ROW('HTS321  ','PSME  ', 970.,'DF  ', 102.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   87 =  HTS331 = LIDE3/GASH-RHMA            GBA:       p.
         !    Tanoak/salal-Pacific rhododendron

         &ECOCLS_ROW('HTS331  ','PSME  ', 610.,'DF  ',  90.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   88 =  HTS341 = LIDE3/GASH-BENE            GBA:       p.
         !    Tanoak/salal-dwarf Oregongrape

         &ECOCLS_ROW('HTS341  ','PSME  ', 935.,'DF  ', 109.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   89 =  HTS411 = LIDE3/RHDI-LOHI            GBA:       p.
         !    Tanoak/poison oak-hairy honeysuckle

         &ECOCLS_ROW('HTS411  ','PSME  ', 730.,'DF  ',  79.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !   90 =  HTS511 = LIDE3/RHCA                 GBA:       p.
         !    Tanoak/California coffeeberry

         &ECOCLS_ROW('HTS511  ','PSME  ', 450.,'DF  ',  50.,   1,   1,   3)]

  !-----------------------------------------------------------------------
  ! OP, PN: formerly ECOCLS_PN (pn/ecocls_pn_mod.f90; upstream pn/ecocls.f)
  !-----------------------------------------------------------------------
  !  THE MAX SDI VALUES FOR THE FOLLOWING PLANT ASSOCIATIONS ARE FROM
  !  AN R6 ALL CVS DATA STUDY, JUNE 2008: 1-3,7-9,11,12,14-18,20-23,
  !  25-31,34-39,41-47,49-66,68-75
  type(ECOCLS_ROW), parameter :: ECOCLS_PN(75) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA     SCIEN          ALPHA       NUM  SITE FVS  PLANT
         !       ECO      SITE      MAX  SITE  SITE  IN   SPP  SEQ  ASSOCIATION
         !      CLASS     SPEC      SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE
         !-----------------------------------------------------------------------
         !    1 = PSME/HODI-ROGY                       GBA: 265   p. 100
         !    Douglas-fir/oceanspray-baldhip rose                 R6 E TP-001-88

         &ECOCLS_ROW('CDS221  ','PSME  ', 750.,'DF  ',  54.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !    2 = PSME/GASH                            GBA: 221   p. 104
         !    Douglas-fir/salal                                   R6 E TP-001-88

         &ECOCLS_ROW('CDS255  ','PSME  ', 955.,'DF  ',  62.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !    3 = PSME/ARUV                            GBA: 116   p. 96
         !    Douglas-fir/kinnikinnick                            R6 E TP-001-88

         &ECOCLS_ROW('CDS651  ','PSME  ', 600.,'DF  ',  33.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !    4 = ABLA2/LULA                           GBA: 133   p. 268
         !    Subalpine fir/subalpine lupine                      R6 E TP-001-88

         &ECOCLS_ROW('CEF321  ','ABLA2 ', 367.,'AF  ',  50.,   1,   1,   4),&
         !----------------------------------------------------------------------
         !    5 = ABLA2/RHAL-OLY                       GBA: 194   p. 272
         !    Subalpine fir/white rhododendron (Olympic)          R6 E TP-001-88

         &ECOCLS_ROW('CES212  ','ABLA2 ', 535.,'AF  ',  65.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !    6 = ABLA2/VAME-OLY                       GBA: 346   p. 260
         !    Subalpine fir/big huckleberry (Olympic)             R6 E TP-001-88

         &ECOCLS_ROW('CES321  ','ABLA2 ', 955.,'AF  ',  91.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !    7 = ABLA2/JUCO4                          GBA: 167   p. 264
         !    Subalpine fir/common juniper                        R6 E TP-001-88

         &ECOCLS_ROW('CES621  ','ABLA2 ', 560.,'AF  ',  31.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !    8 = ABAM/OXOR-OLY                        GBA: 565   p. 202
         !    Silver fir/oxalis (Olympic)                         R6 E TP-001-88

         &ECOCLS_ROW('CFF111  ','ABAM  ',1050.,'SF  ', 150.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !    9 = ABAM/ACTR-TIUN                       GBA: 708   p. 238
         !    Silver fir/vanillaleaf-foamflower                   R6 E TP-001-88

         &ECOCLS_ROW('CFF211  ','PSME  ', 950.,'DF  ',  84.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   10 = ABAM/XETE                            GBA: 396   p. 186
         !    Silver fir/beargrass                                R6 E TP-001-88

         &ECOCLS_ROW('CFF311  ','ABAM  ',1093.,'SF  ',  83.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   11 = ABAM/POMU                            GBA: 660   p. 230
         !    Silver fir/swordfern                                R6 E TP-001-88

         &ECOCLS_ROW('CFF611  ','ABAM  ', 995.,'SF  ', 145.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   12 = ABAM/POMU-OXOR                       GBA: 383   p. 234
         !    Silver fir/swordfern-oxalis                         R6 E TP-001-88

         &ECOCLS_ROW('CFF612  ','ABAM  ', 845.,'SF  ', 154.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   13 = ABAM/Dep.                            GBA: 312   p. 194
         !    Silver fir/depauperate                              R6 E TP-001-88

         &ECOCLS_ROW('CFF911  ','PSME  ', 861.,'DF  ',  84.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   14 = ABAM/GASH/OXOR                       GBA: 577   p. 222
         !    Silver fir/salal/oxalis                             R6 E TP-001-88

         &ECOCLS_ROW('CFS156  ','ABAM  ',1015.,'SF  ', 149.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   15 = ABAM/VAME/XETE-OLY                   GBA: 308   p. 190
         !    Silver fir/big huckleberry/beargrass (Olympic)      R6 E TP-001-88

         &ECOCLS_ROW('CFS211  ','ABAM  ',1050.,'SF  ',  83.,   1,   1,   1),&

         !-----------------------------------------------------------------------
         !   16 = ABAM/VAAL-OLY                        GBA: 528   p. 152
         !    Silver fir/Alaska huckleberry (Olympic)             R6 E TP-001-88

         &ECOCLS_ROW('CFS212  ','ABAM  ',1090.,'SF  ', 127.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   17 = ABAM/VAAL/ERMO                       GBA: 560   p. 156
         !    Silver fir/Alaska huckleberry/avalanche lily        R6 E TP-001-88

         &ECOCLS_ROW('CFS213  ','ABAM  ', 835.,'SF  ', 108.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   18 = ABAM/VAAL/XETE                       GBA: 442   p. 160
         !    Silver fir/Alaska huckleberry/beargrass             R6 E TP-001-88

         &ECOCLS_ROW('CFS214  ','PSME  ',1090.,'DF  ',  84.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   19 = ABAM/VAAL/TIUN                       GBA: 399   p. 164
         !    Silver fir/Alaska huckleberry/foamflower            R6 E TP-001-88

         &ECOCLS_ROW('CFS215  ','ABAM  ',1101.,'SF  ', 101.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   20 = ABAM/VAAL/OXOR                       GBA: 672   p. 172
         !    Silver fir/Alaska huckleberry/oxalis                R6 E TP-001-88

         &ECOCLS_ROW('CFS217  ','ABAM  ',1055.,'SF  ', 136.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   21 = ABAM/VAAL/CLUN                       GBA: 364   p. 176
         !    Silver fir/Alaska huckleberry/queen's cup           R6 E TP-001-88

         &ECOCLS_ROW('CFS218  ','ABAM  ',1080.,'SF  ', 111.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   22 = ABAM/VAAL/LIBO2                      GBA: 380   p. 180
         !    Silver fir/Alaska huckleberry/twinflower            R6 E TP-001-88

         &ECOCLS_ROW('CFS219  ','ABAM  ', 955.,'SF  ', 115.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   23 = ABAM/OPHO-OLY                        GBA: 471   p. 198
         !    Silver fir/devil's club (Olympic)                   R6 E TP-001-88

         &ECOCLS_ROW('CFS311  ','ABAM  ', 920.,'SF  ', 118.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   24 = ABAM/RHMA-OLY                        GBA: 361   p. 206
         !    Silver fir/rhododendron  (Olympic)                  R6 E TP-001-88

         &ECOCLS_ROW('CFS611  ','ABAM  ', 996.,'SF  ', 107.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   25 = ABAM/RHMA-VAAL                       GBA: 356   p. 210
         !    Silver fir/rhododendron-Alaska huckleberry          R6 E TP-001-88

         &ECOCLS_ROW('CFS612  ','ABAM  ', 470.,'SF  ',  96.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   26 = TSHE/OXOR-OLY                        GBA: 793   p. 326
         !    Western hemlock/oxalis (Olympic)                    R6 E TP-001-88

         &ECOCLS_ROW('CHF112  ','TSHE  ', 780.,'WH  ', 104.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   27 = TSHE/OXOR-COAST                      GBA: 387   p. 83
         !    Western hemlock/Oregon oxalis (Coast)               R6 E 220-86a

         &ECOCLS_ROW('CHF121  ','TSHE  ', 960.,'WH  ', 110.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   28 = TSHE/POMU-COAST                      GBA: 674   p. 101
         !    Western hemlock/swordfern (Coast)                   R6 E 220-86a

         &ECOCLS_ROW('CHF122  ','TSHE  ', 925.,'WH  ', 114.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   29 = TSHE/POMU-OXOR-OLY                   GBA: 400   p. 386
         !    Western hemlock/swordfern-oxalis (Olympic)          R6 E TP-001-88

         &ECOCLS_ROW('CHF131  ','TSHE  ', 950.,'WH  ',  94.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   30 = TSHE/POMU-TITR                       GBA: 462   p. 382
         !    Western hemlock/swordfern-foamflower                R6 E TP-001-88

         &ECOCLS_ROW('CHF132  ','PSME  ',1010.,'DF  ', 116.,   1,   1,  16),&

         !---------------------------------------------------------------------
         !   31 = TSHE/ACTR-OLY                        GBA: 492   p. 390
         !    Western hemlock/vanillaleaf (Olympic)               R6 E TP-001-88

         &ECOCLS_ROW('CHF211  ','PSME  ',1040.,'DF  ', 108.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   32 = TSHE/XETE-OLY                        GBA: 252   p. 306
         !    Western hemlock/beargrass (Olympic)                 R6 E TP-001-88

         &ECOCLS_ROW('CHF511  ','TSHE  ', 696.,'WH  ',  50.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   33 = TSHE/Dep.                            GBA: 422   p. 310
         !    Western hemlock/depauperate                         R6 E TP-001-88

         &ECOCLS_ROW('CHF911  ','TSHE  ',1165.,'WH  ', 105.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   34 = TSHE/LYAM-OLY                        GBA: 201   p. 378
         !    Western hemlock/skunkcabbage  (Olympic)             R6 E TP-001-88

         &ECOCLS_ROW('CHM111  ','ALRU  ', 760.,'RA  ',  52.,   1,   1,  22),&
         !----------------------------------------------------------------------
         !   35 = TSHE/BENE-COAST                      GBA: 538   p. 77
         !    Western hemlock/dwarf Oregon grape  (Coast)         R6 E 220-86a

         &ECOCLS_ROW('CHS121  ','PSME  ', 985.,'DF  ', 118.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   36 = TSHE/BENE-GASH-COAST                 GBA: 345   p. 79
         !    Western hemlock/dwarf Oregon grape-salal (Coast)    R6 E 220-86a

         &ECOCLS_ROW('CHS122  ','TSHE  ', 820.,'WH  ', 114.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   37 = TSHE/GASH-COAST                      GBA: 378   p. 93
         !    Western hemlock/salal (Coast)                       R6 E 220-86a

         &ECOCLS_ROW('CHS123  ','TSHE  ',1210.,'WH  ', 112.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   38 = TSHE/GASH-OLY                        GBA: 312   p. 350
         !    Western hemlock/salal (Olympic)                     R6 E TP-001-88

         &ECOCLS_ROW('CHS131  ','TSHE  ',1050.,'WH  ',  78.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   39 = TSHE/GASH/XETE                       GBA: 245   p. 354
         !    Western hemlock/salal/beargrass                     R6 E TP-001-88

         &ECOCLS_ROW('CHS132  ','PSME  ', 880.,'DF  ',  67.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   40 = TSHE/GASH-VAOV2                      GBA: 582   p. 358
         !    Western hemlock/salal-evergreen huckleberry         R6 E TP-001-88

         &ECOCLS_ROW('CHS133  ','PSME  ',1606.,'DF  ',  98.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   41 = TSHE/GASH-HODI                       GBA: 232   p. 362
         !    Western hemlock/salal-oceanspray                    R6 E TP-001-88

         &ECOCLS_ROW('CHS134  ','PSME  ', 810.,'DF  ',  78.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   42 = TSHE/GASH/OXOR                       GBA: 500   p. 370
         !    Western hemlock/salal/oxalis                        R6 E TP-001-88

         &ECOCLS_ROW('CHS136  ','TSHE  ', 895.,'WH  ',  84.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   43 = TSHE/GASH/POMU                       GBA: 434   p. 374
         !    Western hemlock/salal/swordfern                     R6 E TP-001-88

         &ECOCLS_ROW('CHS137  ','PSME  ', 975.,'DF  ', 108.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   44 = TSHE/BENE-OLY                        GBA: 322   p. 318
         !    Western hemlock/Oregongrape  (Olympic)              R6 E TP-001-88

         &ECOCLS_ROW('CHS138  ','PSME  ',1095.,'DF  ',  71.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   45 = TSHE/BENE/POMU-OLY                   GBA: 454   p. 322
         !    Western hemlock/Oregongrape/swordfern (Olympic)     R6 E TP-001-99

         &ECOCLS_ROW('CHS139  ','PSME  ', 955.,'DF  ', 119.,   1,   1,  16),&

         !----------------------------------------------------------------------
         !   46 = TSHE/ACCI-GASH-COAST                 GBA: 452   p. 103
         !    Western hemlock/vine maple-salal (Coast)            R6 E 220-86a

         &ECOCLS_ROW('CHS221  ','PSME  ', 825.,'DF  ', 122.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   47 = TSHE/ACCI/POMU-COAST                 GBA: 412   p. 105
         !    Western hemlock/vine maple/swordfern (Coast)        R6 E 220-86a

         &ECOCLS_ROW('CHS222  ','PSME  ', 875.,'DF  ', 128.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   48 = TSHE/RHMA-BENE-COAST                 GBA: 401   p. 85
         !    Western hemlock/rhododendron-dwarf OR grape (Coast) R6 E 220-86a

         &ECOCLS_ROW('CHS321  ','TSHE  ',1107.,'WH  ',  98.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   49 = TSHE/RHMA-GASH-COAST                 GBA: 429   p. 89
         !    Western hemlock/rhododendron-salal                  R6 E 220-86a

         &ECOCLS_ROW('CHS322  ','PSME  ', 840.,'DF  ', 114.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   50 = TSHE/RHMA/POMU-COAST                 GBA: 995   p. 91
         !    Western hemlock/rhododendron/swordfern (Coast)      R6 E 220-86a

         &ECOCLS_ROW('CHS323  ','TSHE  ', 945.,'WH  ',  84.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   51 = TSHE/RHMA/VAOV2-COAST                GBA: 518   p. 87
         !    W.hemlock/rhododendron-evergreen huckleberry(Coast) R6 E 220-86a

         &ECOCLS_ROW('CHS324  ','TSHE  ', 865.,'WH  ',  80.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   52 = TSHE/RHMA-OLY                        GBA: 384   p. 330
         !    Western hemlock/rhododendron (Olympic)              R6 E TP-001-88

         &ECOCLS_ROW('CHS331  ','TSHE  ',1145.,'WH  ',  56.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   53 = TSHE/RHMA/XETE-OLY                   GBA: 228   p. 334
         !    Western hemlock/rhododendron/beargrass (Olympic)    R6 E TP-001-88

         &ECOCLS_ROW('CHS332  ','PSME  ', 610.,'DF  ',  56.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   54 = TSHE/RHMA-BENE-OLY                   GBA: 152   p. 338
         !    Western hemlock/rhododendron-Oregongrape (Olympic)  R6 E TP-001-88

         &ECOCLS_ROW('CHS333  ','PSME  ',1065.,'DF  ',  80.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   55 = TSHE/RHMA-GASH-OLY                   GBA: 257   p. 342
         !    Western hemlock/rhododendron-salal (Olympic)        R6 E TP-001-88

         &ECOCLS_ROW('CHS334  ','PSME  ', 810.,'DF  ',  66.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   56 = TSHE/RHMA/POMU-OLY                   GBA: 286   p. 346
         !    Western hemlock/rhododendron/swordfern (Olympic)    R6 E TP-001-88

         &ECOCLS_ROW('CHS335  ','PSME  ', 845.,'DF  ',  88.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   57 = TSHE/RUSP-COAST                      GBA: 463   p. 95
         !    Western hemlock/salmonberry  (Coast)                R6 E 220-86a

         &ECOCLS_ROW('CHS421  ','TSHE  ', 675.,'WH  ', 110.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   58 = TSHE/RUSP-ACCI-COAST                 GBA: 999   p. 99
         !    Western hemlock/salmonberry-vine maple (Coast)      R6 E 220-86a

         &ECOCLS_ROW('CHS422  ','TSHE  ', 660.,'WH  ',  94.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   59 = TSHE/RUSP-GASH-COAST                 GBA: 341   p. 97
         !    Western hemlock/salmonberry-salal (Coast)           R6 E 220-86a

         &ECOCLS_ROW('CHS423  ','PSME  ', 600.,'DF  ', 119.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   60 = TSHE/OPHO-OLY                        GBA:1044   p. 314
         !    Western hemlock/devil's club (Olympic)              R6 E TP-001-88

         &ECOCLS_ROW('CHS512  ','PSME  ', 485.,'DF  ', 134.,   1,   1,  16),&

         !-------------------------------------------------------------------
         !   61 = TSHE/OPHO-COAST                      GBA: 379   p. 75
         !    Western hemlock/devil's club (Coast)                R6 E 220-86a

         &ECOCLS_ROW('CHS521  ','TSHE  ', 375.,'WH  ', 114.,   1,   1,  19),&
         !-----------------------------------------------------------------------
         !   62 = TSHE/VAOV2-COAST                     GBA: 510   p. 81
         !    Western hemlock/evergreen huckleberry (Coast)       R6 E 220-86a

         &ECOCLS_ROW('CHS610  ','TSHE  ', 935.,'WH  ', 118.,   1,   1,  19),&
         !-----------------------------------------------------------------------
         !   63 = TSHE/VAAL                            GBA: 389   p. 290
         !    Western hemlock/Alaska huckleberry                  R6 E TP-001-88

         &ECOCLS_ROW('CHS621  ','TSHE  ',1025.,'WH  ',  98.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   64 = TSHE/VAAL/XETE                       GBA: 304   p. 294
         !    Western hemlock/Alaska huckleberry/beargrass        R6 E TP-001-88

         &ECOCLS_ROW('CHS622  ','PSME  ', 610.,'DF  ',  70.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   65 = TSHE/VAAL/OXOR-OLY                   GBA: 522   p. 298
         !    Western hemlock/Alaska huckleberry/oxalis (Olympic) R6 E TP-001-88

         &ECOCLS_ROW('CHS623  ','TSHE  ', 570.,'WH  ',  94.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   66 = TSHE/VAAL-GASH-OLY                   GBA: 548   p. 302
         !    Western hemlock/Alaska huckleberry-salal (Olympic)  R6 E TP-001-88

         &ECOCLS_ROW('CHS624  ','TSHE  ', 915.,'WH  ',  92.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   67 = TSME/VAAL/ERMO                       GBA: 370   p. 120
         !    Mountain hemlock/Alaska huckleberry/avalanche lily  R6 E TP-001-88

         &ECOCLS_ROW('CMS242  ','TSME  ',1021.,'MH  ',  14.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !   68 = PISI/POMU-OXOR                       GBA:2040   p. 248
         !    Sitka spruce/swordfern-oxalis                       R6 E TP-001-88

         &ECOCLS_ROW('CSF111  ','PISI  ', 930.,'SS  ', 120.,   1,   1,   6),&
         !----------------------------------------------------------------------
         !   69 = PISI/POMU-COAST                      GBA: 913   p. 73
         !    Sitka spruce/swordfern (Coast)                      R6 E 220-86a

         &ECOCLS_ROW('CSF121  ','PISI  ', 930.,'SS  ', 115.,   1,   1,   6),&
         !----------------------------------------------------------------------
         !   70 = PISI/OXOR-COAST                      GBA: 875   p. 65
         !    Sitka spruce/Oregon oxalis                          R6 E 220-86a

         &ECOCLS_ROW('CSF321  ','PISI  ', 930.,'SS  ', 120.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !   71 = PISI/MEFE-VAPA-COAST                 GBA: 747   p. 63
         !    Sitka spruce/fool's huckleberry-red huckleb (Coast) R6 E 220-86a

         &ECOCLS_ROW('CSS221  ','PISI  ',1000.,'SS  ', 125.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !   72 = PISI/GASH-COAST                      GBA:  484  p. 67
         !    Sitka spruce/salal (Coast)                          R6 E 220-86a

         &ECOCLS_ROW('CSS321  ','PISI  ', 615.,'SS  ', 117.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !   73 = PISI/RUSP-COAST                      GBA: 567   p. 69
         !    Sitka spruce/salmonberry (Coast)                    R6 E 220-86a

         &ECOCLS_ROW('CSS521  ','PISI  ', 545.,'SS  ', 123.,   1,   1,   6),&
         !---------------------------------------------------------------------
         !   74 = PISI/RUSP-GASH-COAST                 GBA: 632   p. 71
         !    Sitka spruce/salmonberry-salal (Coast)              R6 E 220-86a

         &ECOCLS_ROW('CSS522  ','PISI  ', 535.,'SS  ', 111.,   1,   1,   6),&
         !--------------------------------------------------------------------
         !   75 = PISI/OPHO-COAST                      GBA: 666   p. 61
         !    Sitka spruce/devil's club (Coast)                   R6 E 220-86a

         &ECOCLS_ROW('CSS621  ','PISI  ',1000.,'SS  ', 121.,   1,   1,   6)]

  !-----------------------------------------------------------------------
  ! SO: formerly ECOCLS_SO (so/ecocls_so_mod.f90; upstream so/ecocls.f)
  !-----------------------------------------------------------------------
  !  THE MAX SDI VALUES FOR THE FOLLOWING PLANT ASSOCIATIONS ARE FROM
  !  AN R6 ALL CVS DATA STUDY, JUNE 2008: 1-3,9-21,25,26,31-40,43-62,
  !  64-71,73-75,78-80,82-89
  type(ECOCLS_ROW), parameter :: ECOCLS_SO(92) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA     SCIEN         ALPHA        NUM  SITE FVS  PLANT
         !       ECO       SITE     MAX  SITE  SITE  IN   SPP  SEQ  ASSOCIATION
         !      CLASS      SPEC     SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE
         !-----------------------------------------------------------------------

         !    1 = CDS612 = PSME-ABCO/SYAL/LIBO         GBA: 258   p. 78
         !    Mixed conifer/snowberry/twinflower                  R6 E 104-85

         &ECOCLS_ROW('CDS612  ','PSME  ', 755.,'DF  ',  85.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    2 = CDS613 = PSME-ABCO/SYAL/FORB         GBA: 359   p. 77
         !    Mixed conifer/snowberry/forb                        R6 E 104-85

         &ECOCLS_ROW('CDS613  ','ABCO  ', 810.,'WF  ',  90.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !    3 = CDS614 = PSME-ABCO/SYAL/CARU         GBA: 161   p. 76
         !    Mixed conifer/snowberry/pinegrass                   R6 E 104-85

         &ECOCLS_ROW('CDS614  ','PSME  ', 615.,'DF  ',  78.,   1,   1,   3),&
         !-----------------------------------------------------------------------
         !    4 = CEM111 = PIEN/CAEU                   GBA: 230   p. 55
         !    Engelmann spruce/widefruit sedge                    R6 E TP-279-87

         &ECOCLS_ROW('CEM111  ','PIEN  ', 635.,'ES  ',  80.,   1,   1,   8),&
         !-----------------------------------------------------------------------
         !    5 = CEM221 = PIEN/EQAR-STRO              GBA: 258   p. 57
         !    Engelmann spruce/common horsetail-twistedstalk      R6 E TP-279-87

         &ECOCLS_ROW('CEM221  ','PIEN  ', 712.,'ES  ',  90.,   1,   1,   8),&
         !-----------------------------------------------------------------------
         !    6 = CEM222 = PIEN/CLUN                   GBA: 305   p. 49
         !    Engelmann spruce/queencup beadlily                  R6 E TP-279-87

         &ECOCLS_ROW('CEM222  ','PIEN  ', 842.,'ES  ', 105.,   1,   1,   8),&
         !-----------------------------------------------------------------------
         !    7 = CEM311 = PIEN/VAOC2-FORB             GBA: 233   p. 51
         !    Engelmann spruce/bog blueberry/forb                 R6 E TP-279-87

         &ECOCLS_ROW('CEM311  ','PIEN  ', 643.,'ES  ',  85.,   1,   1,   8),&
         !-----------------------------------------------------------------------
         !    8 = CEM312 = PIEN/VAOC2/CAEU             GBA: 161   p. 53
         !    Engelmann spruce/bog blueberry/widefruit sedge      R6 E TP-279-87

         &ECOCLS_ROW('CEM312  ','PIEN  ', 444.,'ES  ',  76.,   1,   1,   8),&
         !-----------------------------------------------------------------------
         !    9 = CLC111 = PICO-PIAL/PELA              GBA:  99   p. 19
         !    Lodgepole pine-Whitebark pine/Gay penstemon         R6 E 79-004

         &ECOCLS_ROW('CLC111  ','PICO  ', 625.,'LP  ',  30.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   10 = CLC112 = PICO-PIAL/ARCO2             GBA:  84   p. 20
         !    Lodgepole pine-Whitebark pine-W white pine/sandwort R6 E 79-004

         &ECOCLS_ROW('CLC112  ','PICO  ', 690.,'LP  ',  25.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   11 = CLF111 = PICO/FORB                   GBA:  94   p. 11
         !    Lodgepole pine/forb                                 R6 E 79-005

         &ECOCLS_ROW('CLF111  ','PICO  ', 365.,'LP  ',  43.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   12 = CLG311 = PICO/STOC-BASIN             GBA:  68   p. 42
         !    Lodgepole pine/needlegrass basins                   R6 E 104-85

         &ECOCLS_ROW('CLG311  ','PICO  ', 480.,'LP  ',  38.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   13 = CLG313 = PICO/STOC-LUCA-LINU         GBA: 126   p. 49
         !    Lodgepole pine/needlegrass-lupine-linanthastrum     R6 E 104-85

         &ECOCLS_ROW('CLG313  ','PICO  ', 395.,'LP  ',  45.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   14 = CLG314 = PICO/STOC-LUCA              GBA: 106   p. 48
         !    Lodgepole pine/needlegrass-lupine                   R6 E 104-85

         &ECOCLS_ROW('CLG314  ','PICO  ', 660.,'LP  ',  52.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   15 = CLG315 = PICO/FRVI-FEID              GBA: 135   p. 21
         !    Lodgepole pine/strawberry-fescue                    R6 E 79-004

         &ECOCLS_ROW('CLG315  ','PICO  ', 510.,'LP  ',  44.,   1,   1,   7),&

         !-----------------------------------------------------------------------
         !   16 = CLG411 = PICO/CAPE-LUCA              GBA: 183   p. 46
         !    Lodgepole pine/sedge-lupine                         R6 E 104-85

         &ECOCLS_ROW('CLG411  ','PICO  ', 680.,'LP  ',  49.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   17 = CLG412 = PICO/CAPE-LUCA-PEEU         GBA: 206   p. 47
         !    Lodgepole pine/sedge-lupine-penstemon               R6 E 104-85

         &ECOCLS_ROW('CLG412  ','PICO  ', 635.,'LP  ',  50.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   18 = CLG413 = PICO/CAPE-STOC-BASIN        GBA:  49   p. 43
         !    Lodgepole pine/sedge-needlegrass basins             R6 E 104-85

         &ECOCLS_ROW('CLG413  ','PICO  ', 590.,'LP  ',  37.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   19 = CLG415 = PICO/SIHY-CAPE              GBA:  79   p. 22
         !    Lodgepole pine/squirreltail-long-stolon sedge       R6 E 79-004

         &ECOCLS_ROW('CLG415  ','PICO  ', 540.,'LP  ',  40.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   20 = CLH111 = PICO/POTR/FRVI              GBA: 180   p. 23
         !    Lodgepole pine/quaking aspen/strawberry             R6 E 79-004

         &ECOCLS_ROW('CLH111  ','PICO  ', 345.,'LP  ',  48.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   21 = CLM111 = PICO/CANE-ELGL-WET          GBA: 168   p. 32
         !    Lodgepole pine/sedge-grass wetland                  R6 E 104-85

         &ECOCLS_ROW('CLM111  ','PICO  ', 540.,'LP  ',  51.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   22 = CLM112 = PICO/POPR                   GBA: 195   p. 29
         !    Lodgepole pine/Kentucky bluegrass                   R6 E TP-279-87

         &ECOCLS_ROW('CLM112  ','PICO  ', 538.,'LP  ',  55.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   23 = CLM113 = PICO/CAEU                   GBA: 178   p. 41
         !    Lodgepole pine/widefruit sedge                      R6 E TP-279-87

         &ECOCLS_ROW('CLM113  ','PICO  ', 491.,'LP  ',  57.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   24 = CLM114 = PICO/CAAQ                   GBA: 199   p. 43
         !    Lodgepole pine/aquatic sedge                        R6 E TP-279-87

         &ECOCLS_ROW('CLM114  ','PICO  ', 549.,'LP  ',  45.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   25 = CLM211 = PICO/ARUV                   GBA: 114   p. 31
         !    Lodgepole pine/bearberry                            R6 E TP-279-87

         &ECOCLS_ROW('CLM211  ','PICO  ', 585.,'LP  ',  48.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   26 = CLM311 = PICO/VAOC2/FORB             GBA: 151   p. 37 p. 33
         !    Lodgepole pine/blueberry/forb                       R6 E TP-279-87
         !                                                        R6 E 104-85
         &ECOCLS_ROW('CLM311  ','PICO  ', 570.,'LP  ',  47.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   27 = CLM312 = PICO/VAOC2/CAEU             GBA: 169   p. 39
         !    Lodgepole pine/bog blueberry/widefruit sedge        R6 E TP-279-87

         &ECOCLS_ROW('CLM312  ','PICO  ', 466.,'LP  ',  54.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   28 = CLM313 = PICO/SPDO/FORB              GBA: 202   p. 33
         !    Lodgepole pine/Douglas spiraea/forb                 R6 E TP-279-87

         &ECOCLS_ROW('CLM313  ','PICO  ', 558.,'LP  ',  51.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   29 = CLM314 = PICO/SPDO/CAEU              GBA: 188   p. 35
         !    Lodgepole pine/Douglas spiraea/widefruit sedge      R6 E TP-279-87

         &ECOCLS_ROW('CLM314  ','PICO  ', 519.,'LP  ',  59.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   30 = CLM411 = PICO/XETE                   GBA: 194   p. 52
         !    Lodgepole pine/beargrass                            R6 E 104-85

         &ECOCLS_ROW('CLM411  ','PICO  ', 535.,'LP  ',  56.,   1,   1,   7),&

         !-----------------------------------------------------------------------
         !   31 = CLM911 = PICO/PIEN/ELPA2             GBA:  76   p. 45
         !    Lodgepole pine-Engel spruce/few-flowered spikerush  R6 E TP-279-87

         &ECOCLS_ROW('CLM911  ','PICO  ', 495.,'LP  ',  35.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   32 = CLS112 = PICO/ARTR-RHYO              GBA:  83   p. 36
         !    Lodgepole pine/sagebrush (rhyolite)                 R6 E 104-85

         &ECOCLS_ROW('CLS112  ','PICO  ', 180.,'LP  ',  41.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   33 = CLS211 = PICO/PUTR/STOC              GBA:  97   p. 40
         !    Lodgepole pine/bitterbrush/needlegrass              R6 E 104-85

         &ECOCLS_ROW('CLS211  ','PICO  ', 405.,'LP  ',  46.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   34 = CLS212 = PICO/PUTR/CAPE              GBA: 165   p. 44
         !    Lodgepole pine/bitterbrush/sedge                    R6 E 104-85

         &ECOCLS_ROW('CLS212  ','PICO  ', 405.,'LP  ',  52.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   35 = CLS213 = PICO/PUTR/FORB              GBA: 105   p. 35
         !    Lodgepole pine/bitterbrush/forb                     R6 E 104-85

         &ECOCLS_ROW('CLS213  ','PICO  ', 400.,'LP  ',  43.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   36 = CLS214 = PICO/PUTR/FEID              GBA: 128   p. 39
         !    Lodgepole pine/bitterbrush/fescue                   R6 E 104-85

         &ECOCLS_ROW('CLS214  ','PICO  ', 400.,'LP  ',  45.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   37 = CLS215 = PICO/RICE-PUTR/STOC         GBA:  92   p. 41
         !    Lodgepole pine/current-bitterbrush/needlegrass      R6 E 104-85

         &ECOCLS_ROW('CLS215  ','PICO  ', 370.,'LP  ',  41.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   38 = CLS216 = PICO/PUTR-RHYO              GBA: 111   p. 38
         !    Lodgepole pine/bitterbrush (rhyolite pumice)        R6 E 104-85

         &ECOCLS_ROW('CLS216  ','PICO  ', 345.,'LP  ',  36.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   39 = CLS311 = PICO/ARNE                   GBA:  55   p. 50
         !    Lodgepole pine/pinemat manzanita                    R6 E 104-85

         &ECOCLS_ROW('CLS311  ','PICO  ', 575.,'LP  ',  31.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   40 = CLS412 = PICO/VASC                   GBA: 126   p. 51
         !    Lodgepole pine/grouse huckleberry                   R6 E 104-85

         &ECOCLS_ROW('CLS412  ','PICO  ', 865.,'LP  ',  45.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   41 = CLS413 = PICO/VASC-FORB              GBA: 161   p. 12
         !    Lodgepole pine/grouse huckleberry/forb              R6 E 79-005

         &ECOCLS_ROW('CLS413  ','PICO  ', 444.,'LP  ',  55.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   42 = CLS414 = PICO/VASC/CAPE              GBA: 105   p. 13
         !    Lodgepole pine/grouse huckleberry/long-stolon sedge R6 E 79-005

         &ECOCLS_ROW('CLS414  ','PICO  ', 290.,'LP  ',  43.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   43 = CLS911 = PICO/CEVE-ARPA              GBA: 109   p. 45
         !    Lodgepole pine/snowbrush-manzanita                  R6 E 104-85

         &ECOCLS_ROW('CLS911  ','PICO  ', 575.,'LP  ',  44.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   44 = CMS111 = TSME/VASC-DES               GBA: 189   p. 24 p. 80
         !    Mountain hemlock/grouse huckleberry, Deschutes      R6 E 79-005
         !                                                        R6 E 104-85
         &ECOCLS_ROW('CMS111  ','TSME  ', 895.,'MH  ',  30.,   1,   1,   5),&
         !-----------------------------------------------------------------------
         !   45 = CPC211 = PIPO-JUOC/CELE/FEID         GBA: 108   p. 24
         !    Ponderosa-juniper/mahogany-bitterb-big sage/fescue  R6 E 79-004

         &ECOCLS_ROW('CPC211  ','PIPO  ', 345.,'PP  ',  82.,   1,   1,  10),&

         !-----------------------------------------------------------------------
         !   46 = CPF111 = PIPO/WYMO                   GBA: 100   p. 27
         !    Ponderosa pine/wooly wyethia                        R6 E 79-004

         &ECOCLS_ROW('CPF111  ','PIPO  ', 510.,'PP  ',  84.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   47 = CPG212 = PIPO/CAPE-FEID-LALA2        GBA: 189   p. 66
         !    Ponderosa pine/sedge-fescue-peavine                 R6 E 104-85

         &ECOCLS_ROW('CPG212  ','PIPO  ', 575.,'PP  ',  97.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   48 = CPH311 = PIPO-POTR/PONE              GBA: 124   p. 28
         !    Ponderosa pine/quaking aspen/bluegrass              R6 E 79-004

         &ECOCLS_ROW('CPH311  ','PIPO  ', 485.,'PP  ',  84.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   49 = CPS111 = PIPO/PUTR-ARTR/FEID         GBA:  91   p. 56
         !    Ponderosa pine/bitterbrush sagebrush/fescue         R6 E 104-85

         &ECOCLS_ROW('CPS111  ','PIPO  ', 285.,'PP  ',  70.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   50 = CPS112 = PIPO/PUTR-ARTR/SIHY         GBA:  55   p. 55
         !    Ponderosa pine/bitterbrush-sage/squirreltail (Rhyo) R6 E 104-85

         &ECOCLS_ROW('CPS112  ','PIPO  ', 335.,'PP  ',  75.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   51 = CPS121 = PIPO/ARTR/PONE              GBA:  99   p. 29
         !    Ponderosa pine/mtn big sagebrush/bluegrass          R6 E 79-004

         &ECOCLS_ROW('CPS121  ','PIPO  ', 450.,'PP  ',  82.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   52 = CPS211 = PIPO/PUTR/FEID              GBA: 122   p. 57
         !    Ponderosa pine/bitterbrush/fescue                   R6 E 104-85

         &ECOCLS_ROW('CPS211  ','PIPO  ', 460.,'PP  ',  81.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   53 = CPS212 = PIPO/PUTR/STOC              GBA: 108   p. 60b
         !    Ponderosa pine/bitterbrush/needlegrass              R6 E 104-85

         &ECOCLS_ROW('CPS212  ','PIPO  ', 440.,'PP  ',  85.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   54 = CPS213 = PIPO/PUTR-ARPA/STOC         GBA:  95   p. 61
         !    Ponderosa pine/bitterbrush-manzanita/needlegrass    R6 E 104-85

         &ECOCLS_ROW('CPS213  ','PIPO  ', 345.,'PP  ',  81.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   55 = CPS214 = PIPO/PUTR-ARPA/CAPE         GBA:  65   p. 64
         !    Ponderosa pine/bitterbrush-manzanita/sedge          R6 E 104-85

         &ECOCLS_ROW('CPS214  ','PIPO  ', 450.,'PP  ',  88.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   56 = CPS215 = PIPO/PUTR/CAPE              GBA: 100   p. 63
         !    Ponderosa pine/bitterbrush/sedge                    R6 E 104-85

         &ECOCLS_ROW('CPS215  ','PIPO  ', 425.,'PP  ',  89.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   57 = CPS216 = PIPO/PUTR/FEID-AGSP         GBA:  85   p. 53
         !    Ponderosa pine/bitterbrush/bunchgrass               R6 E 104-85

         &ECOCLS_ROW('CPS216  ','PIPO  ', 225.,'PP  ',  77.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   58 = CPS217 = PIPO/PUTR-ARPA/FEID         GBA: 123   p. 58
         !    Ponderosa pine/bitterbrush-manzanita/fescue         R6 E 104-85

         &ECOCLS_ROW('CPS217  ','PIPO  ', 425.,'PP  ',  76.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   59 = CPS218 = PIPO/PUTR/SIHY-RHYO         GBA: 111   p. 54
         !    Ponderosa pine/bitterbrush/squirreltail (rhyolite)  R6 E 104-85

         &ECOCLS_ROW('CPS218  ','PIPO  ', 385.,'PP  ',  80.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   60 = CPS311 = PIPO/PUTR-CEVE/STOC         GBA: 143   p. 62
         !     Ponderosa pine/bitterbrush-snowbrush/needlegrass   R6 E 104-85

         &ECOCLS_ROW('CPS311  ','PIPO  ', 550.,'PP  ',  85.,   1,   1,  10),&

         !-----------------------------------------------------------------------
         !   61 = CPS312 = PIPO/PUTR-CEVE/CAPE         GBA:  97   p. 65
         !    Ponderosa pine/bitterbrush-snowbrush/sedge          R6 E 104-85

         &ECOCLS_ROW('CPS312  ','PIPO  ', 345.,'PP  ',  89.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   62 = CPS314 = PIPO/PUTR-CEVE/FEID         GBA: 145   p. 59
         !    Ponderosa pine/bitterbrush-snowbrush/fescue         R6 E 104-85

         &ECOCLS_ROW('CPS314  ','PIPO  ', 365.,'PP  ',  90.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   63 = CPS511 = PIPO/SYAL-FLOOD             GBA: 187   p. 27
         !    Ponderosa pine/common snowberry-floodplain          R6 E TP-279-87

         &ECOCLS_ROW('CPS511  ','PIPO  ', 516.,'PP  ', 101.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   64 = CRG111 = ABMAS/CAPE                  GBA: 288   p. 22
         !    Shasta red fir/long-stolon sedge                    R6 E 79-005

         &ECOCLS_ROW('CRG111  ','ABMAS ', 745.,'RF  ', 120.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   65 = CRS111 = ABMAS/ARNE                  GBA: 128   p. 72
         !    Mixed conifer/manzanita                             R6 E 104-85

         &ECOCLS_ROW('CRS111  ','ABMAS ', 725.,'RF  ',  79.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   66 = CRS112 = ABMAS-TSME/ARNE/CAPE        GBA: 215   p. 23
         !    Shasta red fir-Mtn hemlock/pinemat manzanita/sedge  R6 E 79-005

         &ECOCLS_ROW('CRS112  ','ABMAS ', 910.,'RF  ',  99.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   67 = CRS311 = ABMAS-ABCO/CACH-CHUM/CAPE   GBA: 277   p. 21
         !    Shasta red fir-white fir/chink-prince's pine/sedge  R6 E 79-005

         &ECOCLS_ROW('CRS311  ','ABMAS ', 775.,'RF  ', 114.,   1,   1,   9),&
         !-----------------------------------------------------------------------
         !   68 = CWC111 = ABCO-PIPO-CADE/AMAL         GBA: 265   p. 34
         !    White fir-ponderosa pine-incense cedar/serviceberry R6 E 79-004

         &ECOCLS_ROW('CWC111  ','ABCO  ', 665.,'WF  ',  58.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   69 = CWC211 = ABCO/CEVE-CACH/PTAQ         GBA: 159   p. 75
         !    Mixed conifer/snowbrush-chinkquapin/brackenfern     R6 E 104-85

         &ECOCLS_ROW('CWC211  ','PIPO  ', 675.,'PP  ',  96.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   70 = CWC212 = ABCO/CEVE-CACH/CARU         GBA: 175   p. 74
         !    Mixed conifer/snowbrush-chinkquapin/pinegrass       R6 E 104-85

         &ECOCLS_ROW('CWC212  ','PIPO  ', 630.,'PP  ',  95.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   71 = CWC213 = ABCO/CEVE/CAPE-PTAQ         GBA: 146   p. 69
         !    Mixed conifer/snowbrush/sedge-bracken               R6 E 104-85

         &ECOCLS_ROW('CWC213  ','PIPO  ', 645.,'PP  ',  87.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   72 = CWC215 = ABCO-PSME/CEVE-ARUV         GBA: 243   p. 17
         !    Mixed conifer/snowbrush-bearberry                   R6 E 79-005

         &ECOCLS_ROW('CWC215  ','ABCO  ', 671.,'WF  ',  78.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   73 = CWC311 = ABCO-PICO/CAPE5-STOC        GBA: 207   p. 30
         !    White fir-lodgepole pine/long-stolon sedge-needlegr R6 E 79-004

         &ECOCLS_ROW('CWC311  ','ABCO  ', 770.,'WF  ',  54.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   74 = CWC411 = ABCO-PIPO-PILA/RIVI         GBA: 226   p. 35
         !    White fir-ponderosa pine-white pine/sticky currant  R6 E 79-004

         &ECOCLS_ROW('CWC411  ','ABCO  ', 910.,'WF  ',  56.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   75 = CWC412 = ABCO-PIPO-PILA/ARPA         GBA: 241   p. 33
         !    White fir-ponderosa pine-sugar pine/manzanita       R6 E 79-004

         &ECOCLS_ROW('CWC412  ','ABCO  ', 510.,'WF  ',  68.,   1,   1,   4),&

         !-----------------------------------------------------------------------
         !   76 = CWC911 = PIEN-BOTTOMS                GBA: 247   p. 79
         !    Engelmann spruce bottomlands                        R6 E 104-85

         &ECOCLS_ROW('CWC911  ','PIEN  ', 682.,'ES  ',  86.,   1,   1,   8),&
         !-----------------------------------------------------------------------
         !   77 = CWF431 = ABCO/CLUN                   GBA: 316   p. 47
         !    White fir/queencup beadlily                         R6 E TP-279-87

         &ECOCLS_ROW('CWF431  ','ABCO  ', 872.,'WF  ',  81.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   78 = CWH111 = ABCO/CEVE-CACH              GBA: 140   p. 73
         !    Mixed conifer/snowberry-chinquapin                  R6 E 104-85

         &ECOCLS_ROW('CWH111  ','PIPO  ', 675.,'PP  ',  91.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   79 = CWH112 = ABCO/CACH-PAMY-CHUM         GBA: 237   p. 20
         !    White fir/chinquapin-boxwood-prince's pine          R6 E 79-005

         &ECOCLS_ROW('CWH112  ','ABCO  ', 750.,'WF  ',  84.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   80 = CWH211 = ABCO-PIPO-POTR/CAPE         GBA: 136   p. 36
         !    White fir-ponderosa pine-aspen/long-stolon sedge    R6 E 79-004

         &ECOCLS_ROW('CWH211  ','PIPO  ', 270.,'PP  ',  84.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   81 = CWM111 = ABCO/ALTE                   GBA: 220   p. 16
         !    White fir-alder/shrub meadow                        R6 E 79-005

         &ECOCLS_ROW('CWM111  ','ABCO  ', 607.,'WF  ',  81.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   82 = CWS112 = ABCO/CEVE-ARPA              GBA: 137   p. 70
         !    Mixed conifer/snowbrush-manzanita                   R6 E 104-85

         &ECOCLS_ROW('CWS112  ','PIPO  ', 660.,'PP  ',  85.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   83 = CWS113 = ABCO/CEVE-ARPA/CAPE-PEEU    GBA: 254   p. 71
         !    M conifer/manzanita-snowbrush/sedge-penstemon       R6 E 104-85

         &ECOCLS_ROW('CWS113  ','PIPO  ', 660.,'PP  ',  88.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   84 = CWS114 = ABCO/CEVE                   GBA: 118   p. 67
         !    Mixed conifer/snowbrush                             R6 E 104-85

         &ECOCLS_ROW('CWS114  ','PIPO  ', 725.,'PP  ',  86.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   85 = CWS115 = ABCO/CEVE/CAPE              GBA: 149   p. 68
         !    Mixed conifer/snowbrush/sedge                       R6 E 104-85

         &ECOCLS_ROW('CWS115  ','PIPO  ', 790.,'PP  ',  88.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   86 = CWS116 = ABCO/CEVE-CEPR/FRVI         GBA:  81   p. 18
         !    Mixed conifer/snowbrush-squawcarpet/strawberry      R6 E 79-005

         &ECOCLS_ROW('CWS116  ','ABCO  ', 560.,'WF  ',  65.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   87 = CWS117 = ABCO-PIPO/ARPA-BERE         GBA: 103   p. 32
         !    White fir-ponderosa pine/manzanita-Oregon grape     R6 E 79-004

         &ECOCLS_ROW('CWS117  ','PIPO  ', 570.,'PP  ',  86.,   1,   1,  10),&
         !-----------------------------------------------------------------------
         !   88 = CWS312 = ABCO/SYAL/FRVI              GBA: 128   p. 19
         !    White fir/snowberry/strawberry                      R6 E 79-005

         &ECOCLS_ROW('CWS312  ','ABCO  ', 485.,'WF  ',  69.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   89 = CWS313 = ABCO-PIPO/SYAL/STJA         GBA: 240   p. 31
         !    White fir-ponderosa pine/snowberry/starwort         R6 E 79-004

         &ECOCLS_ROW('CWS313  ','ABCO  ', 810.,'WF  ',  63.,   1,   1,   4),&
         !-----------------------------------------------------------------------
         !   90 = HQM121 = POTR/ELGL                   GBA: 168   p. 61
         !    Quaking aspen/blue wildrye                          R6 E TP-279-87

         &ECOCLS_ROW('HQM121  ','PICO  ', 464.,'LP  ',  55.,   1,   1,   7),&

         !-----------------------------------------------------------------------
         !   91 = HQM411 = POTR-PICO/SPDO/CAEU         GBA: 232   p. 63
         !    Q aspen-lodgepole pine/Doug spiraea/widefruit sedge R6 E TP-279-87

         &ECOCLS_ROW('HQM411  ','PICO  ', 640.,'LP  ',  59.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   92 = HQS221 = POTR/SYAL/ELGL              GBA: 216   p. 59
         !    Quaking aspen/common snowberry/blue wildrye         R6 E TP-279-87

         &ECOCLS_ROW('HQS221  ','PIPO  ', 596.,'PP  ', 101.,   1,   1,  10)]

  !-----------------------------------------------------------------------
  ! WC: formerly ECOCLS_WC (wc/ecocls_wc_mod.f90; upstream wc/ecocls.f)
  !-----------------------------------------------------------------------
  !  THE MAX SDI VALUES FOR THE FOLLOWING PLANT ASSOCIATIONS ARE FROM
  !  AN R6 ALL CVS DATA STUDY, JUNE 2008: 8-14,16-21,23-39,41-45,49-52,
  !  54,56-60,62-67,69-74,76-83,86-89,91-103,105,107-139
  type(ECOCLS_ROW), parameter :: ECOCLS_WC(139) = [ &
         !-----------------------------------------------------------------------
         !      ALPHA    SCIEN          ALPHA        NUM  SITE FVS  PLANT
         !       ECO      SITE      MAX  SITE  SITE  IN   SPP  SEQ  ASSOCIATION
         !      CLASS     SPEC      SDI  SPEC  INDX  ECO  FLAG NUM  REFERENCE
         !-----------------------------------------------------------------------
         !    1 = TSME-ABLA2/PONE4                     GBA: 253   p. 31
         !    Mountain hemlock-subalpine fir/Newberry's knotweed  R6 TP-08-95

         &ECOCLS_ROW('CAF211  ','TSME  ', 698.,'MH  ',  14.,   1,   1,  20),&
         !-----------------------------------------------------------------------
         !    2 = TSME-ABLA2/ASLE2                     GBA: 196   p. 19
         !    Mountain hemlock-subalpine fir/Cascades aster       R6 TP-08-95

         &ECOCLS_ROW('CAF311  ','TSME  ', 541.,'MH  ',  15.,   1,   1,  20),&
         !----------------------------------------------------------------------
         !    3 = TSME-ABLA2/FEVI                      GBA: 135   p. 23
         !    Mountain hemlock-subalpine fir/green fescue         R6 TP-08-95

         &ECOCLS_ROW('CAG211  ','TSME  ', 373.,'MH  ',  12.,   1,   1,  20),&
         !----------------------------------------------------------------------
         !    4 = TSME/LUHI                            GBA: 297   p. 35
         !    Mountain hemlock/Hitchcock's woodrush               R6 TP-08-95

         &ECOCLS_ROW('CAG311  ','TSME  ', 820.,'MH  ',  17.,   1,   1,  20),&
         !----------------------------------------------------------------------
         !    5 = TSME-PIAL/LUHI                       GBA: 257   p. 47
         !    Mountain hemlock-whitebark pine/Hitchc woodrush     R6 TP-08-95

         &ECOCLS_ROW('CAG312  ','TSME  ', 709.,'MH  ',  13.,   1,   1,  20),&
         !-----------------------------------------------------------------------
         !    6 = TSME/PHEM-VADE                       GBA: 269   p. 43
         !    Mountain hemlock/red mtn heather-delicious huckleb  R6 TP-08-95

         &ECOCLS_ROW('CAS211  ','TSME  ', 742.,'MH  ',  16.,   1,   1,  20),&
         !-----------------------------------------------------------------------
         !    7 = TSME-ABLA2/JUOC4                     GBA: 466   p. 27
         !    Mountain hemlock-subalpine fir/mtn juniper          R6 TP-08-95

         &ECOCLS_ROW('CAS411  ','TSME  ',1286.,'MH  ',  12.,   1,   1,  20),&
         !-----------------------------------------------------------------------
         !    8 = PSME-TSHE/BENE                       GBA: 400   p. 78
         !    Douglas-fir-western hemlock/dwarf Oregon grape      R6 E 257-B-86

         &ECOCLS_ROW('CDC711  ','PSME  ', 810.,'DF  ', 145.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !    9 = PSME-TSHE/RHMA                       GBA: 317   p. 82
         !    Douglas-fir-western hemlock/rhododendron            R6 E 257-B-86

         &ECOCLS_ROW('CDC712  ','PSME  ', 785.,'DF  ', 133.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   10 = PSME-TSHE/GASH                       GBA: 404   p. 86
         !    Douglas-fir-western hemlock/salal                   R6 E 257-B-86

         &ECOCLS_ROW('CDC713  ','PSME  ', 685.,'DF  ', 138.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   11 = PSME/HODI-BENE                       GBA: 311   p. 62
         !    Douglas-fir/oceanspray-dwarf Oregon grape           R6 E 257-B-86

         &ECOCLS_ROW('CDS211  ','PSME  ', 770.,'DF  ', 115.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   12 = PSME/HODI/GRASS                      GBA: 312   p. 66
         !    Douglas-fir/oceanspray/grass                        R6 E 257-B-86

         &ECOCLS_ROW('CDS212  ','PSME  ', 565.,'DF  ', 121.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   13 = PSME/HODI-WHMO                       GBA: 290   p. 70
         !    Douglas-fir/oceanspray-whipple vine                 R6 E 257-B-86

         &ECOCLS_ROW('CDS213  ','PSME  ', 670.,'DF  ', 106.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   14 = PSME/SYMO-WIL                        GBA: 496   p. 74
         !    Douglas-fir/snowberry (Willamette)                  R6 E 257-B-86

         &ECOCLS_ROW('CDS641  ','PSME  ', 740.,'DF  ', 123.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   15 = ABAM-TSHE/RHMA-GASH                  GBA: 276   p. 49
         !    Pac silver fir-W. hemlock/rhododendron-salal        R6 E 100-82

         &ECOCLS_ROW('CFC251  ','PSME  ', 762.,'DF  ', 101.,   1,   1,  16),&

         !-----------------------------------------------------------------------
         !   16 = ABAM-ABGR/SMST                       GBA: 496   p. 98
         !    Pac silver fir-grand fir/false solomonseal          R6 E 257-B-86

         &ECOCLS_ROW('CFC311  ','PSME  ', 935.,'DF  ', 133.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   17 = ABAM/TIUN                            GBA: 315   p. 61
         !    Pac silver fir/coolwort foamflower                  R6 E 130a-83

         &ECOCLS_ROW('CFF152  ','ABAM  ',1095.,'SF  ', 120.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   18 = ABAM/OXOR                            GBA: 500   p. 33
         !   Pac silver fir/oxalis                                R6 E 100-82

         &ECOCLS_ROW('CFF153  ','ABPR  ',1050.,'NF  ', 135.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   19 = ABAM/TIUN-STRO                       GBA: 501   p. 100
         !    Pac silver fir/foamflower-rosy twisted stalk        R6 E TP-028-91

         &ECOCLS_ROW('CFF154  ','ABAM  ', 960.,'SF  ', 134.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   20 = ABAM/ACTR-MBS                        GBA: 410   p. 84
         !    Pac silver fir/vanilla leaf (Mt Baker/Snoq)         R6 E TP-028-91

         &ECOCLS_ROW('CFF250  ','PSME  ', 900.,'DF  ', 155.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   21 = ABAM/ACTR-CLUN                       GBA: 415   p. 57
         !    Pac silver fir/vanilla leaf-queencup beadlily       R6 E 130a-83

         &ECOCLS_ROW('CFF253  ','ABPR  ', 955.,'NF  ', 134.,   1,   1,   7),&
         !-----------------------------------------------------------------------
         !   22 = ABAM/XETE-MBS                        GBA: 507   p. 132
         !   Pac silver fir/beargrass (Mt Baker/Snoq)             R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CFF312  ','ABPR  ',1399.,'NF  ', 117.,   1,   1,   7),&
         !----------------------------------------------------------------------
         !   23 = ABAM/RUPE-BLSP                       GBA: 627   p. 98
         !    Pac silver fir/five-leaved bramble-deerfern         R6 E TP-028-91

         &ECOCLS_ROW('CFF450  ','ABAM  ',1110.,'SF  ', 142.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   24 = ABAM/LYAM                            GBA: 744   p. 90
         !    Pac silver fir/skunkcabbage                         R6 E TP-028-91

         &ECOCLS_ROW('CFM111  ','ABAM  ', 715.,'SF  ', 134.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   25 = ABAM/BENE-MBS                        GBA: 242   p. 86
         !    Pac silver fir/Oregon grape (Mt Baker/Snoqualamie)  R6 E TP-028-91

         &ECOCLS_ROW('CFS110  ','ABPR  ', 820.,'NF  ', 109.,   1,   1,   7),&
         !---------------------------------------------------------------------
         !   26 = ABAM/BENE                            GBA: 274   p. 56
         !   Pac silver fir/dwarf Oregon grape                    R6 E 130a-83

         &ECOCLS_ROW('CFS151  ','TSHE  ',1035.,'WH  ',  64.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   27 = ABAM/GASH-GP                         GBA: 324   p. 55
         !   Pac silver fir/Salal (Giff Pinchot)                  R6 E 130a-83

         &ECOCLS_ROW('CFS152  ','ABAM  ',1035.,'SF  ', 108.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   28 = ABAM/GASH-BENE                       GBA: 210   p. 88
         !   Pac silver fir/salal-Oregon grape                    R6 E TP-028-91

         &ECOCLS_ROW('CFS154  ','ABAM  ',1040.,'SF  ', 115.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   29 = ABAM/VAAL-BENE                       GBA: 410   p. 104
         !   Pac silver fir/Alaska huckleberry-Oregon grape       R6 E TP-028-91

         &ECOCLS_ROW('CFS216  ','ABAM  ',1015.,'SF  ', 124.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   30 = ABAM/VAME-VASI                       GBA: 442   p. 128
         !   Pac silver fir/big huckleberry-Sitka valerian        R6 E TP-028-91

         &ECOCLS_ROW('CFS221  ','ABAM  ', 900.,'SF  ',  99.,   1,   1,   1),&

         !---------------------------------------------------------------------
         !   31 = ABAM/VAME-STRO                       GBA: 546   p. 124
         !   Pac silver fir/big huckleberry-rosy twisted stalk    R6 E TP-028-91

         &ECOCLS_ROW('CFS222  ','ABAM  ', 975.,'SF  ', 118.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   32 = ABAM/VAME-VAAL                       GBA: 302   p. 126
         !   Pac silver fir/big huckleberry-Alaska huckleberry    R6 E TP-028-91

         &ECOCLS_ROW('CFS223  ','ABAM  ', 935.,'SF  ', 102.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   33 = ABAM/VAME                            GBA: 241   p. 120
         !   Pac silver fir/big huckleberry                       R6 E TP-028-91

         &ECOCLS_ROW('CFS224  ','ABAM  ',1100.,'SF  ', 100.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   34 = ABAM/VAAL-MADI2                      GBA: 643   p. 110
         !   Pac silver fir/Ak huckleberry-false lily-of-the-val  R6 E TP-028-91

         &ECOCLS_ROW('CFS225  ','ABAM  ', 945.,'SF  ', 126.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   35 = ABAM/VAAL-TIUN-MBS                   GBA: 517   p. 116
         !   Pac silver fir/Alaska huckleberry-foamflower         R6 E TP-028-91

         &ECOCLS_ROW('CFS226  ','ABAM  ',1030.,'SF  ', 136.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   36 = ABAM/VAME-PYSE                       GBA: 299   p. 122
         !   Pac silver fir/big huckleberry-sidebells pyrola      R6 E TP-028-91

         &ECOCLS_ROW('CFS229  ','ABAM  ',1110.,'SF  ', 108.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   37 = ABAM/VAAL-GASH-MBS                   GBA: 476   p. 108
         !   Pac silver fir/Alaska huckleberry-salal (Mt B/Snoq)  R6 E TP-028-91

         &ECOCLS_ROW('CFS230  ','ABAM  ', 830.,'SF  ', 101.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   38 = ABAM/VAAL-POMU                       GBA: 955   p. 112
         !   Pac silver fir/Alaska huckleberry-swordfern          R6 E TP-028-91

         &ECOCLS_ROW('CFS231  ','ABAM  ',1035.,'SF  ', 148.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   39 = ABAM/VAME/XETE                       GBA: 286   p. 66
         !   Pac silver fir/big huckleberry/beargrass             R6 E 130a-83

         &ECOCLS_ROW('CFS251  ','ABAM  ', 955.,'SF  ',  94.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   40 = ABAM/VAME-XETE-MBS                   GBA: 386   p. 130
         !   Pac silver fir/big huckleberry-beargrass (Mt B/Snoq) R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CFS252  ','ABAM  ',1065.,'SF  ',  94.,   1,   1,   1),&
         !-----------------------------------------------------------------------
         !   41 = ABAM/VAAL/COCA                       GBA: 407   p. 45
         !   Pac silver fir/Alaska huckleberry/dogwood bunchberry R6 E 100-82

         &ECOCLS_ROW('CFS253  ','ABPR  ', 975.,'NF  ', 110.,   1,   1,   7),&
         !----------------------------------------------------------------------
         !   42 = ABAM/MEFE                            GBA: 278   p. 64
         !   Pac silver fir/fool's huckleberry                    R6 E 130a-83

         &ECOCLS_ROW('CFS254  ','ABAM  ',1035.,'SF  ', 103.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !   43 = ABAM/VAAL-GASH                       GBA: 294   p. 60
         !   Pac silver fir/Alaska huckleberry-salal              R6 E 130a-83

         &ECOCLS_ROW('CFS255  ','ABAM  ', 880.,'SF  ', 113.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   44 = ABAM/VAME/CLUN                       GBA: 243   p. 65
         !   Pac silver fir/big huckleberry/queencup beadlily     R6 E 130a-83

         &ECOCLS_ROW('CFS256  ','ABAM  ', 980.,'SF  ', 113.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   45 = ABAM/VAAL                            GBA: 250   p. 59
         !   Pac silver fir/Alaska huckleberry                    R6 E 130a-83

         &ECOCLS_ROW('CFS257  ','ABAM  ', 985.,'SF  ', 111.,   1,   1,   1),&

         !----------------------------------------------------------------------
         !   46 = ABAM/VAAL-MBS                        GBA: 366   p. 102
         !   Pac silver fir/Alaska huckleberry (Mt Baker/Snoq)    R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CFS258  ','ABAM  ',1010.,'SF  ', 116.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   47 = ABAM/VAAL-XETE-MBS                   GBA: 227   p. 118
         !   Pac silver fir/Alaska huckleberry-beargrass (MB/SQ)  R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CFS259  ','ABAM  ', 626.,'SF  ',  94.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   48 = ABAM/VAAL-CLUN-MBS                   GBA: 556   p. 106
         !   Pac silver fir/AK huckleberry-queen's cup (MB/SQ)    R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CFS260  ','ABAM  ',1535.,'SF  ', 128.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   49 = ABAM/OPHO                            GBA: 370   p. 62
         !   Pac silver fir/devil's club                          R6 E 130a-83

         &ECOCLS_ROW('CFS351  ','ABAM  ', 825.,'SF  ', 130.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   50 = ABAM/OPHO-VAAL                       GBA: 585   p. 92
         !   Pac silver fir/devil's club-Alaska huckleberry       R6 E TP-028-91

         &ECOCLS_ROW('CFS352  ','ABAM  ',1030.,'SF  ', 133.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   51 = ABAM/RHAL-GP                         GBA: 214   p. 63
         !   Pac silver fir/Cascades azalea (Gifford Pinchot)     R6 E 130a-83

         &ECOCLS_ROW('CFS550  ','ABAM  ',1120.,'SF  ', 102.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   52 = ABAM/RHAL/XETE                       GBA: 282   p. 37
         !   Pac silver fir/Cascades azalea/beargrass             R6 E 100-82

         &ECOCLS_ROW('CFS551  ','PSME  ', 815.,'DF  ',  73.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   53 = ABAM/RHAL/CLUN                       GBA: 282   p. 35
         !   Pac silver fir/Cascades azalea/queencup beadlily     R6 E 100-82

         &ECOCLS_ROW('CFS552  ','PSME  ', 778.,'DF  ',  73.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   54 = ABAM/RHAL-VAME                       GBA: 241   p. 96
         !   Pac silver fir/white rhododendron-big huckleberry    R6 E TP-028-91

         &ECOCLS_ROW('CFS554  ','ABAM  ', 995.,'SF  ',  93.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   55 = ABAM/RHAL-VAAL                       GBA: 259   p. 94
         !   Pac silver fir/white rhododendron-Alaska huckleberry R6 E TP-028-91

         &ECOCLS_ROW('CFS555  ','ABAM  ', 715.,'SF  ',  98.,   1,   1,   1),&
         !----------------------------------------------------------------------
         !   56 = ABAM/ACCI/TIUN                       GBA: 505   p. 43
         !   Pac silver fir/vine maple/coolwort foamflower        R6 E 100-82

         &ECOCLS_ROW('CFS651  ','ABPR  ',1030.,'NF  ', 140.,   1,   1,   7),&
         !---------------------------------------------------------------------
         !   57 = ABAM/RHMA-BENE                       GBA: 296   p. 55
         !   Pac silver fir/rhododendron-dwarf Oregon grape       R6 E 100-82

         &ECOCLS_ROW('CFS652  ','PSME  ',1010.,'DF  ', 104.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   58 = ABAM/RHMA/XETE                       GBA: 501   p. 57
         !   Pac silver fir/rhododendron/beargrass                R6 E 100-82

         &ECOCLS_ROW('CFS653  ','ABPR  ', 910.,'NF  ',  96.,   1,   1,   7),&
         !---------------------------------------------------------------------
         !   59 = ABAM/RHMA-VAAL/COCA                  GBA: 347   p. 47
         !   Pac silver fir/rhododendron-Ak huckleb/dogwood bunch R6 E 100-82

         &ECOCLS_ROW('CFS654  ','PSME  ', 995.,'DF  ',  97.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   60 = TSHE-PSME/HODI                       GBA: 372   p. 102
         !   Western hemlock-Douglas-fir/oceanspray               R6 E 230A-86

         &ECOCLS_ROW('CHC212  ','PSME  ', 675.,'DF  ', 120.,   1,   1,  16),&

         !-------------------------------------------------------------------
         !   61 = TSHE-PSME-ARME                       GBA: 385   p. 105
         !   Western hemlock-Douglas-fir-madrone                  R6 E 230A-86

         &ECOCLS_ROW('CHC213  ','PSME  ',1063.,'DF  ', 105.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   62 = TSHE/OXOR-WILL                       GBA: 467   p. 202
         !   Western hemlock/Oregon oxalis (Willamette)           R6 E 257-86

         &ECOCLS_ROW('CHF111  ','PSME  ', 800.,'DF  ', 158.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !   63 = TSHE/POMU-MTH                        GBA: 466   p. 73
         !   Western hemlock/swordfern  (Mt Hood)                 R6 E 232A-86

         &ECOCLS_ROW('CHF123  ','TSHE  ', 770.,'WH  ',  95.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   64 = TSHE/POMU-OXOR                       GBA: 527   p. 75
         !   Western hemlock/swordfern-oxalis                     R6 E 232A-86

         &ECOCLS_ROW('CHF124  ','TSHE  ', 905.,'WH  ', 102.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   65 = TSHE/POMU-GP                         GBA: 431   p. 82
         !   Western hemlock/swordfern (Gifford Pinchot)          R6 E 230A-86

         &ECOCLS_ROW('CHF125  ','TSHE  ', 740.,'WH  ',  96.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   66 = TSHE/POMU-GASH                       GBA: 311   p. 54
         !   Western hemlock/swordfern-salal                      R6 E TP-028-91

         &ECOCLS_ROW('CHF133  ','PSME  ',1005.,'DF  ', 151.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   67 = TSHE/POMU-BENE                       GBA: 543   p. 52
         !   Western hemlock/swordfern-Oregon grape               R6 E TP-028-91

         &ECOCLS_ROW('CHF134  ','PSME  ',1090.,'DF  ', 154.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   68 = TSHE/POMU-TITR-MBS                   GBA: 555   p. 56
         !   Western hemlock/swordfern-foamflower                 R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CHF135  ','TSHE  ',1532.,'WH  ', 123.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   69 = TSHE/POMU-WILL                       GBA: 402   p. 234
         !   Western hemlock/swordfern (Willamette)               R6 E 257-86

         &ECOCLS_ROW('CHF151  ','PSME  ', 870.,'DF  ', 159.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   70 = TSHE/ACTR                            GBA: 402   p. 90
         !   Western hemlock/vanilla leaf                         R6 E 230A-86

         &ECOCLS_ROW('CHF221  ','PSME  ', 960.,'DF  ', 147.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   71 = TSHE/TITR                            GBA: 564   p. 80
         !   Western hemlock/coolwort foamflower                  R6 E 230A-86

         &ECOCLS_ROW('CHF222  ','PSME  ', 975.,'DF  ', 170.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   72 = TSHE/TITR-GYDR                       GBA: 1121  p. 58
         !   Western hemlock/foamflower-oak fern                  R6 E TP-028-91

         &ECOCLS_ROW('CHF250  ','PSME  ', 965.,'DF  ', 164.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   73 = TSHE/LIBO2                           GBA: 525   p. 238
         !   Western hemlock/twinflower                           R6 E 257-86

         &ECOCLS_ROW('CHF321  ','PSME  ',1020.,'DF  ', 148.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   74 = TSHE/ATFI                            GBA: 601   p. 72
         !   Western hemlock/ladyfern                             R6 E 230A-86

         &ECOCLS_ROW('CHF421  ','PSME  ', 880.,'DF  ', 174.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   75 = TSHE/LYAM                            GBA: 408   p. 68
         !   Western hemlock/American yellow skunkcabbage         R6 E 232A-86

         &ECOCLS_ROW('CHM121  ','PSME  ',1126.,'DF  ', 128.,   1,   1,  16),&

         !---------------------------------------------------------------------
         !   76 = TSHE/GASH-WILL                       GBA: 334   p. 230
         !   Western hemlock/salal (Willamette)                   R6 E 257-86

         &ECOCLS_ROW('CHS111  ','PSME  ', 740.,'DF  ', 137.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   77 = TSHE/BENE/OXOR                       GBA: 514   p. 190
         !   Western hemlock/dwarf Oregon grape/Oregon oxalis     R6 E 257-86

         &ECOCLS_ROW('CHS113  ','PSME  ', 770.,'DF  ', 159.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   78 = TSHE/BENE/ACTR                       GBA: 476   p. 198
         !   Western hemlock/dwarf Oregon grape/vanilla leaf      R6 E 257-86

         &ECOCLS_ROW('CHS114  ','PSME  ',1010.,'DF  ', 158.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   79 = TSHE/BENE-GASH                       GBA: 440   p. 62
         !   Western hemlock/dwarf Oregon grape-salal             R6 E 232A-86

         &ECOCLS_ROW('CHS124  ','TSHE  ', 845.,'WH  ',  93.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !   80 = TSHE/BENE                            GBA: 424   p. 93
         !   Western hemlock/dwarf Oregon grape                   R6 E 230A-86

         &ECOCLS_ROW('CHS125  ','TSHE  ',1020.,'WH  ',  82.,   1,   1,  19),&
         !-----------------------------------------------------------------------
         !   81 = TSHE/BENE/POMU                       GBA: 380   p. 64
         !   Western hemlock/dwarf Oregon grape/swordfern         R6 E 232A-86

         &ECOCLS_ROW('CHS126  ','TSHE  ', 835.,'WH  ',  89.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !   82 = TSHE/BENE-GASH-GP                    GBA: 381   p. 95
         !   Western hemlock/dwarf Oregon grape-salal (Giff Pin)  R6 E 230A-86

         &ECOCLS_ROW('CHS127  ','PSME  ', 925.,'DF  ', 134.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   83 = TSHE/GASH-GP                         GBA: 317   p. 97
         !   Western hemlock/salal (Gifford Pinchot)              R6 E 230A-86

         &ECOCLS_ROW('CHS128  ','PSME  ', 820.,'DF  ', 123.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   84 = TSHE/GASH-MBS                        GBA: 286   p. 40
         !   Western hemlock/salal (Mt Baker/Snoqual)             R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CHS129  ','PSME  ', 789.,'DF  ', 100.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   85 = TSHE/BENE-MBS                        GBA: 399   p. 36
         !   Western hemlock/Oregon grape (Mt Baker/Snoq)         R6 E TP-028-91
         !                                                        & Devlin memo
         &ECOCLS_ROW('CHS130  ','PSME  ',1101.,'DF  ', 122.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   86 = TSHE/GASH-BENE                       GBA: 348   p. 42
         !   Western hemlock/salal-Oregon grape                   R6 E TP-028-91

         &ECOCLS_ROW('CHS135  ','PSME  ',1225.,'DF  ', 117.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   87 = TSHE/GASH-VAME                       GBA: 303   p. 44
         !   Western hemlock/salal-big huckleberry                R6 E TP-028-91

         &ECOCLS_ROW('CHS140  ','PSME  ', 890.,'DF  ',  89.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   88 = TSHE/BENE-CHME                       GBA: 273   p. 38
         !   Western hemlock/Oregon grape-little prince's pine    R6 E TP-028-91

         &ECOCLS_ROW('CHS141  ','PSME  ',1070.,'DF  ', 103.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   89 = TSHE/ACCI/ACTR                       GBA: 238   p. 56
         !   Western hemlock/vine maple/vanilla leaf              R6 E 232A-86

         &ECOCLS_ROW('CHS223  ','PSME  ', 880.,'DF  ', 141.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !   90 = TSHE/CONU/ACTR                       GBA: 420   p. 100
         !   Western hemlock/dogwood/vanilla leaf                 R6 E 230A-86

         &ECOCLS_ROW('CHS224  ','PSME  ',1159.,'DF  ', 142.,   1,   1,  16),&

         !---------------------------------------------------------------------
         !   91 = TSHE/ACCI-BENE                       GBA: 478   p. 34
         !   Western hemlock/vine maple-Oregon grape              R6 E TP-028-91

         &ECOCLS_ROW('CHS251  ','PSME  ', 955.,'DF  ', 136.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   92 = TSHE/RHMA/XETE-MTH                   GBA: 165   p. 83
         !   Western hemlock/rhododendron/beargrass (Mt Hood)     R6 E 232A-86

         &ECOCLS_ROW('CHS325  ','PSME  ', 845.,'DF  ',  97.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   93 = TSHE/RHMA-VAAL/COCA                  GBA: 229   p. 81
         !   W hemlock/rhododendron-AK huckleberry/dogwood bunchb R6 E 232A-86

         &ECOCLS_ROW('CHS326  ','PSME  ', 885.,'DF  ', 130.,   1,   1,  16),&
         !-------------------------------------------------------------------
         !   94 = TSHE/RHMA-GASH-MTH                   GBA: 299   p. 79
         !   Western hemlock/rhododendron-salal (Mt Hood)         R6 E 232A-86

         &ECOCLS_ROW('CHS327  ','TSHE  ', 700.,'WH  ',  77.,   1,   1,  19),&
         !------------------------------------------------------------------
         !   95 = TSHE/RHMA-BENE-MTH                   GBA: 388   p. 77
         !   W hemlock/rhododendron-dwarf Oregon grape (Mt Hood)  R6 E 232A-86

         &ECOCLS_ROW('CHS328  ','TSHE  ', 835.,'WH  ',  82.,   1,   1,  19),&
         !----------------------------------------------------------------
         !   96 = TSHE/RHMA-GASH-WILL                  GBA: 338   p. 222
         !   Western hemlock/rhododendron-salal (Willamette)      R6 E 257-86

         &ECOCLS_ROW('CHS351  ','PSME  ', 890.,'DF  ', 128.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   97 = TSHE/RHMA-BENE-WILL                  GBA: 367   p. 214
         !    W hemlock/rhododendron-dwarf OR grape (Willamette)  R6 E 257-86

         &ECOCLS_ROW('CHS352  ','PSME  ', 930.,'DF  ', 136.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !   98 = TSHE/RHMA/XETE-WILL                  GBA: 298   p. 210
         !   Western hemlock/rhododendron/beargrass (Willamette)  R6 E 257-86

         &ECOCLS_ROW('CHS353  ','PSME  ', 970.,'DF  ', 122.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !   99 = TSHE/RHMA/OXOR                       GBA: 495   p. 218
         !   Western hemlock/rhododendron/Oregon oxalis           R6 E 257-86

         &ECOCLS_ROW('CHS354  ','PSME  ', 670.,'DF  ', 135.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !  100 = TSHE/RHMA/LIBO2                      GBA: 447   p. 226
         !  Western hemlock/rhododendron/twinflower               R6 E 257-86

         &ECOCLS_ROW('CHS355  ','PSME  ',1100.,'DF  ', 130.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !  101 = TSHE/OPHO-WILL                       GBA: 413   p. 182
         !  Western  hemlock/devil's club (Willamette)            R6 E 257-86

         &ECOCLS_ROW('CHS511  ','PSME  ', 685.,'DF  ', 168.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !  102 = TSHE/OPHO-ATFI                       GBA: 276   p. 50
         !  Western  hemlock/devil's club-ladyfern                R6 E TP-028-91

         &ECOCLS_ROW('CHS513  ','TSHE  ', 980.,'WH  ', 101.,   1,   1,  19),&
         !-----------------------------------------------------------------------
         !  103 = TSHE/OPHO/OXOR                       GBA: 288   p. 69
         !  Western  hemlock/devil's club/Oregon oxalis           R6 E 232A-86

         &ECOCLS_ROW('CHS522  ','TSHE  ', 815.,'WH  ',  93.,   1,   1,  19),&
         !-----------------------------------------------------------------------
         !  104 = TSHE/OPHO/SMST                       GBA: 212   p. 71
         !  Western hemlock/devil's club/starry solomonseal       R6 E 232A-86

         &ECOCLS_ROW('CHS523  ','PSME  ', 585.,'DF  ', 156.,   1,   1,  16),&
         !----------------------------------------------------------------------
         !  105 = TSHE/OPHO/POMU                       GBA: 579   p. 74
         !  Western hemlock/devil's club/swordfern                R6 E 230A-86

         &ECOCLS_ROW('CHS524  ','TSHE  ', 965.,'WH  ',  88.,   1,   1,  19),&

         !-----------------------------------------------------------------------
         !  106 = TSHE/VAAL-OPHO                       GBA: 278   p. 90
         !  Western hemlock/Alaska huckleberry-devil's club       R6 E 232A-86

         &ECOCLS_ROW('CHS611  ','PSME  ', 767.,'DF  ', 165.,   1,   1,  16),&
         !-----------------------------------------------------------------------
         !  107 = TSHE/VAME/XETE                       GBA: 175   p. 93
         !  Western hemlock/big huckleberry/beargrass             R6 E 232A-86

         &ECOCLS_ROW('CHS612  ','PSME  ', 795.,'DF  ',  90.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !  108 = TSHE/VAAL/OXOR                       GBA: 444   p. 78
         !  Western hemlock/Alaska huckleberry/Oregon oxalis      R6 E 230A-86

         &ECOCLS_ROW('CHS613  ','TSHE  ', 985.,'WH  ',  84.,   1,   1,  19),&
         !----------------------------------------------------------------------
         !  109 = TSHE/VAAL-GASH                       GBA: 295   p. 88
         !  Western hemlock/Alaska huckleberry-salal              R6 E 230A-86

         &ECOCLS_ROW('CHS614  ','TSHE  ', 710.,'WH  ',  81.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !  110 = TSHE/VAAL/COCA                       GBA: 375   p. 86
         !  Western hemlock/Alaska huckleberry/dogwood bunchberry R6 E 230A-86

         &ECOCLS_ROW('CHS615  ','TSHE  ', 770.,'WH  ',  87.,   1,   1,  19),&
         !---------------------------------------------------------------------
         !  111 = TSHE/VAAL-POMU                       GBA: 842   p. 64
         !  Western hemlock/Alaska huckleberry-swordfern          R6 E TP-028-91

         &ECOCLS_ROW('CHS625  ','PSME  ',1050.,'DF  ', 154.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !  112 = TSHE/VAAL-BENE                       GBA: 277   p. 62
         !  Western hemlock/Alaska huckleberry-Oregon grape       R6 E TP-028-91

         &ECOCLS_ROW('CHS626  ','PSME  ', 940.,'DF  ', 110.,   1,   1,  16),&
         !--------------------------------------------------------------------
         !  113 = TSME/TIUN-STRO                       GBA: 174   p. 162
         !  M hemlock/foamflower-rosy twistedstalk                R6 E TP-028-91

         &ECOCLS_ROW('CMF250  ','TSME  ', 820.,'MH  ',  36.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  114 = TSME/CABI                            GBA: 134   p. 150
         !  Mountain hemlock/marshmarigold                        R6 E TP-028-91

         &ECOCLS_ROW('CMF251  ','TSME  ', 795.,'MH  ',  14.,   1,   1,  20),&
         !----------------------------------------------------------------------
         !  115 = TSME/VASC                            GBA: 195   p. 73
         !  Mountain hemlock/grouse huckleberry                   R6 E 08-95

         &ECOCLS_ROW('CMS114  ','TSME  ', 925.,'MH  ',  16.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  116 = TSME/VAME-GP                         GBA: 221   p. 68
         !  Mountain hemlock/big huckleberry (Gifford Pinchot)    R6 E 130-83

         &ECOCLS_ROW('CMS210  ','TSME  ', 970.,'MH  ',  25.,   1,   1,  20),&
         !-------------------------------------------------------------------
         !  117 = TSME/VAME/XETE                       GBA: 278   p. 67
         !  Mountain hemlock/big huckleberry/beargrass            R6 E 08-95

         &ECOCLS_ROW('CMS216  ','TSME  ', 880.,'MH  ',  19.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  118 = TSME/VAME/CLUN                       GBA: 303   p. 61
         !  Mountain hemlock/big huckleberry/queen's cup          R6 E 08-95

         &ECOCLS_ROW('CMS218  ','TSME  ', 955.,'MH  ',  20.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  119 = TSME/MEFE                            GBA: 215   p. 39
         !  Mountain hemlock/fool's huckleberry                   R6 E 08-95

         &ECOCLS_ROW('CMS221  ','TSME  ',1005.,'MH  ',  22.,   1,   1,  20),&
         !------------------------------------------------------------------
         !  120 = TSME/RHAL                            GBA: 235   p. 51
         !  Mountain hemlock/Cascades azalea                      R6 E 08-95

         &ECOCLS_ROW('CMS223  ','TSME  ', 955.,'MH  ',  21.,   1,   1,  20),&

         !-------------------------------------------------------------------
         !  121 = TSME/VAAL                            GBA: 185   p. 164
         !  Mountain hemlock/Alaska huckleberry                   R6 E TP-028-91

         &ECOCLS_ROW('CMS241  ','TSME  ',1015.,'MH  ',  34.,   1,   1,  20),&
         !------------------------------------------------------------------
         !  122 = TSME/VAME-VAAL                       GBA: 399   p. 178
         !  Mountain hemlock/big huckleberry-Alaska huckleberry   R6 E TP-028-91

         &ECOCLS_ROW('CMS244  ','TSME  ', 995.,'MH  ',  29.,   1,   1,  20),&
         !-------------------------------------------------------------------
         !  123 = TSME/VAME/XETE-WASH                  GBA: 308   p. 182
         !  Mountain hemlock/big huckleberry/beargrass (MB/SQ)    R6 E TP-028-91

         &ECOCLS_ROW('CMS245  ','TSME  ', 935.,'MH  ',  25.,   1,   1,  20),&
         !-------------------------------------------------------------------
         !  124 = TSME/VAME-MBS                        GBA: 363   p. 172
         !  Mountain hemlock/big huckleberry (Mt Baker/Snoqual)   R6 E TP-028-91

         &ECOCLS_ROW('CMS246  ','TSME  ',1075.,'MH  ',  25.,   1,   1,  20),&
         !-------------------------------------------------------------------
         !  125 = TSME/VAME-STRO                       GBA: 512   p. 176
         !  Mountain hemlock/big huckleberry-rosy twistedstalk    R6 E TP-028-91

         &ECOCLS_ROW('CMS250  ','TSME  ', 780.,'MH  ',  31.,   1,   1,  20),&
         !-------------------------------------------------------------------
         !  126 = TSME/VAME-VASI                       GBA: 238   p. 180
         !  Mountain hemlock/big huckleberry-Sitka valerian       R6 E TP-028-91

         &ECOCLS_ROW('CMS251  ','TSME  ', 770.,'MH  ',  25.,   1,   1,  20),&
         !-------------------------------------------------------------------
         !  127 = TSME/VAAL-STRO                       GBA: 402   p. 170
         !  Mountain hemlock/Alaska huckleberry-rosy twistedstalk R6 E TP-028-91

         &ECOCLS_ROW('CMS252  ','TSME  ', 960.,'MH  ',  35.,   1,   1,  20),&
         !--------------------------------------------------------------------
         !  128 = TSME/VAAL-CLUN                       GBA: 191   p. 166
         !  Mountain hemlock/Alaska huckleberry-queen's cup       R6 E TP-028-91

         &ECOCLS_ROW('CMS253  ','TSME  ',1090.,'MH  ',  29.,   1,   1,  20),&
         !--------------------------------------------------------------------
         !  129 = TSME/VAME-RULA                       GBA: 310   p. 174
         !  Mountain hemlock/big huckleberry-trailing bramble     R6 E TP-028-91

         &ECOCLS_ROW('CMS254  ','TSME  ',1155.,'MH  ',  28.,   1,   1,  20),&
         !----------------------------------------------------------------------
         !  130 = TSME/VAAL-MADI2                      GBA: 208   p. 168
         !  M hemlock/Alaska huckleberry-false lily-of-the-valley R6 E TP-028-91

         &ECOCLS_ROW('CMS255  ','TSME  ', 710.,'MH  ',  29.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  131 = TSME/PHEM-VADE                       GBA: 291   p. 156
         !  M hemlock/red heather-blueleaf huckleberry            R6 E TP-028-91

         &ECOCLS_ROW('CMS350  ','TSME  ', 750.,'MH  ',  20.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  132 = TSME/RHAL-VAAL                       GBA: 300   p. 158
         !  M hemlock/white rhododendron-Alaska huckleberry       R6 E TP-028-91

         &ECOCLS_ROW('CMS351  ','TSME  ', 820.,'MH  ',  23.,   1,   1,  20),&
         !---------------------------------------------------------------------
         !  133 = TSME/RHAL-VAME                       GBA: 210   p. 160
         !  Mountain hemlock/white rhododendron-big huckleberry   R6 E TP-028-91

         &ECOCLS_ROW('CMS352  ','TSME  ', 970.,'MH  ',  23.,   1,   1,  20),&
         !-----------------------------------------------------------------------
         !  134 = TSME/CLPY-RUPE                       GBA: 281   p. 152
         !  Mountain hemlock/copperbush-five leaved bramble       R6 E TP-028-91

         &ECOCLS_ROW('CMS353  ','TSME  ', 675.,'MH  ',  20.,   1,   1,  20),&
         !----------------------------------------------------------------------
         !  135 = TSME/OPHO-VAAL                       GBA: 291   p. 154
         !  Mountain hemlock/devil's club-Alaska huckleberry      R6 E TP-028-91

         &ECOCLS_ROW('CMS450  ','ABAM  ', 855.,'SF  ', 138.,   1,   1,   1),&

         !----------------------------------------------------------------------
         !  136 = TSME/RHMA                            GBA: 249   p. 57
         !  Mountain hemlock/rhododendron                         R6 E TP-08-95

         &ECOCLS_ROW('CMS612  ','ABAM  ',1010.,'SF  ',  78.,   1,   1,   1),&
         !---------------------------------------------------------------------
         !  137 = ABGR/CHUM                            GBA: 475   p. 96
         !  Grand fir/prince's pine                               R6 E 257-86

         &ECOCLS_ROW('CWF211  ','PSME  ', 730.,'DF  ', 132.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !  138 = ABGR/ARUV                            GBA: 213   p. 90
         !  Grand fir/bearberry                                   R6 E 257-86

         &ECOCLS_ROW('CWS521  ','PSME  ', 820.,'DF  ',  86.,   1,   1,  16),&
         !---------------------------------------------------------------------
         !  139 = ABGR/BENE                            GBA: 370   p. 92
         !  Grand fir/dwarf Oregon grape                          R6 E 257-86

         &ECOCLS_ROW('CWS522  ','PSME  ', 860.,'DF  ', 131.,   1,   1,  16)]

contains

  subroutine ECOCLS_FAMILY(APASS,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    !  SETS DEFAULT MAX SDI VALUES, SITE INDICIES, AND SITE SPECIES
    !  BY PLANT ASSOCIATION (ECOCLASS CODE)

    !  CALLED FROM SITSET

    ! DEFINITION OF VARIABLES AND TERMS:
    !  APASS     ECOCLASS ALPHA CODE                           (RECEIVED)
    !  ASPEC     ALPHA SPECIES CODE                            (RETURNED)
    !  SDI       MAXIMUM SDI FOR THIS SPECIES                  (RETURNED)
    !  SITE      SITE INDEX FOR THIS SPECIES                   (RETURNED)
    !  ISIFLG    SITE SPECIES FLAG                             (RETURNED)
    !            0 = NOT THE SITE SPECIES    1 = SITE SPECIES
    !  NUM       NUMBER OF SPECIES SPECIFIED FOR THIS ECOCLASS (RETURNED)
    !  INDEX     ARRAY INDEX OF THE VALUES BEING RETURNED      (RECEIVED &
    !                                                             RETURNED)
    !  ISEQ      FVS SEQUENCE NUMBER FOR THIS SPECIES          (RETURNED)

    !  GBA       GROWTH BASAL AREA USED FOR COMPUTING MAX SDI.
    !            MAX SDI = GBA * 1.5 * 1.84
    !            (Personal comunication with Fred Hall, R6/NR)

    !  PA(i)     ECOCLASS CODE FOR PLANT ASSOCIATION i
    !  SPC(j)    SPECIES j FOR PLANT ASSOCIATION i
    !  SITE(j)   SITE INDEX FOR SPECIES j
    !            (BASED ON THE SITE REFERENCE USED IN THIS VARIANT)
    !  SDIMX(j)  MAXIMUM SDI FOR SPECIES j
    !  NUMBR(j)  NUMBER OF SPECIES SPECIFIED FOR PLANT ASSOCIATION i
    !  FVSSEQ(j) FVS SEQUENCE NUMBER FOR SPECIES j

    ! Variables
    integer :: ISEQ,INDEX,NUM,ISFLAG
    real    :: RSI,RSDI
    character(len=4) :: ASPEC
    character(len=8) :: APASS

    select case (CFG_VARIANTCD)
    case ('BM')
      call ECOCLS_LOOKUP(ECOCLS_BM)
    case ('CA','OC')
      call ECOCLS_LOOKUP(ECOCLS_CA)
    case ('EC')
      call ECOCLS_LOOKUP(ECOCLS_EC)
    case ('NC')
      call ECOCLS_LOOKUP(ECOCLS_NC)
    case ('OP','PN')
      call ECOCLS_LOOKUP(ECOCLS_PN)
    case ('SO')
      call ECOCLS_LOOKUP(ECOCLS_SO)
    case ('WC')
      call ECOCLS_LOOKUP(ECOCLS_WC)
    case default
      call DISPATCH_UNBOUND('ECOCLS')
    end select

  contains

    ! The lookup of every original ECOCLS_XX, with TABLE(K)%PA for PA(K)
    ! and so on. NENTRY is the table length.
    subroutine ECOCLS_LOOKUP(TABLE)
      type(ECOCLS_ROW), intent(in) :: TABLE(:)
      integer :: NENTRY,K

      NENTRY = size(TABLE)

      !  IF INDEX IS POSITIVE, THERE ARE MULTIPLE SPECIES FOR THE PLANT
      !  ASSOCIATION, SO JUST RETURN THOSE VALUES.

      if (INDEX .gt.0) then
         ASPEC = TABLE(INDEX)%SPC
         RSDI = TABLE(INDEX)%SDIMX
         RSI = TABLE(INDEX)%SITE
         ISFLAG = TABLE(INDEX)%IFLAG
         ISEQ = TABLE(INDEX)%FVSSEQ

         !  FIRST OCCURANCE FOR THIS PLANT ASSOCIATION. GO THROUGH LIST, LOCATE
         !  THE PLANT ASSOCIATION, AND RETURN THE APPROPRIATE VALUES.

      else
         do K = 1,NENTRY
            if (APASS .eq. TABLE(K)%PA) then
               ASPEC = TABLE(K)%SPC
               RSDI = TABLE(K)%SDIMX
               RSI = TABLE(K)%SITE
               ISFLAG = TABLE(K)%IFLAG
               ISEQ = TABLE(K)%FVSSEQ
               NUM = TABLE(K)%NUMBR
               INDEX = K
               go to 20
            end if
            10 continue
         end do

         !  PLANT ASSOCIATION WAS NOT FOUND.

         ASPEC = '    '
         RSDI = 0.
         RSI = 0.
         ISFLAG = 0
         ISEQ = 0
         NUM = 0
         INDEX = 0
      end if

      !  RETURN TO CALLING PROGRAM.

      20 continue
      return
    end subroutine ECOCLS_LOOKUP

  end subroutine ECOCLS_FAMILY

end module ECOCLS_FAMILY_MOD
