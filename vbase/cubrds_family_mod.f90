!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! One CUBRDS for the 23 variants that had one (MRG02); BC has none. Before
! the merge, twenty initializers (CUBRDS_AK ... CUBRDS_WS) assigned the same
! eight volume-equation tables, each from its own coefficients. Each
! table is now a named constant below, transcribed from the original
! assignment with its comments; where an original assigned an array in
! column sections (SO, UT, WS), the sections are joined in column order.
! CUBRDS_FAMILY copies the tables of the variant chosen for the run
! (CFG_VARIANTCD) into VOLSTD_MOD, in the original order. Each BLKINIT
! that called a CUBRDS_XX calls CUBRDS_FAMILY at the same point;
! tests/parity/check_merged_families.py checks the tables and compares the
! state with the original initializers.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365. Port an upstream change to
! one of these files into its tables; a port is a model change
! (MODERNIZATION_PLAN.md, MRG01).
!   CUBRDS_*_AK  ak/cubrds.f          AK
!   CUBRDS_*_BM  bm/cubrds.f          BM
!   CUBRDS_*_CA  ca/cubrds.f          CA, OC
!   CUBRDS_*_CI  ci/cubrds.f          CI
!   CUBRDS_*_CR  cr/cubrds.f          CR
!   CUBRDS_*_CS  cs/cubrds.f          CS
!   CUBRDS_*_EC  ec/cubrds.f          EC
!   CUBRDS_*_EM  em/cubrds.f          EM
!   CUBRDS_*_IE  ie/cubrds.f          IE
!   CUBRDS_*_KT  kt/cubrds.f          KT
!   CUBRDS_*_LS  ls/cubrds.f          LS
!   CUBRDS_*_NC  nc/cubrds.f          NC
!   CUBRDS_*_NE  ne/cubrds.f          NE
!   CUBRDS_*_ON  canada/on/cubrds.f   ON
!   CUBRDS_*_SN  sn/cubrds.f          SN
!   CUBRDS_*_SO  so/cubrds.f          SO
!   CUBRDS_*_TT  tt/cubrds.f          TT
!   CUBRDS_*_UT  ut/cubrds.f          UT
!   CUBRDS_*_WC  wc/cubrds.f          OP, PN, WC
!   CUBRDS_*_WS  ws/cubrds.f          WS
module CUBRDS_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_AK, MAXSP_BM, MAXSP_CA, MAXSP_CI, MAXSP_CR, MAXSP_CS, MAXSP_EC, MAXSP_EM, &
       &MAXSP_IE, MAXSP_KT, MAXSP_LS, MAXSP_NC, MAXSP_NE, MAXSP_ON, MAXSP_SN, MAXSP_SO, &
       &MAXSP_TT, MAXSP_UT, MAXSP_WC, MAXSP_WS
  implicit none
  private
  public :: CUBRDS_FAMILY

  !-----------------------------------------------------------------------
  ! AK: formerly CUBRDS_AK (ak/cubrds_ak_mod.f90; upstream ak/cubrds.f)
  !-----------------------------------------------------------------------

  !  DATA STATEMENTS:

  ! WS  WRC  PSF   MH   WH  AYC   LP   SS   SAF  RA   CW  OH  OS
  !  SPECIES ORDER:
  !  1   2   3   4   5   6   7   8   9   10  11  12
  !  SF  AF  YC  TA  WS  LS  BE  SS  LP  RC  WH  MH

  !  13  14  15  16  17  18  19  20  21  22  23
  !  OS  AD  RA  PB  AB  BA  AS  CW  WI  SU  OH

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_AK(7,MAXSP_AK) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_AK])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_AK(7,MAXSP_AK) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_AK])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_AK(MAXSP_AK) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
         & 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_AK(MAXSP_AK) = [real :: &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_AK(7,MAXSP_AK) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_AK])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_AK(7,MAXSP_AK) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_AK])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_AK(MAXSP_AK) = [integer :: &
         & 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
         & 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_AK(MAXSP_AK) = [real :: &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]

  !-----------------------------------------------------------------------
  ! BM: formerly CUBRDS_BM (bm/cubrds_bm_mod.f90; upstream bm/cubrds.f)
  !-----------------------------------------------------------------------

  !  DATA STATEMENTS:

  !  SPECIES ORDER:
  !   1=WP,  2=WL,  3=DF,  4=GF,  5=MH,  6=WJ,  7=LP,  8=ES,
  !   9=AF, 10=PP, 11=WB, 12=LM, 13=PY, 14=YC, 15=AS, 16=CW,
  !  17=OS, 18=OH

  !  SPECIES EXPANSION:
  !  WJ USES SO JU (ORIGINALLY FROM UT VARIANT; REALLY PP FROM CR VARIANT)
  !  WB USES SO WB (ORIGINALLY FROM TT VARIANT)
  !  LM USES UT LM
  !  PY USES SO PY (ORIGINALLY FROM WC VARIANT)
  !  YC USES WC YC
  !  AS USES SO AS (ORIGINALLY FROM UT VARIANT)
  !  CW USES SO CW (ORIGINALLY FROM WC VARIANT)
  !  OS USES BM PP BARK COEFFICIENT
  !  OH USES SO OH (ORIGINALLY FROM WC VARIANT)

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_BM(7,MAXSP_BM) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_BM])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_BM(7,MAXSP_BM) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], [7,MAXSP_BM])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_BM(MAXSP_BM) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 1, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_BM(MAXSP_BM) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,  6000.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,  6000.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_BM(7,MAXSP_BM) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], [7,MAXSP_BM])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_BM(7,MAXSP_BM) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], [7,MAXSP_BM])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_BM(MAXSP_BM) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &1, 1, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_BM(MAXSP_BM) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,  21100.,  21100.,&
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5]

  !-----------------------------------------------------------------------
  ! CA, OC: formerly CUBRDS_CA (ca/cubrds_ca_mod.f90; upstream ca/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_CA(7,MAXSP_CA) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_CA(7,MAXSP_CA) = 0.0001

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_CA(MAXSP_CA) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_CA(MAXSP_CA) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_CA(7,MAXSP_CA) = 1.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_CA(7,MAXSP_CA) = 1.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_CA(MAXSP_CA) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_CA(MAXSP_CA) = 20.5

  !-----------------------------------------------------------------------
  ! CI: formerly CUBRDS_CI (ci/cubrds_ci_mod.f90; upstream ci/cubrds.f)
  !-----------------------------------------------------------------------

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

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_CI(7,MAXSP_CI) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_CI])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_CI(7,MAXSP_CI) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], [7,MAXSP_CI])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_CI(MAXSP_CI) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_CI(MAXSP_CI) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,  6000.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_CI(7,MAXSP_CI) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], [7,MAXSP_CI])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_CI(7,MAXSP_CI) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], [7,MAXSP_CI])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_CI(MAXSP_CI) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 1, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_CI(MAXSP_CI) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5, 42800.0,    20.5,&
         &20.5,     20.5,    20.5,    20.5]

  !-----------------------------------------------------------------------
  ! CR: formerly CUBRDS_CR (cr/cubrds_cr_mod.f90; upstream cr/cubrds.f)
  !-----------------------------------------------------------------------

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

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_CR(7,MAXSP_CR) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_CR(7,MAXSP_CR) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_CR(MAXSP_CR) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_CR(MAXSP_CR) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_CR(7,MAXSP_CR) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_CR(7,MAXSP_CR) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_CR(MAXSP_CR) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_CR(MAXSP_CR) = 0.0

  !-----------------------------------------------------------------------
  ! CS: formerly CUBRDS_CS (cs/cubrds_cs_mod.f90; upstream cs/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_CS(7,MAXSP_CS) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_CS(7,MAXSP_CS) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_CS(MAXSP_CS) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_CS(MAXSP_CS) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_CS(7,MAXSP_CS) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_CS(7,MAXSP_CS) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_CS(MAXSP_CS) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_CS(MAXSP_CS) = 0.0

  !-----------------------------------------------------------------------
  ! EC: formerly CUBRDS_EC (ec/cubrds_ec_mod.f90; upstream ec/cubrds.f)
  !-----------------------------------------------------------------------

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

  !  SURROGATE EQUATION ASSIGNMENT:

  !  FROM THE EC VARIANT:
  !      USE 6(GF) FOR 16(WF)
  !      USE OLD 11(OT) FOR NEW 12(MH) AND 31(OS)

  !  FROM THE WC VARIANT:
  !      USE 19(WH) FOR 11(WH)
  !      USE 33(PY) FOR 13(PY)
  !      USE 31(WB) FOR 14(WB)
  !      USE  7(NF) FOR 15(NF)
  !      USE 30(LL) FOR 17(LL)
  !      USE  8(YC) FOR 18(YC)
  !      USE 29(WJ) FOR 19(WJ)
  !      USE 21(BM) FOR 20(BM) AND 21(VN)
  !      USE 22(RA) FOR 22(RA)
  !      USE 24(PB) FOR 23(PB)
  !      USE 25(GC) FOR 24(GC)
  !      USE 34(DG) FOR 25(DG)
  !      USE 26(AS) FOR 26(AS) AND 32(OH)
  !      USE 27(CW) FOR 27(CW)
  !      USE 28(WO) FOR 28(WO)
  !      USE 36(CH) FOR 29(PL)
  !      USE 37(WI) FOR 30(WI)

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_EC(7,MAXSP_EC) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &spread(0.0,1,35),&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &spread(0.0,1,98),&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7)], [7,MAXSP_EC])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_EC(7,MAXSP_EC) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7),&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &spread(0.0,1,21),&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &spread(0.0,1,98),&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7)], [7,MAXSP_EC])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_EC(MAXSP_EC) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_EC(MAXSP_EC) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,  6000.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_EC(7,MAXSP_EC) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7),&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &spread(0.0,1,21),&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &spread(0.0,1,98),&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7)], [7,MAXSP_EC])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_EC(7,MAXSP_EC) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7),&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &spread(0.0,1,21),&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &spread(0.0,1,98),&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &spread(0.0,1,7)], [7,MAXSP_EC])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_EC(MAXSP_EC) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_EC(MAXSP_EC) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &0.0,     20.5,     0.0,     0.0,     0.0,&
         &20.5,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &20.5,      0.0]

  !-----------------------------------------------------------------------
  ! EM: formerly CUBRDS_EM (em/cubrds_em_mod.f90; upstream em/cubrds.f)
  !-----------------------------------------------------------------------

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

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_EM(7,MAXSP_EM) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_EM])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_EM(7,MAXSP_EM) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], [7,MAXSP_EM])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_EM(MAXSP_EM) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_EM(MAXSP_EM) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,  6000.0,      0.,      0.,      0.,     0.,&
         &0.,       0.,      0.,     0.0,      0.]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_EM(7,MAXSP_EM) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], [7,MAXSP_EM])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_EM(7,MAXSP_EM) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], [7,MAXSP_EM])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_EM(MAXSP_EM) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_EM(MAXSP_EM) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,   20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,   20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5]

  !-----------------------------------------------------------------------
  ! IE: formerly CUBRDS_IE (ie/cubrds_ie_mod.f90; upstream ie/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_IE(7,MAXSP_IE) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_IE])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_IE(7,MAXSP_IE) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], [7,MAXSP_IE])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_IE(MAXSP_IE) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, spread(0,1,12)]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_IE(MAXSP_IE) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,  6000.0,     0.0,  spread(0.0,1,12)]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_IE(7,MAXSP_IE) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], [7,MAXSP_IE])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_IE(7,MAXSP_IE) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], [7,MAXSP_IE])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_IE(MAXSP_IE) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, spread(0,1,12)]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_IE(MAXSP_IE) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,   20.5,&
         &20.5,     20.5,    20.5,    20.5, spread(20.5,1,12)]

  !-----------------------------------------------------------------------
  ! KT: formerly CUBRDS_KT (kt/cubrds_kt_mod.f90; upstream kt/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_KT(7,MAXSP_KT) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_KT])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_KT(7,MAXSP_KT) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.001592,   1.661,  1.256,&
         &0.0,      0.0,     0.0,     0.0,0.000964,   1.756,  1.283,&
         &0.0,      0.0,     0.0,     0.0,0.001655,   1.703,  1.217,&
         &0.0,      0.0,     0.0,     0.0,0.001255,   1.662,  1.328,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002057,   1.862,  1.120,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.001720,   1.876,  1.089,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], [7,MAXSP_KT])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_KT(MAXSP_KT) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_KT(MAXSP_KT) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,  6000.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_KT(7,MAXSP_KT) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], [7,MAXSP_KT])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_KT(7,MAXSP_KT) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], [7,MAXSP_KT])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_KT(MAXSP_KT) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_KT(MAXSP_KT) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,   20.5,&
         &20.5,     20.5,    20.5,    20.5]

  !-----------------------------------------------------------------------
  ! LS: formerly CUBRDS_LS (ls/cubrds_ls_mod.f90; upstream ls/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_LS(7,MAXSP_LS) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_LS(7,MAXSP_LS) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_LS(MAXSP_LS) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_LS(MAXSP_LS) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_LS(7,MAXSP_LS) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_LS(7,MAXSP_LS) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_LS(MAXSP_LS) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_LS(MAXSP_LS) = 0.0

  !-----------------------------------------------------------------------
  ! NC: formerly CUBRDS_NC (nc/cubrds_nc_mod.f90; upstream nc/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_NC(7,MAXSP_NC) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_NC])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_NC(7,MAXSP_NC) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0], [7,MAXSP_NC])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_NC(MAXSP_NC) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_NC(MAXSP_NC) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,  6000.0,     0.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_NC(7,MAXSP_NC) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0], [7,MAXSP_NC])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_NC(7,MAXSP_NC) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0], [7,MAXSP_NC])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_NC(MAXSP_NC) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_NC(MAXSP_NC) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,   20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5]

  !-----------------------------------------------------------------------
  ! NE: formerly CUBRDS_NE (ne/cubrds_ne_mod.f90; upstream ne/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_NE(7,MAXSP_NE) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_NE(7,MAXSP_NE) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_NE(MAXSP_NE) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_NE(MAXSP_NE) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_NE(7,MAXSP_NE) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_NE(7,MAXSP_NE) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_NE(MAXSP_NE) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_NE(MAXSP_NE) = 0.0

  !-----------------------------------------------------------------------
  ! ON: formerly CUBRDS_ON (canada/on/cubrds_on_mod.f90; upstream canada/on/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_ON(7,MAXSP_ON) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_ON(7,MAXSP_ON) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_ON(MAXSP_ON) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_ON(MAXSP_ON) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_ON(7,MAXSP_ON) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_ON(7,MAXSP_ON) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_ON(MAXSP_ON) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_ON(MAXSP_ON) = 0.0

  !-----------------------------------------------------------------------
  ! SN: formerly CUBRDS_SN (sn/cubrds_sn_mod.f90; upstream sn/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQS_SN(7,MAXSP_SN) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

  real, parameter :: CUBRDS_CFVEQL_SN(7,MAXSP_SN) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_ICTRAN_SN(MAXSP_SN) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_CTRAN_SN(MAXSP_SN) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQS_SN(7,MAXSP_SN) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

  real, parameter :: CUBRDS_BFVEQL_SN(7,MAXSP_SN) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
  !  1 PER SPECIES.

  integer, parameter :: CUBRDS_IBTRAN_SN(MAXSP_SN) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
  !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

  real, parameter :: CUBRDS_BTRAN_SN(MAXSP_SN) = 0.0

  !-----------------------------------------------------------------------
  ! SO: formerly CUBRDS_SO (so/cubrds_so_mod.f90; upstream so/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_SO(7,MAXSP_SO) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_SO])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_SO(7,MAXSP_SO) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0], [7,MAXSP_SO])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_SO(MAXSP_SO) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_SO(MAXSP_SO) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,     0.0,      0.0,     0.0,  6000.0,&
         &0.0,     0.0,      0.0,     0.0,     0.0,&
         &0.0,     0.0,      0.0,     0.0,     0.0,&
         &0.0,     0.0,      0.0,     0.0,     0.0,&
         &0.0,     0.0,      0.0,     0.0,     0.0,&
         &0.0,     0.0,      0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_SO(7,MAXSP_SO) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0], [7,MAXSP_SO])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_SO(7,MAXSP_SO) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0], [7,MAXSP_SO])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_SO(MAXSP_SO) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 1, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_SO(MAXSP_SO) = [real :: &
         &20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5,&
         &20.5, 20.5, 20.5, 20.5, 20.5,21100.0, 20.5, 20.5, 20.5, 20.5,&
         &20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5, 20.5,&
         &20.5, 20.5, 20.5]

  !-----------------------------------------------------------------------
  ! TT: formerly CUBRDS_TT (tt/cubrds_tt_mod.f90; upstream tt/cubrds.f)
  !-----------------------------------------------------------------------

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

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_TT(7,MAXSP_TT) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-0.343,      0.0,     0.0, 0.00224,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_TT])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_TT(7,MAXSP_TT) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &1.071,      0.0,     0.0, 0.00217,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_TT])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_TT(MAXSP_TT) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_TT(MAXSP_TT) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &20.0,      0.0,     0.0,     0.0,  6000.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_TT(7,MAXSP_TT) = reshape([real :: &
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-18.544,      0.0,     0.0, 0.01197,     0.0,     0.0,    0.0,&
         &-6.600,      0.0,     0.0, 0.01161,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_TT])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_TT(7,MAXSP_TT) = reshape([real :: &
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &-21.309,      0.0,     0.0, 0.01216,     0.0,     0.0,    0.0,&
         &-6.600,      0.0,     0.0, 0.01161,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_TT])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_TT(MAXSP_TT) = [integer :: &
         &1, 1, 0, 1, 0, 1, 0, 0, 1, 0,&
         &1, 1, 0, 0, 0, 0, 1, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_TT(MAXSP_TT) = [real :: &
         &21100.0,  21100.0,     21.0, 42800.0,    21.0,&
         &14600.0,      0.0,     21.0, 42800.0,    20.5,&
         &42800.0,  42800.0,     20.5,    20.5,     0.0,&
         &20.5,  42800.0,      0.0]

  !-----------------------------------------------------------------------
  ! UT: formerly CUBRDS_UT (ut/cubrds_ut_mod.f90; upstream ut/cubrds.f)
  !-----------------------------------------------------------------------

  ! SPECIES ORDER FOR UTAH VARIANT:

  !  1=WB,  2=LM,  3=DF,  4=WF,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
  ! 11=PI, 12=WJ, 13=GO, 14=PM, 15=RM, 16=UJ, 17=GB, 18=NC, 19=FC, 20=MC,
  ! 21=BI, 22=BE, 23=OS, 24=OH

  ! VARIANT EXPANSION:
  ! GO AND OH USE OA (OAK SP.) EQUATIONS FROM UT
  ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
  ! RM AND UJ USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
  ! GB USES BC (BRISTLECONE PINE) EQUATIONS FROM CR
  ! NC, FC, AND BE USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
  ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
  ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
  ! OS USES OT (OTHER SP.) EQUATIONS FROM UT

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_UT(7,MAXSP_UT) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-0.343,      0.0,     0.0, 0.00224,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&

         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&

         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_UT])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_UT(7,MAXSP_UT) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &1.071,      0.0,     0.0, 0.00217,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&

         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&

         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488], [7,MAXSP_UT])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_UT(MAXSP_UT) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 1,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_UT(MAXSP_UT) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &20.0,      0.0,     0.0,     0.0,  6000.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_UT(7,MAXSP_UT) = reshape([real :: &
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-18.544,      0.0,     0.0, 0.01197,     0.0,     0.0,    0.0,&
         &-6.600,      0.0,     0.0, 0.01161,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&

         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&

         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0], [7,MAXSP_UT])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_UT(7,MAXSP_UT) = reshape([real :: &
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &-21.309,      0.0,     0.0, 0.01216,     0.0,     0.0,    0.0,&
         &-6.600,      0.0,     0.0, 0.01161,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&

         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&

         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0], [7,MAXSP_UT])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_UT(MAXSP_UT) = [integer :: &
         &1, 1, 0, 1, 0, 1, 0, 0, 1, 1,&
         &1, 1, 1, 1, 1, 1, 0, 0, 0, 0,&
         &0, 0, 1, 1]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_UT(MAXSP_UT) = [real :: &
         &21100.0,  21100.0,    21.0, 59600.0,    21.0,&
         &14600.0,      0.0,    21.0, 42800.0, 63100.0,&
         &42800.0,  42800.0, 42800.0, 42800.0, 42800.0,&
         &42800.0,      0.0,     0.0,     0.0,    20.5,&
         &20.5,      0.0, 42800.0, 42800.0]

  !-----------------------------------------------------------------------
  ! OP, PN, WC: formerly CUBRDS_WC (wc/cubrds_wc_mod.f90; upstream wc/cubrds.f)
  !-----------------------------------------------------------------------

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_WC(7,MAXSP_WC) = 0.0

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_WC(7,MAXSP_WC) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_WC(MAXSP_WC) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_WC(MAXSP_WC) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_WC(7,MAXSP_WC) = 0.0

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_WC(7,MAXSP_WC) = 0.0

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_WC(MAXSP_WC) = 0

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_WC(MAXSP_WC) = 0.0

  !-----------------------------------------------------------------------
  ! WS: formerly CUBRDS_WS (ws/cubrds_ws_mod.f90; upstream ws/cubrds.f)
  !-----------------------------------------------------------------------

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

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQS_WS(7,MAXSP_WS) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], [7,MAXSP_WS])

  !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_CFVEQL_WS(7,MAXSP_WS) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002321,  2.1126, 0.8635,&
         &0.0,      0.0,     0.0,     0.0,0.001387,  1.8332, 1.1602,&
         &0.0,      0.0,     0.0,     0.0,0.001662,  1.9203, 1.0802,&
         &0.0,      0.0,     0.0,     0.0,0.001271,  1.5442, 1.2981,&
         &0.0,      0.0,     0.0,     0.0,0.002980,  1.9023, 0.9114,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0,      0.0,     0.0,     0.0,0.001514,  1.9271, 1.0884,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.002321,  2.1126, 0.8635,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.001662,  1.9203, 1.0802,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.001387,  1.8332, 1.1602,&
         &0.0,      0.0,     0.0,     0.0,0.001271,  1.5442, 1.2981,&
         &0.0,      0.0,     0.0,     0.0,0.002321,  2.1126, 0.8635,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503], [7,MAXSP_WS])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_ICTRAN_WS(MAXSP_WS) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_CTRAN_WS(MAXSP_WS) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0]

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQS_WS(7,MAXSP_WS) = reshape([real :: &
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0], [7,MAXSP_WS])

  !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
  !  THE TRANSITION SIZE

  real, parameter :: CUBRDS_BFVEQL_WS(7,MAXSP_WS) = reshape([real :: &
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0], [7,MAXSP_WS])

  !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

  integer, parameter :: CUBRDS_IBTRAN_WS(MAXSP_WS) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0]

  !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
  !  FOR LARGER SIZE TREES.

  real, parameter :: CUBRDS_BTRAN_WS(MAXSP_WS) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &0.0,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5]

contains

  subroutine CUBRDS_FAMILY
    !  FORMERLY BLOCK DATA CUBRDS (SP07): ITS DATA STATEMENTS ARE NOW
    !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
    use VOLSTD_MOD, only: IBTRAN, ICTRAN, BFVEQL, BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    !  DEFAULT PARAMETERS FOR THE CUBIC AND BOARD FOOT VOLUME EQUATIONS.

    select case (CFG_VARIANTCD)
    case ('AK')
      call COPY_TABLES(CUBRDS_CFVEQS_AK, CUBRDS_CFVEQL_AK, CUBRDS_ICTRAN_AK, CUBRDS_CTRAN_AK, &
           &CUBRDS_BFVEQS_AK, CUBRDS_BFVEQL_AK, CUBRDS_IBTRAN_AK, CUBRDS_BTRAN_AK)
    case ('BM')
      call COPY_TABLES(CUBRDS_CFVEQS_BM, CUBRDS_CFVEQL_BM, CUBRDS_ICTRAN_BM, CUBRDS_CTRAN_BM, &
           &CUBRDS_BFVEQS_BM, CUBRDS_BFVEQL_BM, CUBRDS_IBTRAN_BM, CUBRDS_BTRAN_BM)
    case ('CA','OC')
      call COPY_TABLES(CUBRDS_CFVEQS_CA, CUBRDS_CFVEQL_CA, CUBRDS_ICTRAN_CA, CUBRDS_CTRAN_CA, &
           &CUBRDS_BFVEQS_CA, CUBRDS_BFVEQL_CA, CUBRDS_IBTRAN_CA, CUBRDS_BTRAN_CA)
    case ('CI')
      call COPY_TABLES(CUBRDS_CFVEQS_CI, CUBRDS_CFVEQL_CI, CUBRDS_ICTRAN_CI, CUBRDS_CTRAN_CI, &
           &CUBRDS_BFVEQS_CI, CUBRDS_BFVEQL_CI, CUBRDS_IBTRAN_CI, CUBRDS_BTRAN_CI)
    case ('CR')
      call COPY_TABLES(CUBRDS_CFVEQS_CR, CUBRDS_CFVEQL_CR, CUBRDS_ICTRAN_CR, CUBRDS_CTRAN_CR, &
           &CUBRDS_BFVEQS_CR, CUBRDS_BFVEQL_CR, CUBRDS_IBTRAN_CR, CUBRDS_BTRAN_CR)
    case ('CS')
      call COPY_TABLES(CUBRDS_CFVEQS_CS, CUBRDS_CFVEQL_CS, CUBRDS_ICTRAN_CS, CUBRDS_CTRAN_CS, &
           &CUBRDS_BFVEQS_CS, CUBRDS_BFVEQL_CS, CUBRDS_IBTRAN_CS, CUBRDS_BTRAN_CS)
    case ('EC')
      call COPY_TABLES(CUBRDS_CFVEQS_EC, CUBRDS_CFVEQL_EC, CUBRDS_ICTRAN_EC, CUBRDS_CTRAN_EC, &
           &CUBRDS_BFVEQS_EC, CUBRDS_BFVEQL_EC, CUBRDS_IBTRAN_EC, CUBRDS_BTRAN_EC)
    case ('EM')
      call COPY_TABLES(CUBRDS_CFVEQS_EM, CUBRDS_CFVEQL_EM, CUBRDS_ICTRAN_EM, CUBRDS_CTRAN_EM, &
           &CUBRDS_BFVEQS_EM, CUBRDS_BFVEQL_EM, CUBRDS_IBTRAN_EM, CUBRDS_BTRAN_EM)
    case ('IE')
      call COPY_TABLES(CUBRDS_CFVEQS_IE, CUBRDS_CFVEQL_IE, CUBRDS_ICTRAN_IE, CUBRDS_CTRAN_IE, &
           &CUBRDS_BFVEQS_IE, CUBRDS_BFVEQL_IE, CUBRDS_IBTRAN_IE, CUBRDS_BTRAN_IE)
    case ('KT')
      call COPY_TABLES(CUBRDS_CFVEQS_KT, CUBRDS_CFVEQL_KT, CUBRDS_ICTRAN_KT, CUBRDS_CTRAN_KT, &
           &CUBRDS_BFVEQS_KT, CUBRDS_BFVEQL_KT, CUBRDS_IBTRAN_KT, CUBRDS_BTRAN_KT)
    case ('LS')
      call COPY_TABLES(CUBRDS_CFVEQS_LS, CUBRDS_CFVEQL_LS, CUBRDS_ICTRAN_LS, CUBRDS_CTRAN_LS, &
           &CUBRDS_BFVEQS_LS, CUBRDS_BFVEQL_LS, CUBRDS_IBTRAN_LS, CUBRDS_BTRAN_LS)
    case ('NC')
      call COPY_TABLES(CUBRDS_CFVEQS_NC, CUBRDS_CFVEQL_NC, CUBRDS_ICTRAN_NC, CUBRDS_CTRAN_NC, &
           &CUBRDS_BFVEQS_NC, CUBRDS_BFVEQL_NC, CUBRDS_IBTRAN_NC, CUBRDS_BTRAN_NC)
    case ('NE')
      call COPY_TABLES(CUBRDS_CFVEQS_NE, CUBRDS_CFVEQL_NE, CUBRDS_ICTRAN_NE, CUBRDS_CTRAN_NE, &
           &CUBRDS_BFVEQS_NE, CUBRDS_BFVEQL_NE, CUBRDS_IBTRAN_NE, CUBRDS_BTRAN_NE)
    case ('ON')
      call COPY_TABLES(CUBRDS_CFVEQS_ON, CUBRDS_CFVEQL_ON, CUBRDS_ICTRAN_ON, CUBRDS_CTRAN_ON, &
           &CUBRDS_BFVEQS_ON, CUBRDS_BFVEQL_ON, CUBRDS_IBTRAN_ON, CUBRDS_BTRAN_ON)
    case ('SN')
      call COPY_TABLES(CUBRDS_CFVEQS_SN, CUBRDS_CFVEQL_SN, CUBRDS_ICTRAN_SN, CUBRDS_CTRAN_SN, &
           &CUBRDS_BFVEQS_SN, CUBRDS_BFVEQL_SN, CUBRDS_IBTRAN_SN, CUBRDS_BTRAN_SN)
    case ('SO')
      call COPY_TABLES(CUBRDS_CFVEQS_SO, CUBRDS_CFVEQL_SO, CUBRDS_ICTRAN_SO, CUBRDS_CTRAN_SO, &
           &CUBRDS_BFVEQS_SO, CUBRDS_BFVEQL_SO, CUBRDS_IBTRAN_SO, CUBRDS_BTRAN_SO)
    case ('TT')
      call COPY_TABLES(CUBRDS_CFVEQS_TT, CUBRDS_CFVEQL_TT, CUBRDS_ICTRAN_TT, CUBRDS_CTRAN_TT, &
           &CUBRDS_BFVEQS_TT, CUBRDS_BFVEQL_TT, CUBRDS_IBTRAN_TT, CUBRDS_BTRAN_TT)
    case ('UT')
      call COPY_TABLES(CUBRDS_CFVEQS_UT, CUBRDS_CFVEQL_UT, CUBRDS_ICTRAN_UT, CUBRDS_CTRAN_UT, &
           &CUBRDS_BFVEQS_UT, CUBRDS_BFVEQL_UT, CUBRDS_IBTRAN_UT, CUBRDS_BTRAN_UT)
    case ('OP','PN','WC')
      call COPY_TABLES(CUBRDS_CFVEQS_WC, CUBRDS_CFVEQL_WC, CUBRDS_ICTRAN_WC, CUBRDS_CTRAN_WC, &
           &CUBRDS_BFVEQS_WC, CUBRDS_BFVEQL_WC, CUBRDS_IBTRAN_WC, CUBRDS_BTRAN_WC)
    case ('WS')
      call COPY_TABLES(CUBRDS_CFVEQS_WS, CUBRDS_CFVEQL_WS, CUBRDS_ICTRAN_WS, CUBRDS_CTRAN_WS, &
           &CUBRDS_BFVEQS_WS, CUBRDS_BFVEQL_WS, CUBRDS_IBTRAN_WS, CUBRDS_BTRAN_WS)
    case default
      call DISPATCH_UNBOUND('CUBRDS')
    end select

  contains

    ! The assignments of every original CUBRDS_XX, in their order, for
    ! species 1 to the variant's native count (the table length).
    subroutine COPY_TABLES(CFS,CFL,ICT,CT,BFS,BFL,IBT,BT)
      real, intent(in)    :: CFS(:,:),CFL(:,:),CT(:),BFS(:,:),BFL(:,:),BT(:)
      integer, intent(in) :: ICT(:),IBT(:)
      integer :: N

      N = size(ICT)
      CFVEQS(:,1:N) = CFS
      CFVEQL(:,1:N) = CFL
      ICTRAN(1:N) = ICT
      CTRAN(1:N) = CT
      BFVEQS(:,1:N) = BFS
      BFVEQL(:,1:N) = BFL
      IBTRAN(1:N) = IBT
      BTRAN(1:N) = BT
    end subroutine COPY_TABLES

  end subroutine CUBRDS_FAMILY

end module CUBRDS_FAMILY_MOD
