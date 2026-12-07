!=========================================!
!   Find the cover type and load fuels    !
!=========================================!
! FMCBA finds the cover type and percent cover of the stand and sets the
! live fuels each year. In the first year it also loads the dead fuels,
! which the photo series, FUELINIT and FUELSOFT keywords can replace, and
! divides them among the decay classes. It is called by FMMAIN and FMBURN,
! and by SVSTART (ISWTCH = 1) to draw the initial fuels. The variants share
! the tree pass, the keywords and the decay classes. The initial loadings
! use one of these forms:
!
!   FUELS_BY_FOREST_TYPE  CS, LS and ON: FIA forest type, and the stand
!                         size class in LS and ON
!   FUELS_BY_COVER_TYPE   BM, CI, CR, EC, TT and UT: cover species,
!                         interpolated between initiating (10% cover) and
!                         established (60% cover) stands. The habitat type
!                         gives the cover species of a bare stand, and
!                         adjusts the decay rates in BM, CI and EC.
!
! SNGCOE sets snag parameters when the fire model is off. Only SO uses it,
! and here it does nothing.
! CIPVG, CIS9B and ECMOIST return the CI and EC habitat classes to FMCFMD.
!
! The other variants keep their own implementations. NE's can read past
! its fuel table (bug 111).
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   FMCBA_BM  fire/bm/fmcba.f  BM
!   FMCBA_CI  fire/ci/fmcba.f  CI
!   FMCBA_CR  fire/cr/fmcba.f  CR
!   FMCBA_CS  fire/cs/fmcba.f  CS
!   FMCBA_EC  fire/ec/fmcba.f  EC
!   FMCBA_LS  fire/ls/fmcba.f  LS, ON
!   FMCBA_TT  fire/tt/fmcba.f  TT
!   FMCBA_UT  fire/ut/fmcba.f  UT
module FMCBA_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_BM, MAXSP_CI, MAXSP_CR, MAXSP_EC, MAXSP_TT, MAXSP_UT
  implicit none
  private
  public :: FMCBA_FAMILY, SNGCOE_FAMILY
  public :: CIPVG, CIS9B, ECMOIST

  include 'PRGPRM.f90'
  include 'FMPARM.f90'

  ! Live and dead fuel loadings by forest type (tons/acre).

  ! CS
  real, save :: FULIV_CS(2,4), FUINI_CS(MXFLCL,7)

  !  CURRENTLY THE HERB AND SHRUB VALUES ARE ONLY ESTIMATED FROM FOREST
  !  TYPE, DUE TO A LACK OF DATA.  ONLY THREE FOREST TYPES ARE CONSIDERED:
  !  PINE, HARDWOOD, AND REDCEDAR. (Taken from SN-FFE)

  !                  herbs, shrubs
  data FULIV_CS /0.1, 0.25,& ! pines
       &0.01, 0.03,& ! hardwoods
       &1.0,  5.0,& ! redcedar
       &0.02, 0.13/ ! oak savannah

  !  CURRENTLY, THE INITIAL DEAD SURFACE FUEL LOADINGS ARE ESTIMATED
  !  FROM FIA FOREST TYPE.

  !                <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf
  data FUINI_CS /0.18,0.93,1.77,0.27,0.75,8.38,0.0,0.0,0.0,4.10,3.82,& !pines 100s
       &0.19,0.86,1.58,0.11,0.31,0.67,0.0,0.0,0.0,4.89,4.40,& !redcedar 181/402
       &0.18,0.75,2.42,0.59,0.67,1.34,0.0,0.0,0.0,5.37,3.07,& !pine-hardwood 400s
       &0.15,0.74,1.70,0.38,0.97,2.68,0.0,0.0,0.0,5.17,4.52,& !oak-hickory 500s
       &0.20,0.92,2.19,0.41,1.46,3.80,0.0,0.0,0.0,2.49,2.80,& !elm-ash-cottonwood 700s
       &0.19,0.88,1.95,0.56,1.62,1.82,0.0,0.0,0.0,3.88,3.41,& !maple-beech-birch 800s
       &0.02,0.21,0.40,0.02,0.33,0.42,0.0,0.0,0.0,3.12,2.05/ !nonstocked 999

  ! LS and ON
  real, save :: FULIV_LS(2,9), FUINI_LS(MXFLCL,26)

  !  CURRENTLY THE HERB AND SHRUB VALUES ARE ESTIMATED FROM FIA FOREST
  !  TYPE AND SIZE CLASS.  ONLY THREE FOREST TYPES ARE CONSIDERED:
  !  JACK PINE, RED/WHITE PINE, AND HARDWOODS.
  !  THE HERB AND SHRUB VALUES COME FROM THE FOLLOWING DOCUMENTS:

  !  Ottmar, Roger D.; Vihnanek, Robert E. 1999. Stero photo series for
  !  quantifying natural fuels.  Volume V: midwest red and white pine, northern
  !  tallgrass prairie, and mixed oak types in the Central and Lake States.
  !  PMS 834.  Boise, ID: National Wildfire Coordinating Group, National
  !  Interagency Fire Center.  99 p.

  !  Ottmar, Roger D.; Vihnanek, Robert E.; Wright, Clinton S. 2002. Stero
  !  photo series for quantifying natural fuels.  Volume Va: jack pine in
  !  the Lake States.  PMS 837.  Boise, ID: National Wildfire Coordinating
  !  Group, National Interagency Fire Center.  49 p.

  !                  herbs, shrubs
  data FULIV_LS /0.12, 0.17,& ! white / red pine, sz cl 1 - use MP06
       &0.08, 0.02,& ! white / red pine, sz cl 2 - use MP10
       &0.06, 0.00,& ! white / red pine, sz cl 3 - use MP09
       &0.06, 0.63,& ! jack pine, sz cl 1 - use photo JP16
       &0.10, 0.04,& ! jack pine, sz cl 2 - use JP15
       &0.14, 0.35,& ! jack pine, sz cl 3 - use JP11
       &0.00, 0.00,& ! hardwoods, sz cl 1 - use MO03
       &0.00, 0.00,& ! hardwoods, sz cl 2 - MO11
       &0.00, 0.01/ ! hardwoods, sz cl 3 - use MO09

  !  CURRENTLY, THE INITIAL DEAD SURFACE FUEL LOADINGS ARE ESTIMATED
  !  FROM FIA FOREST TYPE AND SIZE CLASS.

  !                  <.25 to1  1-3   3-6 6-12  12-20 20-35 35-50 >50  Lit  Duf
  data FUINI_LS /0.09,0.51,1.76,0.78,1.89,1.95,0.0,0.0,0.0,1.83,3.87,& ! white / red pine (100), sz cl 1
       &0.07,0.51,0.93,0.06,0.26,0.00,0.0,0.0,0.0,0.54,1.43,& ! white / red pine (100), sz cl 2
       &0.07,0.25,0.18,0.00,0.00,0.00,0.0,0.0,0.0,2.05,9.96,& ! white / red pine (100), sz cl 3
       &0.31,2.22,4.99,0.64,2.11,1.46,0.0,0.0,0.0,1.44,9.05,& ! jack pine (101), sz cl 1
       &0.12,0.44,1.05,0.66,1.26,0.00,0.0,0.0,0.0,0.81,2.97,& ! jack pine (101), sz cl 2
       &0.11,0.89,4.58,4.98,4.76,0.00,0.0,0.0,0.0,0.20,2.09,& ! jack pine (101), sz cl 3
       &0.40,0.95,1.79,1.28,4.47,1.46,0.0,0.0,0.0,0.90,64.29,& ! spruce - fir (120), sz cl 1
       &0.19,0.60,1.22,0.52,1.88,0.57,0.0,0.0,0.0,2.36,80.12,& ! spruce - fir (120), sz cl 2
       &0.07,0.49,2.04,0.98,2.61,0.35,0.0,0.0,0.0,1.20,36.70,& ! spruce - fir (120), sz cl 3
       &0.00,0.00,0.00,0.79,0.00,0.00,0.0,0.0,0.0,0.07,8.28,& ! eastern redcedar (180)
       &0.12,0.57,1.14,0.62,3.71,0.37,0.0,0.0,0.0,0.81,2.14,& ! oak - pine (400), sz cl 1
       &0.11,0.95,1.59,0.17,1.89,0.00,0.0,0.0,0.0,0.29,1.28,& ! oak - pine (400), sz cl 2
       &0.12,0.49,0.60,0.67,0.77,0.00,0.0,0.0,0.0,0.20,4.77,& ! oak - pine (400), sz cl 3
       &0.18,0.53,1.60,0.78,1.65,0.52,0.0,0.0,0.0,0.91,4.45,& ! oak - hickory (500), sz cl 1
       &0.24,0.59,1.41,0.74,1.61,1.30,0.0,0.0,0.0,0.44,3.02,& ! oak - hickory (500), sz cl 2
       &0.09,0.80,0.16,0.48,0.51,0.00,0.0,0.0,0.0,0.49,3.96,& ! oak - hickory (500), sz cl 3
       &0.17,0.87,2.10,0.97,2.17,4.52,0.0,0.0,0.0,1.61,40.33,& ! elm - ash - cottonwood (700), sz cl 1
       &0.22,0.48,1.78,1.01,3.09,0.89,0.0,0.0,0.0,1.00,156.25,& ! elm - ash - cottonwood (700), sz cl 2
       &0.13,0.26,0.74,0.49,1.88,0.12,0.0,0.0,0.0,1.17,21.42,& ! elm - ash - cottonwood (700), sz cl 3
       &0.22,0.62,1.74,0.99,1.77,1.41,0.0,0.0,0.0,1.38,7.82,& ! maple - beech - birch (800), sz cl 1
       &0.29,0.74,2.11,0.96,1.92,3.33,0.0,0.0,0.0,0.90,7.65,& ! maple - beech - birch (800), sz cl 2
       &0.23,0.69,2.96,1.15,2.81,0.28,0.0,0.0,0.0,0.81,2.37,& ! maple - beech - birch (800), sz cl 3
       &0.13,0.86,2.10,0.82,2.76,1.10,0.0,0.0,0.0,0.71,14.75,& ! aspen - birch (900), sz cl 1
       &0.12,0.70,2.51,1.04,2.41,2.70,0.0,0.0,0.0,0.53,6.58,& ! aspen - birch (900), sz cl 2
       &0.13,0.52,1.69,0.77,1.80,0.66,0.0,0.0,0.0,1.04,9.55,& ! aspen - birch (900), sz cl 3
       &0.07,0.32,0.34,0.19,0.63,0.00,0.0,0.0,0.0,0.00,0.36/ ! nonstocked (999)

  ! Number of vegetation codes. These must match the dimensions of the
  ! vegetation code arrays in each HABTYP (ICITYP in CI). CR has one set
  ! for Region 2 and one for Region 3.
  integer, parameter :: MXVCODE_BM = 92, MXVCODE_CI = 130, MXVCODE_EC = 155, MXVCODE_TT = 363, MXVCODE_UT = 363
  integer, parameter :: NR2 = 376, NR3 = 242

  ! Loadings by cover species (tons/acre), and the cover species of each
  ! vegetation code.

  ! BM
  real, save :: FULIVE_BM(2,MAXSP_BM), FULIVI_BM(2,MAXSP_BM)
  real, save :: FUINIE_BM(MXFLCL,MAXSP_BM), FUINII_BM(MXFLCL,MAXSP_BM)
  integer*1, save :: COVINI_BM(MXVCODE_BM)
  integer, save :: BMHMC(MXVCODE_BM), BMWMD(MXVCODE_BM)

  !     EACH BM HABITAT CODE MAPS TO EITHER HOT (1), MODERATE (2)
  !     OR COLD (3).  (FROM FMR6SDCY)

  data BMHMC(1:50) /&
       &3, 3, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 3, 3, 3, 3, 3, 3, 3,&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
       &2, 3, 3, 2, 3, 2, 2, 2, 3, 3,&
       &3, 2, 2, 2, 2, 2, 3, 3, 1, 1/
  data BMHMC(51:92) /&
       &1, 1, 2, 2, 2, 1, 2, 2, 1, 2,&
       &1, 1, 1, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 3, 2, 2, 2,&
       &2, 1/

  !     EACH BM HABITAT CODE MAPS TO EITHER WET (1), MESIC (2) OR DRY (3).  (FROM FMR6SDCY)

  data BMWMD(1:50) /&
       &3, 3, 3, 3, 3, 2, 3, 3, 3, 3,&
       &3, 2, 3, 2, 1, 2, 3, 1, 1, 2,&
       &1, 1, 2, 2, 2, 2, 2, 3, 2, 3,&
       &2, 3, 3, 1, 1, 1, 2, 1, 2, 3,&
       &3, 3, 2, 2, 2, 2, 3, 3, 3, 3/
  data BMWMD(51:92) /&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
       &3, 3, 3, 3, 3, 3, 3, 1, 1, 2,&
       &2, 2, 2, 1, 1, 1, 3, 3, 3, 2,&
       &2, 2, 3, 3, 2, 1, 3, 2, 1, 2,&
       &2, 2/

  !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     (SPP 6 LEFT POPULATED TO PREVENT ZERO-TROUBLES)

  !                  herbs, shrubs
  data FULIVE_BM /0.15,  0.1,& !WP
       &0.2,  0.2,& !WL
       &0.2,  0.2,& !DF
       &0.15,  0.1,& !GF
       &0.2,  0.2,& !MH
       &0.14, 0.35,& !WJ (WJ - Ottmar vol 1)
       &0.2,  0.1,& !LP
       &0.15,  0.2,& !ES
       &0.15,  0.2,& !AF
       &0.2, 0.25,& !PP
       &0.2,  0.1,& !WB (USE BM LP)
       &0.2,  0.1,& !LM (USE BM LP)
       &0.2,  0.2,& !PY (USE BM DF)
       &0.2,  0.2,& !YC (USE WC RC)
       &0.25, 0.25,& !AS (USE UT AS; Ottmar 2000?)
       &0.25, 0.25,& !CW (USE UT AS)
       &0.2, 0.25,& !OS (USE BM PP VALUES)
       &0.25, 0.25/ !OH (USE UT AS)

  !     INITIAL LIVE FUEL LOADING FOR 'INTIALIZING STANDS WITH 10% COVER
  !     (SPP 6 LEFT POPULATED TO PREVENT ZERO-TROUBLES)

  !                  herbs, shrubs
  data FULIVI_BM /0.30,  2.0,& !WP
       &0.4,  2.0,& !WL
       &0.4,  2.0,& !DF
       &0.30,  2.0,& !GF
       &0.4,  2.0,& !MH
       &0.10, 2.06,& !WJ (WJ - Ottmar vol 1)
       &0.4,  1.0,& !LP
       &0.30,  2.0,& !ES
       &0.30,  2.0,& !AF
       &0.25, 0.10,& !PP
       &0.4,  1.0,& !WB (USE BM LP)
       &0.4,  1.0,& !LM (USE BM LP)
       &0.4,  2.0,& !PY (USE BM DF)
       &0.4,  2.0,& !YC (USE WC RC)
       &0.18, 1.32,& !AS (USE UT AS)
       &0.18, 1.32,& !CW (USE UT AS)
       &0.25, 0.10,& !OS (USE BM PP VALUES)
       &0.18, 1.32/ !OH (USE UT AS)

  !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD (SPP 6 LEFT
  !     POPULATED TO PREVENT ZERO-TROUBLES)

  !                  <.25 to1  1-3   3-6 6-12 12-20 20-35 35-50 >50  Lit  Duf
  data FUINIE_BM /1.0, 1.0, 1.6, 10.0,10.0,10.0, 0.0,0.0,0.0,0.8,30.0,& !WP
       &0.9 ,0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !WL
       &0.9 ,0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !DF
       &0.7 ,0.7, 3.0,  7.0, 7.0, 0.0, 0.0,0.0,0.0,0.6,25.0,& !GF
       &2.2, 2.2, 5.2, 15.0,20.0,15.0, 0.0,0.0,0.0,1.0,35.0,& !MH
       &0.1, 0.2, 0.4,  0.5, 0.8, 1.0, 0.0,0.0,0.0,0.1, 0.0,& !WJ (Ottmar and others vol 1 1998)
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !LP
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !ES
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !AF
       &0.7, 0.7, 1.6,  2.5, 2.5, 0.0, 0.0,0.0,0.0,1.4, 5.0,& !PP
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !WB (USE BM LP)
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !LM (USE BM LP)
       &0.9, 0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !PY (USE BM DF)
       &2.2, 2.2, 5.2, 15.0,20.0,15.0, 0.0,0.0,0.0,1.0,35.0,& !YC (USE WC RC)
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !AS (USE UT AS)
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !CW (USE UT AS)
       &0.7, 0.7, 1.6,  2.5, 2.5, 0.0, 0.0,0.0,0.0,1.4, 5.0,& !OS (USE BM PP VALUES)
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8/ !OH (USE UT AS)

  !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD (SPP 6 LEFT
  !     POPULATED TO PREVENT ZERO-TROUBLES)

  !                  <.25 to1  1-3   3-6 6-12 12-20 20-35 35-50 >50  Lit  Duf
  data FUINII_BM /0.6, 0.6, 0.8,  6.0, 6.0, 6.0, 0.0,0.0,0.0,0.4,12.0,& !WP
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !WL
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !DF
       &0.5, 0.5, 2.0,  2.8, 2.8, 0.0, 0.0,0.0,0.0,0.3,12.0,& !GF
       &1.6, 1.6, 3.6,  6.0, 8.0, 6.0, 0.0,0.0,0.0,0.5,12.0,& !WH
       &0.2, 0.4, 0.2,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.2, 0.0,& !WJ (Ottmar and others vol 1 1998)
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !LP
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !ES
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !AF
       &0.1, 0.1, 0.2,  0.5, 0.5, 0.0, 0.0,0.0,0.0,0.5, 0.8,& !PP
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !WB (USE BM LP)
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !LM (USE BM LP)
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !PY (USE BM DF)
       &1.1, 1.1, 3.6,  6.0, 8.0, 6.0, 0.0,0.0,0.0,0.5,12.0,& !YC (USE WC RC)
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !AS (USE UT AS)
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !CW (USE UT AS)
       &0.1, 0.1, 0.2,  0.5, 0.5, 0.0, 0.0,0.0,0.0,0.5, 0.8,& !OS (USE BM PP VALUES)
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6/ !OH (USE UT AS)

  !     DOMINANT SPECIES FOR EACH (OPTIONAL) VEGETATION CODE.
  !     DERIVED FROM VEG CODES IN PCOML ARRAY IN **HABTYP**

  data COVINI_BM(1:50) /&
       &9,  9,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  9,  9,  9,  9,  8,  8,  8,&
       &8,  8,  9,  9,  9,  9,  9,  9,  9,  9,&
       &7,  7,  7,  7,  7,  7,  7,  7,  7,  7,&
       &7,  7,  7,  7,  7,  7,  5,  5, 10, 10/
  data COVINI_BM(51:92) /&
       &10, 10, 10, 10, 10, 10, 10, 10, 10, 10,&
       &10, 10, 10, 10, 10, 10, 10,  4,  4,  4,&
       &4,  4,  4,  4,  4,  4,  4,  4,  4,  4,&
       &4,  4,  4,  4,  4,  4,  4,  4,  4,  7,&
       &7,  7/

  ! CI
  real, save :: FULIVE_CI(2,MAXSP_CI), FULIVI_CI(2,MAXSP_CI)
  real, save :: FUINIE_CI(MXFLCL,MAXSP_CI), FUINII_CI(MXFLCL,MAXSP_CI)
  integer*1, save :: COVINI_CI(MXVCODE_CI), MAPPVG(MXVCODE_CI), MAPS9B(MXVCODE_CI), MAPDRY_CI(MXVCODE_CI)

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

  !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER

  !                  herbs, shrubs

  data FULIVE_CI /&
       &0.15,   0.1,& !WP
       &0.2,   0.2,& !WL
       &0.2,   0.2,& !DF
       &0.15,   0.1,& !GF
       &0.2,   0.2,& !WH
       &0.2,   0.2,& !RC
       &0.2,   0.1,& !LP
       &0.15,   0.2,& !ES
       &0.15,   0.2,& !AF
       &0.2,  0.25,& !PP
       &0.2,  0.10,& !WB uses LP
       &0.2,   0.2,& !PY uses DF
       &0.25,  0.25,& !AS - Ottmar 2000
       &0.04,  0.05,& !WJ - Ottmar 2000
       &0.25,  0.25,& !MC - use CR AS
       &0.2,  0.10,& !LM uses UT WB/LM
       &0.25,  0.25,& !CW use AS
       &0.15,   0.2,& !OS
       &0.25,  0.25/ !OH use AS

  !     INITIAL LIVE FUEL LOADING FOR INTIALIZING STANDS WITH 10% COVER

  !                  herbs, shrubs

  data FULIVI_CI /&
       &0.30,   2.0,& !WP
       &0.4,   2.0,& !WL
       &0.4,   2.0,& !DF
       &0.30,   2.0,& !GF
       &0.4,   2.0,& !WH
       &0.4,   2.0,& !RC
       &0.4,   1.0,& !LP
       &0.30,   2.0,& !ES
       &0.30,   2.0,& !AF
       &0.25,  0.10,& !PP
       &0.4,   1.0,& !WB uses LP
       &0.4,   2.0,& !PY uses DF
       &0.18,  1.32,& !AS - Ottmar 2000
       &0.13,  1.63,& !WJ - Ottmar 2000
       &0.18,  1.32,& !MC - use CR AS
       &0.4,   1.0,& !LM uses LP
       &0.18,  1.32,& !CW use AS
       &0.30,   2.0,& !OS
       &0.18,  1.32/ !OH use AS

  !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !      <.25   to1   1-3   3-6  6-12 12-20 20-35 35-50   >50   Lit  Duf

  data FUINIE_CI /&
       &1.0,  1.0,  1.6, 10.0, 10.0, 10.0,  0.0,  0.0,  0.0,  0.8, 30.0,& !WP
       &0.9,  0.9,  1.6,  3.5,  3.5,  0.0,  0.0,  0.0,  0.0,  0.6, 10.0,& !WL
       &0.9,  0.9,  1.6,  3.5,  3.5,  0.0,  0.0,  0.0,  0.0,  0.6, 10.0,& !DF
       &0.7,  0.7,  3.0,  7.0,  7.0,  0.0,  0.0,  0.0,  0.0,  0.6, 25.0,& !GF
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !WH
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !RC
       &0.9,  0.9,  1.2,  7.0,  8.0,  0.0,  0.0,  0.0,  0.0,  0.6, 15.0,& !LP
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& !ES
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& !AF
       &0.7,  0.7,  1.6,  2.5,  2.5,  0.0,  0.0,  0.0,  0.0,  1.4,  5.0,& !PP
       &0.9,  0.9,  1.2,  7.0,  8.0,  0.0,  0.0,  0.0,  0.0,  0.6, 15.0,& !WB use LP
       &0.9,  0.9,  1.6,  3.5,  3.5,  0.0,  0.0,  0.0,  0.0,  0.6, 10.0,& !PY use DF
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !AS - Ottmar 2000
       &0.2,  0.8,  2.3,  1.4,  3.0,  0.0,  0.0,  0.0,  0.0,  0.5,  0.0,& !WJ - Ottmar 2000
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !MC - use CR AS
       &0.9,  0.9,  1.2,  7.0,  8.0,  0.0,  0.0,  0.0,  0.0,  0.6, 15.0,& !LM use LP
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !CW use AS
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& !OS
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8/ !OH use AS

  !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !      <.25   to1   1-3   3-6  6-12  12-20 20-35 35-50  >50   Lit  Duf

  data FUINII_CI /&
       &0.6,  0.6,  0.8,  6.0,  6.0,  6.0,  0.0,  0.0,  0.0,  0.4, 12.0,& !WP
       &0.5,  0.5,  1.0,  1.4,  1.4,  0.0,  0.0,  0.0,  0.0,  0.3,  5.0,& !WL
       &0.5,  0.5,  1.0,  1.4,  1.4,  0.0,  0.0,  0.0,  0.0,  0.3,  5.0,& !DF
       &0.5,  0.5,  2.0,  2.8,  2.8,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !GF
       &1.6,  1.6,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !WH
       &1.6,  1.6,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !RC
       &0.6,  0.7,  0.8,  2.8,  3.2,  0.0,  0.0,  0.0,  0.0,  0.3,  7.0,& !LP
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !ES
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !AF
       &0.1,  0.1,  0.2,  0.5,  0.5,  0.0,  0.0,  0.0,  0.0,  0.5,  0.8,& !PP
       &0.6,  0.7,  0.8,  2.8,  3.2,  0.0,  0.0,  0.0,  0.0,  0.3,  7.0,& !WB use LP
       &0.5,  0.5,  1.0,  1.4,  1.4,  0.0,  0.0,  0.0,  0.0,  0.3,  5.0,& !PY use DF
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !AS - Ottmar 2000
       &0.0,  0.1,  0.0,  0.0,  0.0,  0.0,  0.0,  0.0,  0.0,  0.3,  0.0,& !WJ - Ottmar 2000
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !MC - use CR AS
       &0.6,  0.7,  0.8,  2.8,  3.2,  0.0,  0.0,  0.0,  0.0,  0.3,  7.0,& !LM use LP
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !CW use AS
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !OS
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6/ !OH use AS

  !     DOMINANT SPECIES FOR EACH (OPTIONAL) VEGETATION CODE.
  !     DERIVED FROM VEG CODES IN ICITYP ARRAY IN **BLKDAT**

  data COVINI_CI(1:50) /&
       &16,16,16,16,10,10,10,10,10,10,&
       &10,10,10,10, 3, 3, 3, 3, 3, 3,&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3/
  data COVINI_CI(51:100) /&
       &3, 3, 3, 3, 3, 8, 8, 8, 8, 8,&
       &4, 4, 4, 4, 4, 4, 4, 4, 4, 4,&
       &4, 4, 4, 4, 4, 9, 9, 9, 9, 9,&
       &9, 9, 9, 9, 9, 9, 9, 9, 9, 9,&
       &9, 9, 9, 9, 9, 9, 9, 9, 9, 9/
  data COVINI_CI(101:130) /&
       &9, 9, 9, 9, 9, 9, 9, 9, 9, 9,&
       &9, 9, 9, 9, 9, 9, 9, 9, 9, 9,&
       &9, 9,11,11, 7, 7, 7, 7, 7, 3/

  !     PLANT VEGETATION GROUP FOR EACH OF THE ICITYP VEG
  !     CODES (ICITYP ARRAY IN **BLKDAT**); PROVIDED BY
  !     KATHY GEIER-HAYES.

  data MAPPVG(1:50) /&
       &10,10,10,10, 1, 1, 1, 1, 1, 1,&
       &1, 2, 2, 1, 1, 1, 1, 1, 1, 3,&
       &2, 2, 2, 4, 3, 3, 2, 4, 2, 2,&
       &4, 2, 4, 2, 4, 4, 2, 2, 4, 4,&
       &2, 4, 4, 4, 4, 4, 1, 1, 3, 3/
  data MAPPVG(51:100) /&
       &3, 4, 4, 4, 4, 7, 7, 7, 9, 7,&
       &5, 5, 6, 6, 6, 6, 6, 6, 6, 6,&
       &5, 6, 6, 6, 6, 7, 9, 8, 8, 8,&
       &9, 9, 9, 8,10, 7, 9, 9, 9, 9,&
       &9, 8, 8, 8,10, 8, 8, 8, 7, 7/
  data MAPPVG(101:130) /&
       &10,11, 7, 7, 7, 7, 7, 7, 7,10,&
       &11, 8,10, 7, 7,10,10,11,11,10,&
       &10,11,11,11,10,10,10,10,10, 4/

  !     HABITAT CODES THAT INCLUDE SNOWBERRY (PHMA) OR
  !     NINEBARK (SYAL) ARE 1; ALL OTHERS ARE 0.

  data MAPS9B(1:50) /&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 1, 1, 0, 0, 0, 0, 0, 0, 0,&
       &1, 1, 1, 1, 0, 0, 1, 1, 1, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0/
  data MAPS9B(51:100) /&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 1, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0/
  data MAPS9B(101:130) /&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0/

  !     HABITAT MOISTURE CODES PROVIDED BY
  !     KATHY GEIER-HAYES. 0 = DRY; 1 = MESIC
  !     2 = MOIST

  data MAPDRY_CI(1:50) /&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 1, 0, 0, 0, 0, 0,&
       &1, 1, 0, 0, 1, 1, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
       &0, 0, 0, 0, 0, 0, 0, 0, 1, 0/
  data MAPDRY_CI(51:100) /&
       &1, 0, 0, 0, 0, 1, 2, 1, 2, 0,&
       &1, 0, 1, 1, 1, 1, 1, 1, 1, 0,&
       &0, 1, 1, 1, 1, 1, 2, 1, 1, 1,&
       &2, 2, 2, 1, 0, 1, 2, 2, 2, 1,&
       &2, 1, 1, 1, 1, 1, 1, 1, 1, 1/
  data MAPDRY_CI(101:130) /&
       &1, 1, 1, 0, 1, 1, 1, 1, 0, 1,&
       &1, 1, 0, 0, 0, 0, 0, 0, 1, 1,&
       &1, 1, 1, 1, 1, 0, 0, 1, 0, 1/

  ! CR
  real, save :: FULIVE_CR(2,MAXSP_CR), FULIVI_CR(2,MAXSP_CR)
  real, save :: FUINIE_CR(MXFLCL,MAXSP_CR), FUINII_CR(MXFLCL,MAXSP_CR)
  integer*2, save :: COVINI2(NR2), COVINI3(NR3)

  !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER

  !                  herbs, shrubs
  data FULIVE_CR /&
       &0.15,  0.20,& !  1 subalpine fir
       &0.15,  0.20,& !  2 corkbark fir - use subalpine fir
       &0.20,  0.20,& !  3 Douglas-fir
       &0.15,  0.10,& !  4 grand fir
       &0.15,  0.10,& !  5 white fir
       &0.15,  0.20,& !  6 mountain hemlock (NI)
       &0.20,  0.20,& !  7 western redcedar (NI)
       &0.20,  0.20,& !  8 western larch (NI)
       &0.04,  0.05,& !  9 bristlecone pine - use pinyon pine / juniper
       &0.20,  0.10,& ! 10 limber pine - use lodgepole pine
       &0.20,  0.10,& ! 11 lodgepole pine
       &0.04,  0.05,& ! 12 pinyon pine - Ottmar, 2000
       &0.20,  0.25,& ! 13 ponderosa pine
       &0.20,  0.10,& ! 14 whitebark pine - use LP
       &0.15,  0.10,& ! 15 southwestern white pine (NI WP)
       &0.04,  0.05,& ! 16 Utah juniper - Ottmar, 2000
       &0.15,  0.20,& ! 17 blue spruce - use Engelmann spruce
       &0.15,  0.20,& ! 18 Engelmann spruce
       &0.15,  0.20,& ! 19 white spruce - use Engelmann spruce
       &0.25,  0.25,& ! 20 quaking aspen - Ottmar, 2000
       &0.25,  0.25,& ! 21 narrowleaf cottonwood - use aspen
       &0.25,  0.25,& ! 22 plains cottonwood - use aspen
       &0.23,  0.22,& ! 23 Gambel oak - Ottmar, 2000
       &0.23,  0.22,& ! 24 Arizona white oak - use gambel oak
       &0.23,  0.22,& ! 25 emory oak - use gambel oak
       &0.23,  0.22,& ! 26 bur oak - use gambel oak
       &0.23,  0.22,& ! 27 silverleaf oak - use gambel oak
       &0.25,  0.25,& ! 28 paper birch - use quaking aspen
       &0.04,  0.05,& ! 29 alligator juniper - use Utah juniper
       &0.04,  0.05,& ! 30 Rocky Mountain juniper - use Utah juniper
       &0.04,  0.05,& ! 31 oneseed juniper - use Utah juniper
       &0.04,  0.05,& ! 32 Eastern redcedar - use Utah juniper
       &0.04,  0.05,& ! 33 singleleaf pinyon - use pinyon pine
       &0.04,  0.05,& ! 34 border pinyon - use pinyon pine
       &0.04,  0.05,& ! 35 Arizona pinyon - use pinyon pine
       &0.20,  0.25,& ! 36 Chihuahua pine - use ponderosa pine
       &0.20,  0.10,& ! 37 other softwoods - use lodgepole pine
       &0.25,  0.25& ! 38 other hardwoods - use aspen
       &/

  !     INITIAL LIVE FUEL LOADING FOR 'INTIALIZING STANDS WITH 10% COVER

  !                  herbs, shrubs
  data FULIVI_CR /&
       &0.30,  2.00,& !  1 subalpine fir
       &0.30,  2.00,& !  2 corkbark fir - use subalpine fir
       &0.40,  2.00,& !  3 Douglas-fir
       &0.30,  2.00,& !  4 grand fir
       &0.30,  2.00,& !  5 white fire
       &0.30,  2.00,& !  6 mountain hemlock (NI)
       &0.40,  2.00,& !  7 western redcedar (NI)
       &0.40,  2.00,& !  8 western larch (NI)
       &0.13,  1.63,& !  9 bristlecone pine - use pinyon pine / juniper
       &0.40,  1.00,& ! 10 limber pine - use LP
       &0.40,  1.00,& ! 11 lodgepole pine
       &0.13,  1.63,& ! 12 pinyon pine - Ottmar, 2000
       &0.25,  0.10,& ! 13 ponderosa pine
       &0.40,  1.00,& ! 14 whitebark pine - use LP
       &0.30,  2.00,& ! 15 southwestern white pine (NI WP)
       &0.13,  1.63,& ! 16 Utah juniper - Ottmar, 2000
       &0.30,  2.00,& ! 17 blue spruce - use ES
       &0.30,  2.00,& ! 18 Engelmann spruce
       &0.30,  2.00,& ! 19 white spruce - use Engelmann spruce
       &0.18,  1.32,& ! 20 quaking aspen - Ottmar, 2000
       &0.18,  1.32,& ! 21 narrowleaf cottonwood - use quaking aspen
       &0.18,  1.32,& ! 22 plains cottonwood - use quaking aspen
       &0.55,  0.35,& ! 23 Gambel oak - Ottmar, 2000
       &0.55,  0.35,& ! 24 Arizona white oak - use gambel oak
       &0.55,  0.35,& ! 25 emory oak - use gambel oak
       &0.55,  0.35,& ! 26 bur oak - use gambel oak
       &0.55,  0.35,& ! 27 silverleaf oak - use gambel oak
       &0.18,  1.32,& ! 28 paper birch - use quaking aspen
       &0.13,  1.63,& ! 29 alligator juniper - use Utah juniper
       &0.13,  1.63,& ! 30 Rocky Mountain juniper - use Utah juniper
       &0.13,  1.63,& ! 31 oneseed juniper - use Utah juniper
       &0.13,  1.63,& ! 32 Eastern redcedar - use Utah juniper
       &0.13,  1.63,& ! 33 singleleaf pinyon - use pinyon pine
       &0.13,  1.63,& ! 34 border pinyon - use pinyon pine
       &0.13,  1.63,& ! 35 Arizona pinyon - use pinyon pine
       &0.25,  0.10,& ! 36 Chihuahua pine - use ponderosa pine
       &0.40,  1.00,& ! 37 other softwoods - use lodgepole pine
       &0.18,  1.32& ! 38 other hardwoods - use quaking aspen
       &/

  !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !                  <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf
  data FUINIE_CR /&
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !  1 subalpine fir
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !  2 corkbark fir - use subalpine fir
       &0.9, 0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !  3 Douglas-fir
       &0.7, 0.7, 3.0,  7.0, 7.0, 0.0, 0.0,0.0,0.0,0.6,25.0,& !  4 grand fir
       &0.7, 0.7, 3.0,  7.0, 7.0, 0.0, 0.0,0.0,0.0,0.6,25.0,& !  5 white fir
       &1.1 ,1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !  6 mountain hemlock (NI)
       &1.6, 1.6, 5.2, 15.0,20.0,15.0, 0.0,0.0,0.0,1.0,35.0,& !  7 western redcedar (NI)
       &0.9 ,0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !  8 western larch (NI)
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !  9 bristlecone pine - use pinyon pine / juniper
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& ! 10 limber pine - use lodgepole pine
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& ! 11 lodgepole pine
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 12 pinyon pine - Ottmar, 2000
       &0.7, 0.7, 1.6,  2.5, 2.5, 0.0, 0.0,0.0,0.0,1.4, 5.0,& ! 13 ponderosa pine
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& ! 14 whitebark pine - use lodgepole pine
       &1.0, 1.0, 1.6, 10.0,10.0,10.0, 0.0,0.0,0.0,0.8,30.0,& ! 15 southwestern white pine - use NI WP
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 16 Utah juniper - Ottmar, 2000
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& ! 17 blue spruce - use Engelmann spruce
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& ! 18 Engelmann spruce
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& ! 19 white spruce - use Engelmann spruce
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& ! 20 quaking aspen - Ottmar, 2000
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& ! 21 narrowleaf cottonwood - use aspen
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& ! 22 plains cottonwood - use aspen
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& ! 23 Gambel oak - Ottmar, 2000
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& ! 24 Arizona white oak - use gambel oak
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& ! 25 emory oak - use gambel oak
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& ! 26 bur oak - use gambel oak
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& ! 27 silverleaf oak - use gambel oak
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& ! 28 paper birch - use quaking aspen
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 29 alligator juniper - use Utah juniper
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 30 Rocky Mountain juniper - use Utah juniper
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 31 oneseed juniper - use Utah juniper
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 32 Eastern redcedar - use Utah juniper
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 33 singleleaf pinyon - use pinyon pine
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 34 border pinyon - use pinyon pine
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& ! 35 Arizona pinyon - use pinyon pine
       &0.7, 0.7, 1.6,  2.5, 2.5, 0.0, 0.0,0.0,0.0,1.4, 5.0,& ! 36 Chihuahua pine - use ponderosa pine
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& ! 37 others softwoods - use lodgepole pine
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8& ! 38 other hardwoods - use aspen
       &/

  !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !                  <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf
  data FUINII_CR /&
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !  1 subalpine fir
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !  1 corkbark fir - use subalpine fir
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !  3 Douglas-fir
       &0.5, 0.5, 2.0,  2.8, 2.8, 0.0, 0.0,0.0,0.0,0.3,12.0,& !  4 grand fir
       &0.5, 0.5, 2.0,  2.8, 2.8, 0.0, 0.0,0.0,0.0,0.3,12.0,& !  5 white fir
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !  6 mountain hemlock (NI)
       &1.6, 1.6, 3.6,  6.0, 8.0, 6.0, 0.0,0.0,0.0,0.5,12.0,& !  7 western redcedar (NI)
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !  8 western larch (NI)
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !  9 bristleoone pine - use pinyon pine / juniper
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& ! 10 limber pine - use lodgepole pine
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& ! 11 lodgepole pine
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 12 pinyon pine - Ottmar, 2000
       &0.1, 0.1, 0.2,  0.5, 0.5, 0.0, 0.0,0.0,0.0,0.5, 0.8,& ! 13 ponderosa pine
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& ! 14 whitebark pine - use lodgepole pine
       &0.6, 0.6, 0.8,  6.0, 6.0, 6.0, 0.0,0.0,0.0,0.4,12.0,& ! 15 southwestern white pine - use NI WP
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 16 Utah juniper - Ottmar, 2000
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& ! 17 blue spruce - use Engelmann spruce
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& ! 18 Engelmann spruce
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& ! 19 white spruce - use Engelmann spruce
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& ! 20 quaking aspen - Ottmar, 2000
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& ! 21 narrowleaf cottonwood - use aspen
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& ! 22 plains cottonwood - use aspen
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& ! 23 Gambel oak - Ottmar, 2000
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& ! 24 Arizona white oak - use gambel oak
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& ! 25 emory oak - use gambel oak
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& ! 26 bur oak - use gambel oak
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& ! 27 silverleaf oak - use gambel oak
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& ! 28 paper birch - use aspen
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 29 alligator juniper - use Utah juniper
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 30 Rocky Mountain juniper - use Utah juniper
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 31 oneseed juniper - use Utah juniper
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 32 Eastern redcedar - use Utah juniper
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 33 singleleaf pinyon - use pinyon pine
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 34 border pinyon - use pinyon pine
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& ! 35 Arizona pinyon - use pinyon pine
       &0.1, 0.1, 0.2,  0.5, 0.5, 0.0, 0.0,0.0,0.0,0.5, 0.8,& ! 36 Chihuahua pine - use ponderosa pine
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& ! 37 other softwoods - use lodgepole pine
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6& ! 38 other hardwoods - use aspen
       &/

  !     REGION 2 - CHANGES IN R2HABT() **HABTYP** WILL
  !     AFFECT THIS

  data COVINI2(1:50) /&
       &5,  5,  5,  5,  5,  5,  5,  5,  5,  5,&
       &5,  5,  5,  5,  5,  5,  5,  5,  5,  5,&
       &5,  5,  5,  5,  5,  1,  1,  1,  1,  1,&
       &1,  1,  1,  1,  1,  1,  1,  1,  1,  1,&
       &1,  1,  1,  1,  1,  1,  1,  1,  1,  1/
  data COVINI2(51:100) /&
       &1,  1,  1,  1,  1,  1,  1,  1,  1,  1,&
       &1,  1,  1,  1,  1,  1,  1,  1,  1,  1,&
       &1,  1,  1,  1,  1,  1,  1,  1,  1, 18,&
       &18, 18, 18, 18, 18, 18, 18, 18, 18, 18,&
       &18, 18, 18, 18, 18, 18, 18, 18, 18, 19/
  data COVINI2(101:150) /&
       &19, 19, 19, 19, 19, 17, 17, 17, 17, 17,&
       &17, 17, 17, 17, 17, 17, 17, 17, 17, 17,&
       &17, 17, 17, 17, 17, 14, 14, 14, 14, 14,&
       &14, 14, 14, 14, 14, 14, 14,  9,  9,  9,&
       &9,  9, 11, 11, 11, 11, 11, 11, 11, 11/
  data COVINI2(151:200) /&
       &11, 11, 11, 11, 11, 10, 10, 10, 10, 10,&
       &10, 10, 10, 10, 10, 10, 10, 10, 13, 13,&
       &13, 13, 13, 13, 13, 13, 13, 13, 13, 13,&
       &13, 13, 13, 13, 13, 13, 13, 13, 13, 13,&
       &13, 13, 13, 13, 13, 13, 13, 13, 13, 13/
  data COVINI2(201:250) /&
       &13, 13, 13, 13, 13, 13, 13, 13, 13, 13,&
       &13, 13, 13, 13, 13, 13, 13, 13, 13, 13,&
       &13, 13, 13, 13, 13, 13, 13, 13, 13, 13,&
       &13, 13, 13, 13,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3/
  data COVINI2(251:300) /&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3, 24,&
       &24, 24, 21, 21, 21, 21, 21, 21, 21, 21,&
       &21, 21, 21, 21, 21, 21, 21, 20, 20, 20/
  data COVINI2(301:350) /&
       &20, 20, 20, 20, 20, 20, 20, 20, 20, 20,&
       &20, 20, 20, 20, 20, 20, 20, 20, 20, 20,&
       &20, 20, 20, 20, 20, 20, 20, 20, 20, 20,&
       &20, 24, 24, 20, 24, 24, 24, 24, 24, 24,&
       &24, 24,  3, 16, 16, 16, 12, 16, 16, 16/
  data COVINI2(351:376) /&
       &16, 16, 16, 16, 16, 16, 16, 16, 16, 16,&
       &12, 12, 12, 12, 12, 12, 12, 12, 12, 12,&
       &12, 12, 12, 12, 12, 12/

  !     REGION 3 - CHANGES IN R3HABT() **HABTYP** WILL
  !     AFFECT THIS

  data COVINI3(1:50) /&
       &5,  0,  0,  0,  5,  0, 16,  5,  5,  0,&
       &22,  5,  0,  0,  0,  0,  5,  5,  5,  0,&
       &5,  5,  5,  0,  5,  5,  5, 10,  5,  5,&
       &2,  2,  2,  1,  2, 18,  3,  2,  0,  0,&
       &0, 24,  2,  2,  3,  2,  2,  2,  2, 18/
  data COVINI3(51:100) /&
       &0,  3, 18, 18,  2, 18, 18, 18, 18, 18,&
       &18,  2,  5, 18, 17, 17, 17, 17, 13, 17,&
       &17, 17, 17, 13,  0,  0,  0, 24, 22, 13,&
       &0,  0, 22,  5, 13,  0,  0, 12,  0,  0,&
       &0, 13, 13, 13, 13, 22, 13, 13,  0, 13/
  data COVINI3(101:150) /&
       &13, 13,  0, 22, 13, 13,  0, 13, 13, 13,&
       &13, 13, 13,  3,  3,  3,  0,  0,  0,  3,&
       &3,  3,  9, 10, 20,  3, 10,  3,  3, 12,&
       &24,  3,  3,  3,  3,  3, 22, 22, 12, 12,&
       &12, 12, 12, 21, 21, 24, 24, 16,  0, 16/
  data COVINI3(151:200) /&
       &16, 16,  0, 24, 16, 16, 16, 16, 16, 16,&
       &16, 16, 16,  0, 16, 12, 16, 12, 16, 16,&
       &12, 16, 16,  0, 12, 24, 22, 12, 12, 12,&
       &12, 12, 12, 12, 12,  0, 12, 12, 12, 12,&
       &12, 12, 12, 16, 16,  0, 17, 16, 16,  0/
  data COVINI3(201:242) /&
       &16, 16, 16, 12, 12, 12, 12, 12, 12, 12,&
       &12, 12, 16,  0, 12, 12,  0,  0, 12, 12,&
       &9,  9,  9, 10,  0, 24, 17, 17, 24, 24,&
       &24, 24, 24, 24, 24, 24, 24, 16, 16, 12,&
       &24, 24/

  ! EC
  real, save :: FULIVE_EC(2,MAXSP_EC), FULIVI_EC(2,MAXSP_EC)
  real, save :: FUINIE_EC(MXFLCL,MAXSP_EC), FUINII_EC(MXFLCL,MAXSP_EC)
  integer*2, save :: COVINI_EC(MXVCODE_EC), MAPDRY_EC(MXVCODE_EC)
  integer, save :: ECHMC(MXVCODE_EC), ECWMD(MXVCODE_EC)

  !     EACH EC HABITAT CODE MAPS TO EITHER HOT (1), MODERATE (2)
  !     OR COLD (3).  (FROM FMR6SDCY)

  data ECHMC(1:50) /&
       &3, 3, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 1, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 3, 3, 3, 3/
  data ECHMC(51:100) /&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
       &3, 3, 2, 2, 2, 3, 3, 2, 2, 3,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 3, 3/
  data ECHMC(101:150) /&
       &3, 3, 3, 3, 3, 3, 3, 3, 3, 1,&
       &1, 1, 2, 1, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 2/
  data ECHMC(151:155) /&
       &2, 2, 2, 2, 2/

  !     EACH EC HABITAT CODE MAPS TO EITHER WET (1), MESIC (2) OR DRY (3). (FROM FMR6SDCY)

  data ECWMD(1:50) /&
       &3, 3, 2, 2, 2, 2, 1, 2, 2, 2,&
       &3, 3, 3, 3, 3, 2, 3, 3, 3, 3,&
       &2, 2, 3, 3, 2, 2, 3, 2, 2, 2,&
       &2, 3, 2, 2, 2, 3, 3, 3, 3, 3,&
       &2, 2, 2, 2, 2, 2, 3, 2, 2, 2/
  data ECWMD(51:100) /&
       &1, 2, 2, 2, 3, 3, 1, 2, 2, 3,&
       &1, 2, 2, 2, 2, 3, 3, 2, 2, 3,&
       &3, 3, 2, 2, 2, 2, 2, 1, 1, 1,&
       &2, 2, 2, 2, 2, 2, 2, 2, 3, 2,&
       &2, 2, 2, 2, 2, 2, 1, 2, 3, 2/
  data ECWMD(101:150) /&
       &3, 2, 1, 1, 2, 2, 2, 1, 2, 3,&
       &3, 3, 3, 3, 2, 2, 2, 2, 2, 2,&
       &2, 3, 3, 3, 3, 3, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 3, 2, 3,&
       &2, 3, 2, 3, 3, 2, 2, 2, 2, 2/
  data ECWMD(151:155) /&
       &2, 3, 2, 3, 2/

  !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER

  !                  herbs, shrubs
  data FULIVE_EC /0.15, 0.10,& ! 1 white pine NI
       &0.20, 0.20,& ! 2 western larch NI
       &0.20, 0.20,& ! 3 Douglas-fir NI
       &0.15, 0.10,& ! 4 pacific silver - use grand fir
       &0.20, 0.20,& ! 5 western redcedar NI
       &0.15, 0.10,& ! 6 grand fir NI
       &0.20, 0.10,& ! 7 lodgepole pine NI
       &0.15, 0.20,& ! 8 Engelmann spruce NI
       &0.15, 0.20,& ! 9 subalpine fir NI
       &0.20, 0.25,& !10 ponderosa pine NI
       &0.20, 0.20,& !11 western hemlock from WC
       &0.15, 0.20,& !12 mountain hemlock from other softwoods NI
       &0.20, 0.20,& !13 Pacific yew from WC - df
       &0.20, 0.10,& !14 whitebark pine from WC - lp
       &0.15, 0.10,& !15 noble fir from WC - gf
       &0.15, 0.10,& !16 white fir - use gf
       &0.20, 0.20,& !17 subalpine larch from WC - wl
       &0.20, 0.20,& !18 Alaska cedar from WC - rc
       &0.14, 0.35,& !19 western juniper from WC - (Ottmar Volume I)
       &0.20, 0.20,& !20 bigleaf maple from WC - df
       &0.20, 0.20,& !21 vine maple use bm
       &0.20, 0.20,& !22 red alder from WC - df
       &0.20, 0.20,& !23 paper birch from WC - df
       &0.25, 0.25,& !24 golden chinkapin from WC - use QA Ottmar and others 2000b
       &0.20, 0.20,& !25 Pacific dogwood from WC - df
       &0.25, 0.25,& !26 quaking aspen from WC - use QA Ottmar and others 2000b
       &0.25, 0.25,& !27 black cottonwood from WC - use QA Ottmar and others 2000b
       &0.23, 0.22,& !28 Oregon white oak from WC
       &0.25, 0.25,& !29 cherry and plum species from WC bc - use QA Ottmar and others 2000b
       &0.25, 0.25,& !30 willow species from WC - use QA Ottmar and others 2000b
       &0.15, 0.20,& !31 other softwoods NI
       &0.25, 0.25/ !32 other hardwoods - use QA Ottmar and others 2000b

  !     INITIAL LIVE FUEL LOADING FOR 'INTIALIZING STANDS WITH 10% COVER

  !                  herbs, shrubs
  data FULIVI_EC /0.30, 2.00,& ! 1 white pine NI
       &0.40, 2.00,& ! 2 western larch NI
       &0.40, 2.00,& ! 3 Douglas-fir NI
       &0.30, 2.00,& ! 4 pacific silver fir - use grand fir
       &0.40, 2.00,& ! 5 western redcedar NI
       &0.30, 2.00,& ! 6 grand fir NI
       &0.40, 1.00,& ! 7 lodgepole pine NI
       &0.30, 2.00,& ! 8 Engelmann spruce NI
       &0.30, 2.00,& ! 9 subalpine fir NI
       &0.25, 0.10,& !10 ponderosa pine NI
       &0.40, 2.00,& !11 western hemlock from WC
       &0.30, 2.00,& !12 mountain hemlock from other softwoods NI
       &0.40, 2.00,& !13 Pacific yew from WC - df
       &0.40, 1.00,& !14 whitebark pine from WC - lp
       &0.30, 2.00,& !15 noble fir from WC - gf
       &0.30, 2.00,& !16 white fir - use gf
       &0.40, 2.00,& !17 subalpine larch from WC - wl
       &0.40, 2.00,& !18 Alaska cedar from WC - rc
       &0.10, 2.06,& !19 western juniper from WC - (Ottmar Volume I)
       &0.40, 2.00,& !20 bigleaf maple from WC - df
       &0.40, 2.00,& !21 vine maple use bm
       &0.40, 2.00,& !22 red alder from WC - df
       &0.40, 2.00,& !23 paper birch from WC - df
       &0.18, 2.00,& !24 golden chinkapin from WC - use QA Ottmar and others 2000b, modified.
       &0.40, 2.00,& !25 Pacific dogwood from WC - df
       &0.18, 1.32,& !26 quaking aspen from WC - use QA Ottmar and others 2000b
       &0.18, 1.32,& !27 black cottonwood from WC - use QA Ottmar and others 2000b
       &0.55, 0.35,& !28 Oregon white oak from WC
       &0.18, 1.32,& !29 cherry and plum species from WC bc - use QA Ottmar and others 2000b
       &0.18, 1.32,& !30 willow species from WC - use QA Ottmar and others 2000b
       &0.30, 2.00,& !31 other softwoods NI
       &0.18, 1.32/ !32 other hardwoods - use QA Ottmar and others 2000b

  !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !      <.25   to1   1-3   3-6  6-12 12-20 20-35 35-50   >50   Lit  Duf

  data FUINIE_EC /&
       &1.0,  1.0,  1.6, 10.0, 10.0, 10.0,  0.0,  0.0,  0.0,  0.8, 30.0,& ! 1 wp NI wp
       &0.9,  0.9,  1.6,  3.5,  3.5,  0.0,  0.0,  0.0,  0.0,  0.6, 10.0,& ! 2 wl NI wl
       &0.9,  0.9,  1.6,  3.5,  3.5,  0.0,  0.0,  0.0,  0.0,  0.6, 10.0,& ! 3 df NI df
       &0.7,  0.7,  3.0,  7.0,  7.0,  0.0,  0.0,  0.0,  0.0,  0.6, 25.0,& ! 4 sf NI gf
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& ! 5 rc NI rc
       &0.7,  0.7,  3.0,  7.0,  7.0,  0.0,  0.0,  0.0,  0.0,  0.6, 25.0,& ! 6 gf NI gf
       &0.9,  0.9,  1.2,  7.0,  8.0,  0.0,  0.0,  0.0,  0.0,  0.6, 15.0,& ! 7 lp NI lp
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& ! 8 es NI es
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& ! 9 af NI af
       &0.7,  0.7,  1.6,  2.5,  2.5,  0.0,  0.0,  0.0,  0.0,  1.4,  5.0,& !10 pp NI pp
       &0.7,  0.7,  3.0,  7.0,  7.0, 10.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !11 wh WC wh
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& !12 mh WC mh = NI es/af
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !13 py WC py = NI wh/rc
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& !14 wb WC wb = NI es/af
       &0.7,  0.7,  3.0,  7.0,  7.0,  0.0,  0.0,  0.0,  0.0,  0.6, 25.0,& !15 nf WC nf = NI gf
       &0.7,  0.7,  3.0,  7.0,  7.0,  0.0,  0.0,  0.0,  0.0,  0.6, 25.0,& !16 wf NI gf
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !17 ll WC bc = WC as
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !18 yc WC yc = NI wh/rc
       &0.1,  0.2,  0.4,  0.5,  0.8,  1.0,  0.0,  0.0,  0.0,  0.1,  0.0,& !19 wj WC ju - Ottmar Vol I
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !20 bm WC bm = NI wh/rc
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !21 vn WC bm = NI wh/rc
       &0.7,  0.7,  1.6,  2.5,  2.5,  5.0,  0.0,  0.0,  0.0,  0.8, 30.0,& !22 ra WC ra
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !23 pb WC pb = NI wh/rc
       &0.7,  0.7,  0.8,  1.2,  1.2,  0.5,  0.0,  0.0,  0.0,  1.4,  0.0,& !24 gc WC gc
       &2.2,  2.2,  5.2, 15.0, 20.0, 15.0,  0.0,  0.0,  0.0,  1.0, 35.0,& !25 dg WC dg = NI wh/rc
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !26 as WC as
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !27 cw WC cw = as
       &0.7,  0.7,  0.8,  1.2,  1.2,  0.5,  0.0,  0.0,  0.0,  1.4,  0.0,& !28 wo WC wo
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !29 pl WC bc = as
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8,& !30 wi WC wi = as
       &1.1,  1.1,  2.2, 10.0, 10.0,  0.0,  0.0,  0.0,  0.0,  0.6, 30.0,& !31 os NI ot
       &0.2,  0.6,  2.4,  3.6,  5.6,  0.0,  0.0,  0.0,  0.0,  1.4, 16.8/ !32 oh use as

  !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !      <.25   to1   1-3   3-6  6-12  12-20 20-35 35-50  >50   Lit  Duf

  data FUINII_EC /&
       &0.6,  0.6,  0.8,  6.0,  6.0,  6.0,  0.0,  0.0,  0.0,  0.4, 12.0,& ! 1 wp NI wp
       &0.5,  0.5,  1.0,  1.4,  1.4,  0.0,  0.0,  0.0,  0.0,  0.3,  5.0,& ! 2 wl NI wl
       &0.5,  0.5,  1.0,  1.4,  1.4,  0.0,  0.0,  0.0,  0.0,  0.3,  5.0,& ! 3 df NI df
       &0.5,  0.5,  2.0,  2.8,  2.8,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& ! 4 sf NI gf
       &1.6,  1.6,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& ! 5 rc NI rc
       &0.5,  0.5,  2.0,  2.8,  2.8,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& ! 6 gf NI gf
       &0.6,  0.7,  0.8,  2.8,  3.2,  0.0,  0.0,  0.0,  0.0,  0.3,  7.0,& ! 7 lp NI lp
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& ! 8 es NI es
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& ! 9 af NI af
       &0.1,  0.1,  0.2,  0.5,  0.5,  0.0,  0.0,  0.0,  0.0,  0.5,  0.8,& !10 pp NI pp
       &0.5,  0.5,  2.0,  2.8,  2.8,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !11 wh WC wh
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !12 mh WC mh = NI es/af
       &1.1,  1.1,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !13 py WC py = NI wh/rc
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !14 wb WC wb = NI es/af
       &0.5,  0.5,  2.0,  2.8,  2.8,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !15 nf WC nf = NI gf
       &0.5,  0.5,  2.0,  2.8,  2.8,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !16 wf NI gf
       &0.5,  0.5,  1.0,  1.4,  1.4,  0.0,  0.0,  0.0,  0.0,  0.3,  5.0,& !17 ll WC bc = WC as
       &1.1,  1.1,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !18 yc WC yc = NI wh/rc
       &0.2,  0.4,  0.2,  0.0,  0.0,  0.0,  0.0,  0.0,  0.0,  0.2,  0.0,& !19 wj WC ju - Ottmar Vol I
       &1.1,  1.1,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !20 bm WC bm = NI wh/rc
       &1.1,  1.1,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !21 vn WC bm = NI wh/rc
       &0.1,  0.1,  0.2,  0.5,  0.5,  3.0,  0.0,  0.0,  0.0,  0.4, 12.0,& !22 ra WC ra
       &1.1,  1.1,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !23 pb WC pb = NI wh/rc
       &0.1,  0.1,  0.1,  0.2,  0.2,  0.0,  0.0,  0.0,  0.0,  0.5,  0.0,& !24 gc WC gc
       &1.1,  1.1,  3.6,  6.0,  8.0,  6.0,  0.0,  0.0,  0.0,  0.5, 12.0,& !25 dg WC dg = NI wh/rc
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !26 as WC as
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !27 cw WC cw = as
       &0.1,  0.1,  0.1,  0.2,  0.2,  0.0,  0.0,  0.0,  0.0,  0.5,  0.0,& !28 wo WC wo
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !29 pl WC bc = as
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6,& !30 wi WC wi = as
       &0.7,  0.7,  1.6,  4.0,  4.0,  0.0,  0.0,  0.0,  0.0,  0.3, 12.0,& !31 os NI ot
       &0.1,  0.4,  5.0,  2.2,  2.3,  0.0,  0.0,  0.0,  0.0,  0.8,  5.6/ !32 oh use as

  !     DOMINANT SPECIES FOR EACH (OPTIONAL) VEGETATION CODE.
  !     DERIVED FROM R6 VEG CODES AND EC **HABTYP**

  data COVINI_EC(1:50) /&
       &14, 14,  5,  5,  5,  5,  5,  5,  3,  3,&
       &3,  3,  3,  3, 10,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  9,  9,  9,  9/
  data COVINI_EC(51:100) /&
       &9,  9,  9,  9,  9,  9,  8,  9,  9,  9,&
       &9,  9,  9,  9,  9,  9,  9,  9,  9,  9,&
       &9,  9,  4,  4,  4,  4,  4,  4,  4,  4,&
       &4,  4, 11, 11, 11, 11, 11, 11, 11, 11,&
       &11, 11, 11, 11, 11, 11, 11,  7, 12, 12/
  data COVINI_EC(101:150) /&
       &12, 12, 12, 12, 12, 12, 12, 12, 12, 10,&
       &10, 10, 10, 10,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6/
  data COVINI_EC(151:155) /&
       &6,  6,  6, 26, 26/

  !     MAPDRY -
  !     INDEXING BASED ON ITYPE; ELEMENTS MUST MATCH ONE OF
  !     TYPES FOUND IN **HABTYP**.
  !     0 -> DRY HABITAT
  !     1 -> MESIC HABITAT
  !     2 -> MOIST HABITAT
  !     MAPPING PROVIDED BY TOM DEMEO (ECOLOGIST, USDA FOR SERV,
  !     PNW, PORTLAND) BASED ON WILLIAMS ET AL. 1995 (PNW-GTR-360)
  !     WILLIAMS ET AL. 1983 (R6-Ecol-132b-1983), WILLIAMS ET AL. 1990
  !     (COLVILLE ASSOCIATIONS) & JOHNSON 1988 (INDICATOR SPECIES/NE
  !     OREGON/SE WASHINGTON); SOME UPDATES BY TERRY LILLYBRIDGE

  data MAPDRY_EC(1:50) /&
       &0, 1, 2, 2, 1, 2, 2, 1, 0, 0,&
       &0, 0, 0, 0, 0, 1, 0, 0, 0, 1,&
       &0, 0, 0, 0, 1, 1, 0, 0, 0, 0,&
       &0, 0, 0, 1, 0, 0, 0, 0, 0, 1,&
       &1, 1, 1, 2, 1, 1, 1, 2, 2, 2/
  data MAPDRY_EC(51:100) /&
       &2, 2, 2, 2, 1, 1, 2, 2, 2, 1,&
       &1, 1, 1, 1, 1, 1, 1, 2, 2, 1,&
       &1, 1, 2, 2, 2, 2, 2, 2, 2, 2,&
       &2, 2, 2, 2, 2, 2, 2, 2, 1, 1,&
       &2, 2, 2, 2, 2, 2, 2, 1, 2, 2/
  data MAPDRY_EC(101:150) /&
       &2, 2, 2, 2, 2, 2, 2, 2, 2, 0,&
       &0, 0, 0, 0, 2, 2, 1, 2, 2, 2,&
       &2, 0, 0, 0, 0, 1, 2, 2, 2, 2,&
       &1, 1, 1, 0, 2, 0, 0, 0, 0, 0,&
       &2, 0, 2, 0, 0, 1, 2, 2, 2, 1/
  data MAPDRY_EC(151:155) /&
       &2, 0, 2, 0, 0/

  ! TT
  real, save :: FULIVE_TT(2,MAXSP_TT), FULIVI_TT(2,MAXSP_TT)
  real, save :: FUINIE_TT(MXFLCL,MAXSP_TT), FUINII_TT(MXFLCL,MAXSP_TT)
  integer*1, save :: COVINI_TT(MXVCODE_TT)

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

  !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER

  !     herbs, shrubs

  data FULIVE_TT /&
       &0.2,   0.1,& !1  WB - use LP
       &0.2,   0.1,& !2  LM - use LP
       &0.2,   0.2,& !3  DF
       &0.04,  0.05,& !4  PM - Ottmar, 2000
       &0.15,   0.2,& !5  BS - use ES
       &0.25,  0.25,& !6  AS - Ottmar, 2000
       &0.2,   0.1,& !7  LP
       &0.15,   0.2,& !8  ES
       &0.15,   0.2,& !9  AF
       &0.2,  0.25,& !10 PP - use CI PP
       &0.04,  0.05,& !11 UJ - Ottmar, 2000
       &0.04,  0.05,& !12 RM - Ottmar, 2000
       &0.20,  0.20,& !13 BI - from SO BM, use CR DF
       &0.2,   0.2,& !14 MM - use IE MM
       &0.25,  0.25,& !15 NC - use aspen Ottmar, 2000
       &0.25,  0.25,& !16 MC - use aspen Ottmar, 2000
       &0.2,   0.1,& !17 OS - use LP
       &0.25,  0.25/ !18 OH - use aspen Ottmar, 2000

  !     INITIAL LIVE FUEL LOADING FOR 'INTIALIZING STANDS WITH 10% COVER

  !     herbs, shrubs

  data FULIVI_TT /&
       &0.4,  1.0,& !1  WB - use LP
       &0.4,  1.0,& !2  LM - use LP
       &0.4,  2.0,& !3  DF
       &0.13, 1.63,& !4  PM - Ottmar, 2000
       &0.3,  2.0,& !5  BS - use ES
       &0.18, 1.32,& !6  AS - Ottmar, 2000
       &0.4,  1.0,& !7  LP
       &0.3,  2.0,& !8  ES
       &0.3,  2.0,& !9  AF
       &0.25, 0.10,& !10 PP - use CI PP
       &0.13, 1.63,& !11 UJ - Ottmar, 2000
       &0.13, 1.63,& !12 RM - Ottmar, 2000
       &0.40, 2.00,& !13 BI - from SO BM, use CR DF
       &0.4,  2.0,& !14 MM - use IE MM
       &0.18, 1.32,& !15 NC - use aspen Ottmar, 2000
       &0.18, 1.32,& !16 MC - use aspen Ottmar, 2000
       &0.4,  1.0,& !17 OS - use LP
       &0.18, 1.32/ !18 OH - use aspen Ottmar, 2000

  !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !     <.25  to1  1-3   3-6 6-12 12-20 20-35 35-50 >50  Lit  Duf

  data FUINIE_TT /&
       &0.9, 0.9, 1.2,  7.0, 8.0,  0.0, 0.0,  0.0, 0.0, 0.6, 15.0,& !1  WB - use LP
       &0.9, 0.9, 1.2,  7.0, 8.0,  0.0, 0.0,  0.0, 0.0, 0.6, 15.0,& !2  LM - use LP
       &0.9, 0.9, 1.6,  3.5, 3.5,  0.0, 0.0,  0.0, 0.0, 0.6, 10.0,& !3  DF
       &0.2, 0.8, 2.3,  1.4, 3.0,  0.0, 0.0,  0.0, 0.0, 0.5,  0.0,& !4  PM - Ottmar, 2000
       &1.1, 1.1, 2.2, 10.0,10.0,  0.0, 0.0,  0.0, 0.0, 0.6, 30.0,& !5  BS - use ES
       &0.2, 0.6, 2.4,  3.6, 5.6,  0.0, 0.0,  0.0, 0.0, 1.4, 16.8,& !6  AS - Ottmar, 2000
       &0.9, 0.9, 1.2,  7.0, 8.0,  0.0, 0.0,  0.0, 0.0, 0.6, 15.0,& !7  LP
       &1.1, 1.1, 2.2, 10.0,10.0,  0.0, 0.0,  0.0, 0.0, 0.6, 30.0,& !8  ES
       &1.1, 1.1, 2.2, 10.0,10.0,  0.0, 0.0,  0.0, 0.0, 0.6, 30.0,& !9  AF
       &0.7, 0.7, 1.6,  2.5, 2.5,  0.0, 0.0,  0.0, 0.0, 1.4,  5.0,& !10 PP - use CI PP
       &0.2, 0.8, 2.3,  1.4, 3.0,  0.0, 0.0,  0.0, 0.0, 0.5,  0.0,& !11 UJ - Ottmar, 2000
       &0.2, 0.8, 2.3,  1.4, 3.0,  0.0, 0.0,  0.0, 0.0, 0.5,  0.0,& !12 RM - Ottmar, 2000
       &0.9, 0.9, 1.6,  3.5, 3.5,  0.0, 0.0,  0.0, 0.0, 0.6, 10.0,& !13 BI - from SO BM, use CR DF
       &0.9, 0.9, 1.6,  3.5, 3.5,  0.0, 0.0,  0.0, 0.0, 0.6, 10.0,& !14 MM - use IE MM
       &0.2, 0.6, 2.4,  3.6, 5.6,  0.0, 0.0,  0.0, 0.0, 1.4, 16.8,& !15 NC - use aspen Ottmar, 2000
       &0.2, 0.6, 2.4,  3.6, 5.6,  0.0, 0.0,  0.0, 0.0, 1.4, 16.8,& !16 MC - use aspen Ottmar, 2000
       &0.9, 0.9, 1.2,  7.0, 8.0,  0.0, 0.0,  0.0, 0.0, 0.6, 15.0,& !17 OS - use LP
       &0.2, 0.6, 2.4,  3.6, 5.6,  0.0, 0.0,  0.0, 0.0, 1.4, 16.8/ !18 OH - use aspen Ottmar, 2000

  !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !     <.25  to1  1-3   3-6 6-12 12-20 20-35 35-50 >50  Lit  Duf

  data FUINII_TT /&
       &0.6, 0.7, 0.8,  2.8, 3.2,  0.0, 0.0,  0.0, 0.0, 0.3,  7.0,& !1  WB - use LP
       &0.6, 0.7, 0.8,  2.8, 3.2,  0.0, 0.0,  0.0, 0.0, 0.3,  7.0,& !2  LM - use LP
       &0.5, 0.5, 1.0,  1.4, 1.4,  0.0, 0.0,  0.0, 0.0, 0.3,  5.0,& !3  DF
       &0.0, 0.1, 0.0,  0.0, 0.0,  0.0, 0.0,  0.0, 0.0, 0.3,  0.0,& !4  PM - Ottmar, 2000
       &0.7, 0.7, 1.6,  4.0, 4.0,  0.0, 0.0,  0.0, 0.0, 0.3, 12.0,& !5  BS - use ES
       &0.1, 0.4, 5.0,  2.2, 2.3,  0.0, 0.0,  0.0, 0.0, 0.8,  5.6,& !6  AS - Ottmar, 2000
       &0.6, 0.7, 0.8,  2.8, 3.2,  0.0, 0.0,  0.0, 0.0, 0.3,  7.0,& !7  LP
       &0.7, 0.7, 1.6,  4.0, 4.0,  0.0, 0.0,  0.0, 0.0, 0.3, 12.0,& !8  ES
       &0.7, 0.7, 1.6,  4.0, 4.0,  0.0, 0.0,  0.0, 0.0, 0.3, 12.0,& !9  AF
       &0.1, 0.1, 0.2,  0.5, 0.5,  0.0, 0.0,  0.0, 0.0, 0.5,  0.8,& !10 PP - use CI PP
       &0.0, 0.1, 0.0,  0.0, 0.0,  0.0, 0.0,  0.0, 0.0, 0.3,  0.0,& !11 UJ - Ottmar, 2000
       &0.0, 0.1, 0.0,  0.0, 0.0,  0.0, 0.0,  0.0, 0.0, 0.3,  0.0,& !12 RM - Ottmar, 2000
       &0.5, 0.5, 1.0,  1.4, 1.4,  0.0, 0.0,  0.0, 0.0, 0.3,  5.0,& !13 BI - from SO BM, use CR DF
       &0.5, 0.5, 1.0,  1.4, 1.4,  0.0, 0.0,  0.0, 0.0, 0.3,  5.0,& !14 MM - use IE MM
       &0.1, 0.4, 5.0,  2.2, 2.3,  0.0, 0.0,  0.0, 0.0, 0.8,  5.6,& !15 NC - use aspen Ottmar, 2000
       &0.1, 0.4, 5.0,  2.2, 2.3,  0.0, 0.0,  0.0, 0.0, 0.8,  5.6,& !16 MC - use aspen Ottmar, 2000
       &0.6, 0.7, 0.8,  2.8, 3.2,  0.0, 0.0,  0.0, 0.0, 0.3,  7.0,& !17 OS - use LP
       &0.1, 0.4, 5.0,  2.2, 2.3,  0.0, 0.0,  0.0, 0.0, 0.8,  5.6/ !18 OH - use aspen Ottmar, 2000

  !     DOMINANT SPECIES FOR EACH (OPTIONAL) VEGETATION CODE.
  !     DERIVED FROM VEG CODES IN R4HABT ARRAY IN **HABTYP**
  !     THIS IS SIMILAR TO THE MAPPING USED BY UT-FFE

  data COVINI_TT(1:50) /&
       &2,  2,  2,  2,  2,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  2,  0,  0,  0,&
       &0,  3,  0,  8,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  0,  0,  7,  7,  7,  7,&
       &0,  0,  0,  0,  0,  0,  0,  3,  3,  3/
  data COVINI_TT(51:100) /&
       &3,  0,  0,  9,  9,  9,  0,  0,  0,  0,&
       &0,  0,  0,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6/
  data COVINI_TT(101:150) /&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  3,  3,  3,&
       &3,  6,  6,  6,  6,  6,  6,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0/
  data COVINI_TT(151:200) /&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  9,  0/
  data COVINI_TT(201:250) /&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0/
  data COVINI_TT(251:300) /&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  2,  2,  2,  2,  0,  0,  0,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3/
  data COVINI_TT(301:350) /&
       &3,  3,  3,  3,  3,  3,  0,  8,  8,  8,&
       &8,  8,  8,  8,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  9,  8,  9,  9,  9,  9,&
       &9,  9,  9,  9,  9,  9,  9,  9,  9,  9/
  data COVINI_TT(351:363) /&
       &9,  9,  9,  9,  9,  9,  0,  0,  0,  7,&
       &7,  7,  7/

  ! UT
  real, save :: FULIVE_UT(2,MAXSP_UT), FULIVI_UT(2,MAXSP_UT)
  real, save :: FUINIE_UT(MXFLCL,MAXSP_UT), FUINII_UT(MXFLCL,MAXSP_UT)
  integer*2, save :: COVINI_UT(MXVCODE_UT)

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

  ! NOTE: THE SO VARIANT DOESN'T HAVE FUEL LOADINGS LIKE THESE, SO FOR THOSE
  !       TWO SPECIES I LOOKED AT WHAT SURROGATES OTHER VARIANTS ARE USING
  !       AND CHOSE UT ASPEN FOR MTN MAH; AND UT DF FOR BIGLEAF MAPLE; THESE
  !       MAY NEED TO BE CHANGED.  GED 11/30/09

  !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER

  !                  herbs, shrubs

  data FULIVE_UT /&
       &0.20,  0.10,& !1  whitebark pine - use LP
       &0.20,  0.10,& !2  limber pine - use LP
       &0.20,  0.20,& !3  Douglas-fir
       &0.15,  0.10,& !4  white fir / grand fir
       &0.15,  0.20,& !5  blue spruce - use ES
       &0.25,  0.25,& !6  quaking aspen - Ottmar, 2000
       &0.20,  0.10,& !7  lodgepole pine
       &0.15,  0.20,& !8  Engelmann spruce
       &0.15,  0.20,& !9  subalpine fir
       &0.20,  0.25,& !10 ponderosa pine
       &0.04,  0.05,& !11 common pinyon - Ottmar, 2000
       &0.04,  0.05,& !12 western juniper - Ottmar, 2000
       &0.23,  0.22,& !13 Gambel oak - Ottmar, 2000
       &0.04,  0.05,& !14 singleleaf pinyon - use UT PI
       &0.04,  0.05,& !15 Rocky Mtn juniper - use UT WJ
       &0.04,  0.05,& !16 Utah juniper - use UT WJ
       &0.04,  0.05,& !17 GB bristlecone pine - use CR BC
       &0.25,  0.25,& !18 narrowleaf cottonwood - use CR NC
       &0.25,  0.25,& !19 Fremont cottonwood - use CR NC
       &0.25,  0.25,& !20 curlleaf mtn-mahogany - use CR AS
       &0.20,  0.20,& !21 bigtooth maple - use CR DF
       &0.25,  0.25,& !22 box elder - use CR NC
       &0.20,  0.10,& !23 other softwoods - use whitebark
       &0.23,  0.22/ !24 other hardwoods - use UT GO

  !     INITIAL LIVE FUEL LOADING FOR 'INTIALIZING STANDS WITH 10% COVER

  !                  herbs, shrubs

  data FULIVI_UT /&
       &0.40, 1.00,& !1  whitebark pine - use LP
       &0.40, 1.00,& !2  limber pine - use LP
       &0.40, 2.00,& !3  Douglas-fir
       &0.30, 2.00,& !4  white fire / grand fir
       &0.30, 2.00,& !5  blue spruce - use ES
       &0.18, 1.32,& !6  quaking aspen - Ottmar, 2000
       &0.40, 1.00,& !7  lodgepole pine
       &0.30, 2.00,& !8  Engelmann spruce
       &0.30, 2.00,& !9  subalpine fir
       &0.25, 0.10,& !10 ponderosa pine
       &0.13, 1.63,& !11 common pinyon - Ottmar, 2000
       &0.13, 1.63,& !12 western juniper - Ottmar, 2000
       &0.55, 0.35,& !13 Gambel oak - Ottmar, 2000
       &0.13, 1.63,& !14 singleleaf pinyon - use UT PI
       &0.13, 1.63,& !15 Rocky Mtn juniper - use UT WJ
       &0.13, 1.63,& !16 Utah juniper - use UT WJ
       &0.13, 1.63,& !17 GB bristlecone pine - use CR BC
       &0.18, 1.32,& !18 narrowleaf cottonwood - use CR NC
       &0.18, 1.32,& !19 Fremont cottonwood - use CR NC
       &0.18, 1.32,& !20 curlleaf mtn-mahogany - use CR AS
       &0.40, 2.00,& !21 bigtooth maple - use CR DF
       &0.18, 1.32,& !22 box elder - use CR NC
       &0.40, 1.00,& !23 other softwoods - use whitebark pine
       &0.55, 0.35/ !24 other hardwoods - use UT GO

  !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !                  <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf

  data FUINIE_UT /&
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !1  whitebark pine - use LP
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !2  limber pine - use LP
       &0.9, 0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !3  Douglas-fir
       &0.7, 0.7, 3.0,  7.0, 7.0, 0.0, 0.0,0.0,0.0,0.6,25.0,& !4  white fire / grand fir
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !5  blue spruce - use ES
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !6  quaking aspen - Ottmar, 2000
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !7  lodgepole pine
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !8  Engelmann spruce
       &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !9  subalpine fir
       &0.7, 0.7, 1.6,  2.5, 2.5, 0.0, 0.0,0.0,0.0,1.4, 5.0,& !10 ponderosa pine
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !11 common pinyon - Ottmar, 2000
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !12 western juniper - Ottmar, 2000
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& !13 Gambel oak - Ottmar, 2000
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !14 singleleaf pinyon - use UT PI
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !15 Rocky Mtn juniper - use UT WJ
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !16 Utah juniper - use UT WJ
       &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !17 GB bristlecone pine - use CR BC
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !18 narrowleaf cottonwood - use CR NC
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !19 Fremont cottonwood - use CR NC
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !20 curlleaf mtn-mahogany - use CR AS
       &0.9, 0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !21 bigtooth maple - use CR DF
       &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !22 box elder - use CR NC
       &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !23 other softwoods - use whitebark pine
       &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0/ !24 other hardwoods - use UT GO

  !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
  !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

  !                  <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf

  data FUINII_UT /&
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !1  whitebark pine - use LP
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !2  limber pine - use LP
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !3  Douglas-fir
       &0.5, 0.5, 2.0,  2.8, 2.8, 0.0, 0.0,0.0,0.0,0.3,12.0,& !4  white fire / grand fir
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !5  blue spruce - use ES
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !6  quaking aspen - Ottmar, 2000
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !7  lodgepole pine
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !8  Engelmann spruce
       &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !9  subalpine fir
       &0.1, 0.1, 0.2,  0.5, 0.5, 0.0, 0.0,0.0,0.0,0.5, 0.8,& !10 ponderosa pine
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !11 common pinyon - Ottmar, 2000
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !12 western juniper - Ottmar, 2000
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& !13 Gambel oak - Ottmar, 2000
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !14 singleleaf pinyon - use UT PI
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !15 Rocky Mtn juniper - use UT WJ
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !16 Utah juniper - use UT WJ
       &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !17 GB bristlecone pine - use CR BC
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !18 narrowleaf cottonwood - use CR NC
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !19 Fremont cottonwood - use CR NC
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !20 curlleaf mtn-mahogany - use CR AS
       &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !21 bigtooth maple - use CR DF
       &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !22 box elder - use CR NC
       &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !23 other softwoods - use whitebark pine
       &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0/ !24 other hardwoods - use UT GO

  !     DOMINANT SPECIES FOR EACH (OPTIONAL) VEGETATION CODE.
  !     DERIVED FROM R4 VEG CODES AND VARIANT **HABTYP**

  data COVINI_UT(1:50) /&
       &2,  2,  2,  2,  2, 10, 10, 10, 10, 10,&
       &10, 10, 10, 10, 10, 10,  2, 10, 10, 10,&
       &10,  3,  5,  8,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  4,  4,  7,  7,  7,  7,&
       &10, 10, 10, 10, 10, 10, 10,  3,  3,  3/
  data COVINI_UT(51:100) /&
       &3,  5,  5,  9,  9,  9,  4,  4,  4,  4,&
       &4,  4,  4,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6/
  data COVINI_UT(101:150) /&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
       &6,  6,  6,  6,  6,  6,  6,  5,  5,  5,&
       &5,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0/
  data COVINI_UT(151:200) /&
       &23, 23, 23, 23, 23, 23, 23, 18, 18, 18,&
       &18, 22, 22,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  9,  0/
  data COVINI_UT(201:250) /&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0, 20,  0,  0,  0,  0,  0,  0,  0,&
       &0, 23, 23, 18, 18,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0/
  data COVINI_UT(251:300) /&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  2,  2,  2,  2, 10, 10, 10,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
       &3,  3,  3,  3,  3,  3,  3,  3,  3,  3/
  data COVINI_UT(301:350) /&
       &3,  3,  3,  3,  3,  3,  5,  8,  8,  8,&
       &8,  8,  8,  8,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  9,  9,  9,  9,  9,  9,&
       &9,  9,  9,  9,  9,  9,  9,  9,  9,  9/
  data COVINI_UT(351:363) /&
       &9,  9,  9,  9,  9,  9,  4,  4,  4,  7,&
       &7,  7,  7/

contains

  subroutine FMCBA_FAMILY (IYR,ISWTCH)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    use DBCHK_MOD, only: DBCHK
    use FMCOM_MOD, only: COVTYP, FMTBA, PERCOV
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !  SINGLE-STAND VERSION

    !  ISWTCH:  =1 if called by SVSTART
    !           =0 if called by any other subroutine (FMMAIN, FMBURN)

    integer :: IYR,ISWTCH
    real    :: TBA(MAXSP)
    logical :: DEBUG

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'FMCBA',5,ICYC)
    if (DEBUG) write(JOSTND,7) ICYC
    7 format(' ENTERING FMCBA CYCLE = ',I2)

    !  ZERO OUT THE CUMULATIVE VARIABLES

    COVTYP = 0
    PERCOV = 0.0

    select case (CFG_VARIANTCD)
    case ('CS')
       !  CS DOES NOT SAVE ITS SPECIES BASAL AREAS IN FMTBA.
       call FUELS_BY_FOREST_TYPE(IYR,ISWTCH,DEBUG,TBA)
    case ('LS','ON')
       call FUELS_BY_FOREST_TYPE(IYR,ISWTCH,DEBUG,FMTBA)
    case ('BM')
       call FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE_BM,FULIVI_BM,FUINIE_BM,FUINII_BM)
    case ('CI')
       call FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE_CI,FULIVI_CI,FUINIE_CI,FUINII_CI)
    case ('CR')
       call FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE_CR,FULIVI_CR,FUINIE_CR,FUINII_CR)
    case ('EC')
       call FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE_EC,FULIVI_EC,FUINIE_EC,FUINII_EC)
    case ('TT')
       call FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE_TT,FULIVI_TT,FUINIE_TT,FUINII_TT)
    case ('UT')
       call FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE_UT,FULIVI_UT,FUINIE_UT,FUINII_UT)
    case default
       call DISPATCH_UNBOUND('FMCBA')
    end select
  end subroutine FMCBA_FAMILY

  subroutine SNGCOE_FAMILY()
    !  ENTRY POINT FOR SETTING SNAGFALL/DECAY PARAMETERS WHEN FFE
    !  IS NOT ACTIVE. CALLED FROM SVSTART. USED ONLY FOR SO.
  end subroutine SNGCOE_FAMILY

  subroutine FUELS_BY_FOREST_TYPE(IYR,ISWTCH,DEBUG,TBA)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use FMSNFT_MOD, only: FMSNFT
    use FMLSFT_MOD, only: FMLSFT
    use FMCOM_MOD, only: COVTYP, FLIVE, OLDCOVTYP, PERCOV
    use PLOT_MOD, only: IFORTP, ISZCL
    use CONTRL_MOD, only: JOSTND, IY
    implicit none

    !     TBA:     THE BASAL AREA IN EACH SPECIES
    !     TOTBA:   THE TOTAL BASAL AREA IN THE STAND
    !     ISIZE:   SIZE CLASS ROW: SAWTIMBER, POLETIMBER, ALL OTHERS

    integer :: IYR,ISWTCH
    logical :: DEBUG
    real    :: TBA(MAXSP)
    real    :: TOTBA,STFUEL(MXFLCL,2)
    integer :: I,ISZ,IFFEFT,FTLIVEFU,FTDEADFU,ISIZE

    TOTBA = 0.0

    !  DETERMINE FFE FOREST TYPE FROM FIA FOR. TYPE AND
    !  LOAD LIVE FUELS AS A FUNCTION OF FOREST TYPE

    if (CFG_VARIANTCD .eq. 'CS') then
       call FMSNFT(IFFEFT)
       select case (IFFEFT)
       case(3,4,5)
          FTLIVEFU = 1 !pines
       case(7)
          FTLIVEFU = 3 !redcedar
       case(6)
          FTLIVEFU = 4 !oak savannah
       case default
          FTLIVEFU = 2 !hardwoods
       end select
       do I = 1,2
          FLIVE(I) = FULIV_CS(I, FTLIVEFU)
       end do
    else
       call FMLSFT(IFFEFT)
       ISIZE = 3
       if (ISZCL.eq.1 .or. ISZCL.eq.2) ISIZE = ISZCL
       select case (IFFEFT)
       case(1,3,4) ! white and red pine, spruce-fir and redcedar
          FTLIVEFU = ISIZE
       case(2) ! jack pine
          FTLIVEFU = 3 + ISIZE
       case default
          FTLIVEFU = 6 + ISIZE
       end select
       do I = 1,2
          FLIVE(I) = FULIV_LS(I, FTLIVEFU)
       end do
    end if

    call FIND_COVER(TBA,TOTBA)
    if (DEBUG) write(JOSTND,*) 'PERCOV = ',PERCOV

    !   IF THERE ARE NO TREES (COVTYP=0) IN CYCLE 1,
    !   SET COVTYP TO A DEFAULT RED OAK (CS) OR RED PINE (LS, ON)
    !   COVER. AFTER THE FIRST CYCLE, USE THE PREVIOUS COVER TYPE
    !   IF NO COVER IS PRESENT.

    if (COVTYP .eq.0) then
       if (IYR .eq. IY(1)) then
          if (CFG_VARIANTCD .eq. 'CS') then
             call DEFAULT_COVER(48,'BASAL AREA','RED OAK')
          else
             call DEFAULT_COVER(3,'BASAL AREA','RED PINE')
          end if
       else
          COVTYP = OLDCOVTYP
       end if
    end if

    OLDCOVTYP = COVTYP

    !  INITIALIZE THE DEAD FUELS ONLY FOR THE FIRST YEAR OF THE SIMULATION

    if (IYR .eq. IY(1)) then

       !  LOAD DEAD FUELS AS A FUNCTION OF FOREST TYPE.

       if (CFG_VARIANTCD .eq. 'CS') then
          select case (IFORTP)
          case(101:168)
             FTDEADFU = 1 !pines
          case(181,402)
             FTDEADFU = 2 !redcedar
          case(401,403:409)
             FTDEADFU = 3 !pine-hardwood
          case(501:520)
             FTDEADFU = 4 !oak-hickory
          case(701:709)
             FTDEADFU = 5 !elm-ash-cottonwood
          case(801:809)
             FTDEADFU = 6 !maple-beech-birch
          case(999)
             FTDEADFU = 7 !nonstocked
          case default
             FTDEADFU = 4 !oak-hickory
          end select
          do ISZ = 1,MXFLCL
             STFUEL(ISZ,2) = FUINI_CS(ISZ,FTDEADFU)
             STFUEL(ISZ,1) = 0
          end do
       else
          select case (IFFEFT)
          case(1) ! white / red pine
             FTDEADFU = ISIZE
          case(2) ! jack pine
             FTDEADFU = 3 + ISIZE
          case(3) ! spruce - fir
             FTDEADFU = 6 + ISIZE
          case(4) ! eastern redcedar
             FTDEADFU = 10
          case(5) ! oak - pine
             FTDEADFU = 10 + ISIZE
          case(6) ! oak - hickory
             FTDEADFU = 13 + ISIZE
          case(7) ! elm - ash - cottonwood
             FTDEADFU = 16 + ISIZE
          case(8) ! maple - beech - birch
             FTDEADFU = 19 + ISIZE
          case(9) ! aspen - birch
             FTDEADFU = 22 + ISIZE
          case(10) ! nonstocked
             FTDEADFU = 26
          end select
          do ISZ = 1,MXFLCL
             STFUEL(ISZ,2) = FUINI_LS(ISZ,FTDEADFU)
             STFUEL(ISZ,1) = 0
          end do
       end if

       call USER_FUELS(IYR,ISWTCH,STFUEL)
       call DIVIDE_FUELS(TBA,TOTBA,STFUEL)
    end if
  end subroutine FUELS_BY_FOREST_TYPE

  subroutine FUELS_BY_COVER_TYPE(IYR,ISWTCH,DEBUG,FULIVE,FULIVI,FUINIE,FUINII)
    use ALGSLP_MOD, only: ALGSLP
    use VARCFG_MOD, only: CFG_VARIANTCD
    use FMCOM_MOD, only: COVTYP, FLIVE, FMTBA, OLDCOVTYP, PERCOV
    use PLOT_MOD, only: ITYPE
    use CONTRL_MOD, only: JOSTND, IY
    implicit none

    !     FUINIE:  The initial fuel loadings for established stands (from JBrown)
    !     FUINII:  The initial fuel loadings for initiating stands (from JBrown)
    !     FULIVE:  The herb/shrub/regen for established stands (from JBrown)
    !     FULIVI:  The herb/shrub/regen for initiating stands (from JBrown)
    !     TOTBA:   The total basal area in the stand (used in the fuels calcs)

    integer :: IYR,ISWTCH
    logical :: DEBUG
    real    :: FULIVE(:,:),FULIVI(:,:),FUINIE(:,:),FUINII(:,:)
    real    :: TOTBA,STFUEL(MXFLCL,2),XCOV(2),YLOAD(2)
    integer :: I,ISZ

    TOTBA = 0.0
    call FIND_COVER(FMTBA,TOTBA)

    !     If there are no trees (COVTYP=0) in cycle 1, use the cover type
    !     of the habitat. After the first cycle, use the previous cover
    !     type if no cover is present.

    if (COVTYP .eq.0) then
       if (IYR .eq. IY(1)) then
          call HABITAT_COVER()
       else
          COVTYP = OLDCOVTYP
       end if
    end if

    OLDCOVTYP = COVTYP

    !     Load live fuels as a function of PERCOV...assume that the initiating
    !     stands correspond to about 10% cover and established are 60% or more.

    XCOV(1) = 10.
    XCOV(2) = 60.
    do I = 1,2
       YLOAD(1) = FULIVI(I,COVTYP)
       YLOAD(2) = FULIVE(I,COVTYP)
       FLIVE(I) = ALGSLP(PERCOV,XCOV,YLOAD,2)
    end do

    if (DEBUG) write(JOSTND,8) COVTYP,PERCOV,FLIVE(1),FLIVE(2)
    8 format(' IN FMCBA, COVTYP=',I3,' PERCOV=',F6.2,' FLIVE(1&2)=',&
         &2F6.3)

    !     Initialize the dead fuels only for the first year of the simulation

    if (IYR .eq. IY(1)) then
       select case (CFG_VARIANTCD)
       case ('BM')
          call ADJUST_DECAY(BMHMC(ITYPE),BMWMD(ITYPE),ISWTCH)
       case ('CI')
          call ADJUST_DECAY_CI(ISWTCH)
       case ('EC')
          call ADJUST_DECAY(ECHMC(ITYPE),ECWMD(ITYPE),ISWTCH)
       end select

       !        Load dead fuels as a function of PERCOV, like the live fuels.

       do ISZ = 1,MXFLCL
          YLOAD(1) = FUINII(ISZ,COVTYP)
          YLOAD(2) = FUINIE(ISZ,COVTYP)
          STFUEL(ISZ,2) = ALGSLP(PERCOV,XCOV,YLOAD,2)
          STFUEL(ISZ,1) = 0
       end do

       call USER_FUELS(IYR,ISWTCH,STFUEL)
       call DIVIDE_FUELS(FMTBA,TOTBA,STFUEL)
    end if
  end subroutine FUELS_BY_COVER_TYPE

  subroutine HABITAT_COVER()
    use VARCFG_MOD, only: CFG_VARIANTCD
    use CICOM_MOD, only: ICINDX
    use FMCOM_MOD, only: COVTYP
    use PLOT_MOD, only: ITYPE, KODFOR
    implicit none

    !     COVER TYPE OF A BARE STAND. USE THE OPTIONAL HABITAT INDEX IF IT IS
    !     VALID. OTHERWISE ISSUE A WARNING AND USE A DEFAULT COVER.

    character(len=*), parameter :: MISSING = 'BASAL AREA AND NO VALID HABITAT INFORMATION:'

    select case (CFG_VARIANTCD)
    case ('BM')
       if (ITYPE .ge.1.and. ITYPE .le. MXVCODE_BM) COVTYP = COVINI_BM(ITYPE)
    case ('CI')
       if (ICINDX .ge.1.and. ICINDX .le. MXVCODE_CI) COVTYP = COVINI_CI(ICINDX)
    case ('CR')
       !  THE MATCH IS BASED ON WHETHER KODFOR SHOWS THAT THE FOREST IS IN
       !  REGION 2 OR 3.
       if (KODFOR/100 .eq.2) then
          if (ITYPE .ge.1.and. ITYPE .le. NR2) COVTYP = COVINI2(ITYPE)
       else if (KODFOR/100 .eq.3) then
          if (ITYPE .ge.1.and. ITYPE .le. NR3) COVTYP = COVINI3(ITYPE)
       end if
    case ('EC')
       if (ITYPE .ge.1.and. ITYPE .le. MXVCODE_EC) COVTYP = COVINI_EC(ITYPE)
    case ('TT')
       if (ITYPE .ge.1.and. ITYPE .le. MXVCODE_TT) COVTYP = COVINI_TT(ITYPE)
    case ('UT')
       if (ITYPE .ge.1.and. ITYPE .le. MXVCODE_UT) COVTYP = COVINI_UT(ITYPE)
    end select

    if (COVTYP .eq.0) then
       select case (CFG_VARIANTCD)
       case ('BM','CI','EC')
          call DEFAULT_COVER(3,MISSING,'DOUGLAS-FIR')
       case ('CR')
          call DEFAULT_COVER(11,MISSING,'LODGEPOLE PINE')
       case ('TT','UT')
          call DEFAULT_COVER(7,MISSING,'LODGEPOLE PINE')
       end select
    end if
  end subroutine HABITAT_COVER

  subroutine ADJUST_DECAY(TEMP,MOIST,ISWTCH)
    use FMCOM_MOD, only: DKR, PRDUFF, SETDECAY, TODUFF
    implicit none

    !     ADJUST THE DOWN WOOD DECAY RATES FOR THE HABITAT.

    !     TEMP:    HOT (1), MODERATE (2) OR COLD (3) HABITAT
    !     MOIST:   WET (1), MESIC (2) OR DRY (3) HABITAT

    integer :: TEMP,MOIST,ISWTCH
    integer :: I,J,K
    real    :: DKRADJ(3,3,3)

    data (((DKRADJ(I,J,K), K = 1,3), J = 1,3), I = 1,3) /&
         &1.7,    2,  1.7, 1.49, 1.91, 1.49,  0.75, 0.85,  0.75,&
         &1.35, 1.85, 1.35,    1,  1.7,    1, 0.875,  1.2, 0.875,&
         &1.21, 1.79, 1.21, 1.14, 1.76, 1.14,  0.75, 0.85,  0.75/

    do I = 1,9
       do J = 1,4
          if (I .le.3) then
             K = 1
          else if (I .le.5) then
             K = 2
          else
             K = 3
          end if
          !       adjust the decay rates only if the user hasn't reset them with FuelDcay
          !       also, adjust the decay rates if smaller wood is decaying more slowly than larger wood.
          !       in this case, bump up the decay rate of the smaller wood to that of the larger wood.
          if ((SETDECAY(I,J) .lt.0) .and. (ISWTCH .ne.1)) then
             DKR(I,J) = DKR(I,J)*DKRADJ(TEMP,MOIST,K)
             if (DKR(I,J) .gt.1.0) DKR(I,J) = 1.0
             TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
          end if
       end do
    end do

    do I = 9,2,-1
       do J = 1,4
          if (((DKR(I,J)-DKR(I-1,J)) .gt.0).and.(ISWTCH.ne.1)) then
             if (SETDECAY(I-1,J) .lt.0) then
                DKR(I-1,J) = DKR(I,J)
                TODUFF(I-1,J) = DKR(I-1,J) * PRDUFF(I-1,J)
             end if
          end if
       end do
    end do
  end subroutine ADJUST_DECAY

  subroutine ADJUST_DECAY_CI(ISWTCH)
    use CICOM_MOD, only: ICINDX
    use FMCOM_MOD, only: DKR, PRDUFF, SETDECAY, TODUFF
    implicit none

    !  MODIFY CWD DECAY RATE BASED ON HABITAT MOISTURE GROUP
    !       0 = DRIER - LOWER RATE
    !       1 = MESIC - UNCHANGED
    !       2 = WETTER - HIGHER RATE

    integer :: ISWTCH
    integer :: I,J
    real    :: DCYMLT

    !  ONLY DO THIS IF DURING THE NORMAL CALL, NOT FROM SVSTART

    if ( ISWTCH .ne.1 ) then
       DCYMLT = 1.0
       select case (MAPDRY_CI(ICINDX))
       case (0)
          DCYMLT = 0.66
       case (1)
          DCYMLT = 1.0
       case (2)
          DCYMLT = 1.33
       end select

       do I = 1,MXFLCL
          do J = 1,4
             if (SETDECAY(I,J) .lt.0) then
                DKR(I,J) = DKR(I,J) * DCYMLT
                if (I .le.10) TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
             end if
          end do
       end do
    end if
  end subroutine ADJUST_DECAY_CI

  subroutine CIPVG(PVG)
    use CICOM_MOD, only: ICINDX
    implicit none

    !  HOOK TO ALLOW THE MAPPVG() ARRAY TO BE READ BY **FMCFMD*

    integer :: PVG
    PVG = MAPPVG(ICINDX)
  end subroutine CIPVG

  subroutine CIS9B(S9B)
    use CICOM_MOD, only: ICINDX
    implicit none

    !  HOOK TO ALLOW THE MAPS9B() ARRAY TO BE READ BY **FMCFMD*

    integer :: S9B
    S9B = MAPS9B(ICINDX)
  end subroutine CIS9B

  subroutine ECMOIST(IMD)
    use PLOT_MOD, only: ITYPE
    implicit none

    !     HOOK TO ALLOW THE MAPDRY() ARRAY TO BE READ BY **FMCFMD**

    integer :: IMD
    IMD = MAPDRY_EC(ITYPE)
  end subroutine ECMOIST

  subroutine FIND_COVER(TBA,TOTBA)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_VARIANTCD
    use FMCOM_MOD, only: COVTYP, CURKIL, FMPROB, PERCOV
    use ARRAYS_MOD, only: CRWDTH, DBH, ISP
    use CONTRL_MOD, only: ITRN
    implicit none

    !     FIND THE BASAL AREA IN EACH SPECIES, THE COVER TYPE AND THE
    !     PERCENT COVER.

    !     BAMOST:  The highest basal area in a single species
    !     CAREA:   The area covered by the crown at its widest point (sqft)
    !     CWIDTH:  The maximum width of the crowns (ft)
    !     TOTCRA:  The sum of the area of the crowns, per acre (sqft)

    real    :: TBA(MAXSP),TOTBA
    real    :: BAMOST,BA1,TOTCRA,CWIDTH,CAREA
    integer :: I,KSP

    if (ITRN.gt.0) then

       !  ZERO OUT THE CUMULATIVE VARIABLES

       BAMOST = 0.0
       TOTCRA = 0.0
       do KSP = 1,CFG_MAXSP
          TBA(KSP) = 0.0
       end do

       !  LOOP THROUGH THE TREE LIST

       do I = 1,ITRN
          if (FMPROB(I) .gt.0.0) then
             KSP = ISP(I)
             if (CFG_VARIANTCD .eq. 'CS') then
                BA1 = 3.14159 * (DBH(I) / 24.0) * (DBH(I) / 24.0)
                TBA(KSP) = TBA(KSP) + BA1 * FMPROB(I)
             else
                TBA(KSP) = TBA(KSP) +&
                     &FMPROB(I) * DBH(I) * DBH(I) * 0.0054542
             end if

             !  CALCULATE THE CROWN WIDTH OF THE TREE AND TOTAL THE AREA
             !  ENCOMPASSED BY ALL TREES

             CWIDTH = CRWDTH(I)
             CAREA = 3.1415927*CWIDTH*CWIDTH/4.0
             TOTCRA = TOTCRA + CAREA*FMPROB(I)
          end if

          !  USE THIS LOOP TO ZERO THIS VARIABLE, FOR LACK OF A BETTER PLACE.

          CURKIL(I) = 0.0
       end do

       !  DETERMINE WHICH SPECIES HAS THE MOST BASAL AREA
       !  -> THAT WILL BE THE COVER TYPE

       do KSP = 1,CFG_MAXSP
          if (TBA(KSP) .gt. BAMOST) then
             BAMOST = TBA(KSP)
             COVTYP = KSP
          end if
          TOTBA = TOTBA + TBA(KSP)
       end do

       !  USE THE CROWN WIDTH INFORMATION TO DETERMINE THE PERCENT COVER
       !  OF THE STAND. USE THE EQUATION SENT BY NICK WHICH ASSUMES THAT
       !  CROWNS ARE RANDOMLY DISTRUBUTED IN THE STAND:

       !  PERCOV = 100*(1-EXP(-TOTAL CROWN AREAS PER ACRE / SQFT IN AN ACRE))

       PERCOV = 100.0 * (1.0 - EXP(-TOTCRA/43560.))
    end if
  end subroutine FIND_COVER

  subroutine DEFAULT_COVER(ICOVER,MISSING,NAME)
    use FMCOM_MOD, only: COVTYP
    use RCDSET_MOD, only: RCDSET
    use CONTRL_MOD, only: JOSTND
    implicit none

    !     WARN THAT THE STAND HAS NO TREES AND SET ITS COVER TYPE.

    integer :: ICOVER
    character(len=*) :: MISSING,NAME

    write (JOSTND,10) MISSING,NAME
    10 format(/1X,'*** FFE MODEL WARNING: NO INITIAL ',A,&
         &/1X,'*** COVER TYPE SET TO ',A,/1X)
    call RCDSET (2,.true.)
    COVTYP = ICOVER
  end subroutine DEFAULT_COVER

  subroutine USER_FUELS(IYR,ISWTCH,STFUEL)
    use FMPHOTOVAL_MOD, only: FMPHOTOVAL
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use RCDSET_MOD, only: RCDSET
    use CONTRL_MOD, only: JOSTND
    implicit none

    !     REPLACE THE INITIAL DEAD FUELS WITH THE LOADINGS OF THE FUEL
    !     KEYWORDS.

    !     STFUEL:  SOFT (1) AND HARD (2) LOADINGS BY SIZE CLASS

    integer :: IYR,ISWTCH
    real    :: STFUEL(MXFLCL,2)
    real    :: PRMS(12),FOTOVAL(MXFLCL),FOTOVALS(9)
    integer :: MYACT(3),I,J,JYR,IACTK,NPRM

    data MYACT / 2521, 2548, 2553 /

    !  CHANGE THE INITIAL FUEL LEVELS BASED ON PHOTO SERIES INFO INPUT

    call OPFIND(1,MYACT(2),J)
    if (J .gt.0) then
       call OPGET(J,2,JYR,IACTK,NPRM,PRMS)
       if ((PRMS(1) .ge.0) .and. (PRMS(2) .ge.0)) then
          call FMPHOTOVAL(NINT(PRMS(1)), NINT(PRMS(2)), FOTOVAL,&
               &FOTOVALS)
          do I = 1, MXFLCL
             if (FOTOVAL(I) .ge.0) STFUEL(I,2) = FOTOVAL(I)
             if (I .le.9) STFUEL(I,1) = FOTOVALS(I)
          end do

          !  IF FOTOVAL(1) IS NEGATIVE, THEN AN INVALID CODE WAS ENTERED.
          !  DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
          !  NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

          if (FOTOVAL(1).ge.0.and. ISWTCH.ne.1) call OPDONE(J,IYR)
       else
          WRITE (JOSTND,"(/1X,'*** FFE MODEL WARNING: INCORRECT ',    &
               &      'PHOTO REFERENCE OR PHOTO CODE ENTERED.  BOTH FIELDS ARE ', &
               &      'REQUIRED.',/1X)")
          call RCDSET (2,.true.)
       end if
    end if

    !  CHANGE THE INITIAL FUEL LEVELS BASED ON INPUT FROM THE USER
    !  FIRST DO FUELHARD (FUELINIT) THEN FUELSOFT

    call OPFIND(1,MYACT(1),J)
    if (J .gt.0) then
       call OPGET(J,12,JYR,IACTK,NPRM,PRMS)
       if (PRMS(2) .ge.0) STFUEL(3,2) = PRMS(2)
       if (PRMS(3) .ge.0) STFUEL(4,2) = PRMS(3)
       if (PRMS(4) .ge.0) STFUEL(5,2) = PRMS(4)
       if (PRMS(5) .ge.0) STFUEL(6,2) = PRMS(5)
       if (PRMS(6) .ge.0) STFUEL(10,2) = PRMS(6)
       if (PRMS(7) .ge.0) STFUEL(11,2) = PRMS(7)
       if (PRMS(8) .ge.0) STFUEL(1,2) = PRMS(8)
       if (PRMS(9) .ge.0) STFUEL(2,2) = PRMS(9)
       if (PRMS(1) .ge.0) then
          if ((PRMS(8) .lt.0) .and. (PRMS(9) .lt.0)) then
             STFUEL(1,2) = PRMS(1) * 0.5
             STFUEL(2,2) = PRMS(1) * 0.5
          end if
          if ((PRMS(8) .lt.0) .and. (PRMS(9) .ge.0)) then
             STFUEL(1,2) = MAX(PRMS(1) - PRMS(9),0.)
          end if
          if ((PRMS(8) .ge.0) .and. (PRMS(9) .lt.0)) then
             STFUEL(2,2) = MAX(PRMS(1) - PRMS(8),0.)
          end if
       end if
       if (PRMS(10) .ge.0) STFUEL(7,2) = PRMS(10)
       if (PRMS(11) .ge.0) STFUEL(8,2) = PRMS(11)
       if (PRMS(12) .ge.0) STFUEL(9,2) = PRMS(12)

       !  DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
       !  NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

       if ( ISWTCH .ne.1 ) call OPDONE(J,IYR)

    end if

    call OPFIND(1,MYACT(3),J)
    if (J .gt.0) then
       call OPGET(J,9,JYR,IACTK,NPRM,PRMS)
       if (PRMS(1) .ge.0) STFUEL(1,1) = PRMS(1)
       if (PRMS(2) .ge.0) STFUEL(2,1) = PRMS(2)
       if (PRMS(3) .ge.0) STFUEL(3,1) = PRMS(3)
       if (PRMS(4) .ge.0) STFUEL(4,1) = PRMS(4)
       if (PRMS(5) .ge.0) STFUEL(5,1) = PRMS(5)
       if (PRMS(6) .ge.0) STFUEL(6,1) = PRMS(6)
       if (PRMS(7) .ge.0) STFUEL(7,1) = PRMS(7)
       if (PRMS(8) .ge.0) STFUEL(8,1) = PRMS(8)
       if (PRMS(9) .ge.0) STFUEL(9,1) = PRMS(9)

       !  DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
       !  NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

       if ( ISWTCH .ne.1 ) call OPDONE(J,IYR)

    end if
  end subroutine USER_FUELS

  subroutine DIVIDE_FUELS(TBA,TOTBA,STFUEL)
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: COVTYP, CWD, DKRCLS
    implicit none

    !  DIVIDE THE FUELS INTO DECAY CLASSES ACCORDING TO THE RELATIVE AMOUNTS
    !  OF BASAL AREA IN THE STAND.

    real    :: TBA(MAXSP),TOTBA,STFUEL(MXFLCL,2)
    real    :: PRCL,ADD
    integer :: ISZ,J,KSP,IDC

    do ISZ = 1,MXFLCL
       if (TOTBA .gt.0.0) then
          do KSP = 1,CFG_MAXSP
             if (TBA(KSP) .gt.0.0) then
                do J = 1,2
                   PRCL = TBA(KSP) / TOTBA
                   IDC = DKRCLS(KSP)
                   ADD = PRCL * STFUEL(ISZ,J)
                   CWD(1,ISZ,J,IDC) = CWD(1,ISZ,J,IDC) + ADD
                end do
             end if
          end do
       else
          IDC = DKRCLS(COVTYP)
          do J = 1,2
             CWD(1,ISZ,J,IDC) = CWD(1,ISZ,J,IDC) + STFUEL(ISZ,J)
          end do
       end if
    end do
  end subroutine DIVIDE_FUELS

end module FMCBA_FAMILY_MOD
