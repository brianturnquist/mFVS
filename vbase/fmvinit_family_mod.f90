!===========================================!
!   Fire and snag initialization by region   !
!===========================================!
! MRG03 provenance, last reconciled upstream c2105365.
!   FMVINIT_AK fire/ak/fmvinit.f AK | fire/ak/fmvinit_ak_mod.f90
!   FMVINIT_BASE fire/base/fmvinit.f OP, PN, WC | fire/base/fmvinit_base_mod.f90
!   FMVINIT_BC canada/fire/bc/fmvinit.f BC | canada/fire/bc/fmvinit_bc_mod.f90
!   FMVINIT_BM fire/bm/fmvinit.f BM | fire/bm/fmvinit_bm_mod.f90
!   FMVINIT_CA fire/ca/fmvinit.f CA, OC | fire/ca/fmvinit_ca_mod.f90
!   FMVINIT_CI fire/ci/fmvinit.f CI | fire/ci/fmvinit_ci_mod.f90
!   FMVINIT_CR fire/cr/fmvinit.f CR | fire/cr/fmvinit_cr_mod.f90
!   FMVINIT_CS fire/cs/fmvinit.f CS | fire/cs/fmvinit_cs_mod.f90
!   FMVINIT_EC fire/ec/fmvinit.f EC | fire/ec/fmvinit_ec_mod.f90
!   FMVINIT_EM fire/em/fmvinit.f EM | fire/em/fmvinit_em_mod.f90
!   FMVINIT_IE fire/ie/fmvinit.f IE | fire/ie/fmvinit_ie_mod.f90
!   FMVINIT_KT fire/kt/fmvinit.f KT | fire/kt/fmvinit_kt_mod.f90
!   FMVINIT_LS fire/ls/fmvinit.f LS, ON | fire/ls/fmvinit_ls_mod.f90
!   FMVINIT_NC fire/nc/fmvinit.f NC | fire/nc/fmvinit_nc_mod.f90
!   FMVINIT_NE fire/ne/fmvinit.f NE | fire/ne/fmvinit_ne_mod.f90
!   FMVINIT_SN fire/sn/fmvinit.f SN | fire/sn/fmvinit_sn_mod.f90
!   FMVINIT_TT fire/tt/fmvinit.f TT | fire/tt/fmvinit_tt_mod.f90
!   FMVINIT_UT fire/ut/fmvinit.f UT | fire/ut/fmvinit_ut_mod.f90
!   FMVINIT_WS fire/ws/fmvinit.f WS | fire/ws/fmvinit_ws_mod.f90
!
! Initialize the fire model's coefficients from native species tables.
! Stand and species settings stay separate so donor configurations can
! replace individual rows without changing the receiving stand settings.
module FMVINIT_SHARED_MOD
  use FMSPECIES_MOD, only: FIRE_SPECIES_ROW, STORE_FIRE_SPECIES_ROW
  use NATIVE_EXTENTS_MOD, only: &
       &MAXSP_AK, MAXSP_BC, MAXSP_BM, MAXSP_CA, MAXSP_CI, MAXSP_CR, MAXSP_CS, MAXSP_EC, &
       &MAXSP_EM, MAXSP_IE, MAXSP_KT, MAXSP_LS, MAXSP_NC, MAXSP_NE, MAXSP_OC, MAXSP_ON, &
       &MAXSP_OP, MAXSP_PN, MAXSP_SN, MAXSP_TT, MAXSP_UT, MAXSP_WC, MAXSP_WS
  implicit none
  private

  public :: FMVINIT_SHARED
  public :: FMVINIT_AK_SPECIES, FMVINIT_BC_SPECIES, FMVINIT_BM_SPECIES, FMVINIT_CI_SPECIES
  public :: FMVINIT_CR_SPECIES, FMVINIT_EC_SPECIES, FMVINIT_EM_SPECIES, FMVINIT_IE_SPECIES
  public :: FMVINIT_KT_SPECIES, FMVINIT_NC_SPECIES, FMVINIT_TT_SPECIES, FMVINIT_UT_SPECIES
  public :: FMVINIT_WS_SPECIES

  ! The litter/duff arrays have 11 size classes and four decay classes.
  ! DKR holds the source rates before the regional decay adjustment.
  type :: FIRE_STAND_DEFAULTS
    logical :: LVWEST
    real :: CANCLS(4),CORFAC(4),SNPRCL(6),LOWDBH(7)
    real :: PREWND(2),POTEMP(2),DKR(11,4)
    integer :: SCALED_SIZE_CLASSES
    real :: PRDUFF,NZERO,LIMBRK,HTXSFT,HTR1,HTR2
    logical :: HTR_BEFORE_SPECIES,RESET_PSOFT
    real :: PBSCOR,PBSOFT,PBSMAL,PBSIZE,PBTIME
    integer :: OLDICT,IDRYB,IDRYE
    real :: SLCRIT
    logical :: RESET_SECOND_COVER,SET_CROWN_CRITERION,SET_CFIM
  end type FIRE_STAND_DEFAULTS

  ! Stand defaults from fire/ak/fmvinit_ak_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_AK = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20.0, 6.0], [real :: 70.0, 70.0], &
       &reshape([real :: &
       &0.052, 0.052, 0.052, 0.012, 0.012, 0.009, 0.009, 0.009, 0.009, 0.35, 0.002, &
       &0.061, 0.061, 0.061, 0.025, 0.025, 0.018, 0.018, 0.018, 0.018, 0.4, 0.002, &
       &0.073, 0.073, 0.073, 0.041, 0.041, 0.031, 0.031, 0.031, 0.031, 0.45, 0.003, &
       &0.098, 0.098, 0.098, 0.077, 0.077, 0.058, 0.058, 0.058, 0.058, 0.5, 0.003],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.02, 0.02, &
       &.false., .false., &
       &0.0, 0.0, 0.0, 12.0, 7.0, &
       &3, 0, 0, 10.0, &
       &.true., .true., .false.)

  ! Stand defaults from canada/fire/bc/fmvinit_bc_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_BC = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.12, 0.12, 0.09, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.355, 0.0033, &
       &0.12, 0.12, 0.09, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.355, 0.0033, &
       &0.12, 0.12, 0.09, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.355, 0.0033, &
       &0.12, 0.12, 0.09, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.355, 0.0033],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.0228, 0.01, &
       &.true., .false., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .true.)

  ! Stand defaults from fire/bm/fmvinit_bm_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_BM = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.076, 0.076, 0.076, 0.019, 0.019, 0.019, 0.019, 0.019, 0.019, 0.65, 0.002, &
       &0.081, 0.081, 0.081, 0.025, 0.025, 0.025, 0.025, 0.025, 0.025, 0.65, 0.002, &
       &0.090, 0.090, 0.090, 0.033, 0.033, 0.033, 0.033, 0.033, 0.033, 0.65, 0.002, &
       &0.113, 0.113, 0.113, 0.058, 0.058, 0.058, 0.058, 0.058, 0.058, 0.65, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 1.0, 0.03406, 0.01, &
       &.false., .false., &
       &0.0, 0.0, 0.0, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/ca/fmvinit_ca_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_CA = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &-1., -1., -1., -1., -1., -1., -1., -1., -1., -1., -1., &
       &-1., -1., -1., -1., -1., -1., -1., -1., -1., -1., -1., &
       &-1., -1., -1., -1., -1., -1., -1., -1., -1., -1., -1., &
       &-1., -1., -1., -1., -1., -1., -1., -1., -1., -1., -1.],[11,4]), &
       &0, -1., 0.01, 0.01, 10.0, 0.03406, 0.01, &
       &.true., .true., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .true., .false.)

  ! Stand defaults from fire/ci/fmvinit_ci_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_CI = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.0228, 0.01, &
       &.true., .false., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/cr/fmvinit_cr_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_CR = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002],[11,4]), &
       &11, 0.02, 0.01, 0.01, 10.0, 0.0228, 0.01, &
       &.true., .false., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &6, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/cs/fmvinit_cs_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_CS = FIRE_STAND_DEFAULTS( &
       &.FALSE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 8.], [real :: 70., 60.], &
       &reshape([real :: &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002, &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002, &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002, &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.01, 0.01, &
       &.true., .true., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/ec/fmvinit_ec_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_EC = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.076, 0.076, 0.076, 0.019, 0.019, 0.019, 0.019, 0.019, 0.019, 0.50, 0.002, &
       &0.081, 0.081, 0.081, 0.025, 0.025, 0.025, 0.025, 0.025, 0.025, 0.50, 0.002, &
       &0.090, 0.090, 0.090, 0.033, 0.033, 0.033, 0.033, 0.033, 0.033, 0.50, 0.002, &
       &0.113, 0.113, 0.113, 0.058, 0.058, 0.058, 0.058, 0.058, 0.058, 0.50, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 1.0, 0.0228, 0.01, &
       &.true., .false., &
       &0.0, 0.0, 0.0, 12.0, 7.0, &
       &1, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/em/fmvinit_em_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_EM = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, .5, .002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, .5, .002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, .5, .002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, .5, .002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.0228, 0.01, &
       &.true., .false., &
       &0.0, 1.0, 0.9, 10.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/ls/fmvinit_ls_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_LS = FIRE_STAND_DEFAULTS( &
       &.FALSE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 25., 15.], [real :: 80., 50.], &
       &reshape([real :: &
       &0.11, 0.11, 0.09, 0.06, 0.06, 0.02, 0.02, 0.02, 0.02, 0.31, 0.002, &
       &0.11, 0.11, 0.09, 0.06, 0.06, 0.02, 0.02, 0.02, 0.02, 0.31, 0.002, &
       &0.11, 0.11, 0.09, 0.06, 0.06, 0.02, 0.02, 0.02, 0.02, 0.31, 0.002, &
       &0.11, 0.11, 0.09, 0.06, 0.06, 0.02, 0.02, 0.02, 0.02, 0.31, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.1, 0.01, &
       &.true., .true., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &3, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/nc/fmvinit_nc_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_NC = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.025, 0.025, 0.025, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.5, 0.002, &
       &0.025, 0.025, 0.025, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.5, 0.002, &
       &0.025, 0.025, 0.025, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.5, 0.002, &
       &0.025, 0.025, 0.025, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.0125, 0.5, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 10.0, 0.03406, 0.01, &
       &.false., .false., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .true., .false.)

  ! Stand defaults from fire/ne/fmvinit_ne_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_NE = FIRE_STAND_DEFAULTS( &
       &.FALSE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 25., 15.], [real :: 80., 50.], &
       &reshape([real :: &
       &0.19, 0.19, 0.11, 0.07, 0.03, 0.03, 0.03, 0.03, 0.03, 0.40, 0.002, &
       &0.19, 0.19, 0.11, 0.07, 0.03, 0.03, 0.03, 0.03, 0.03, 0.40, 0.002, &
       &0.19, 0.19, 0.11, 0.07, 0.03, 0.03, 0.03, 0.03, 0.03, 0.40, 0.002, &
       &0.19, 0.19, 0.11, 0.07, 0.03, 0.03, 0.03, 0.03, 0.03, 0.40, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.015, 0.01, &
       &.true., .true., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/base/fmvinit_base_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_BASE = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20.0, 6.0], [real :: 70.0, 70.0], &
       &reshape([real :: &
       &0.069, 0.069, 0.069, 0.012, 0.012, 0.012, 0.012, 0.012, 0.012, 0.5, 0.002, &
       &0.081, 0.081, 0.081, 0.025, 0.025, 0.025, 0.025, 0.025, 0.025, 0.5, 0.002, &
       &0.097, 0.097, 0.097, 0.041, 0.041, 0.041, 0.041, 0.041, 0.041, 0.5, 0.002, &
       &0.131, 0.131, 0.131, 0.077, 0.077, 0.077, 0.077, 0.077, 0.077, 0.5, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 1.0, 0.03406, 0.01, &
       &.true., .true., &
       &0.0, 0.0, 0.0, 12.0, 7.0, &
       &2, 0, 0, 10.0, &
       &.true., .true., .false.)

  ! Stand defaults from fire/sn/fmvinit_sn_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_SN = FIRE_STAND_DEFAULTS( &
       &.FALSE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 8.], [real :: 70., 60.], &
       &reshape([real :: &
       &0.11, 0.11, 0.11, 0.11, 0.11, 0.11, 0.11, 0.11, 0.11, 0.65, 0.002, &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002, &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002, &
       &0.11, 0.11, 0.09, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.65, 0.002],[11,4]), &
       &0, 0.02, 0.01, 0.01, 2.0, 0.01, 0.01, &
       &.true., .true., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &0, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! Stand defaults from fire/tt/fmvinit_tt_mod.f90.
  type(FIRE_STAND_DEFAULTS), parameter :: STAND_TT = FIRE_STAND_DEFAULTS( &
       &.TRUE., &
       &[real :: 5.0, 17.5, 37.5, 75.0], [real :: 0.5, 0.3, 0.2, 0.1], &
       &[real :: 0, 12, 18, 24, 30, 36], [real :: 0.0, 5.0, 10.0, 20.0, 30.0, 40.0, 50.0], &
       &[real :: 20., 6.], [real :: 70., 70.], &
       &reshape([real :: &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002, &
       &0.12, 0.12, 0.09, 0.015, 0.015, 0.015, 0.015, 0.015, 0.015, 0.5, 0.002],[11,4]), &
       &9, 0.02, 0.01, 0.01, 2.0, 0.0228, 0.01, &
       &.true., .false., &
       &0.0, 1.0, 0.9, 12.0, 7.0, &
       &6, 0, 0, 10.0, &
       &.false., .false., .false.)

  ! AK native species rows from fire/ak/fmvinit_ak_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_AK(MAXSP_AK) = [ &
       ! pacific silver fir (ORIGINAL)
       &FIRE_SPECIES_ROW(24.9, 7.0, [real :: 2, 5, 5, 15, 50, 50], 3, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! subalpine fir (ORIGINAL)
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2, 5, 5, 15, 50, 50], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! Alaska-cedar (ORIGINAL)
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 5, 15, 15, 30, 55, 55], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 3
       ! tamarack (subalpine larch in PN)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1, 5, 5, 15, 50, 50], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! white spruce (ORIGINAL) Lutz's spruce black spruce other softwoods (ORIGINAL)
       &FIRE_SPECIES_ROW(23.1, 6.0, [real :: 2, 5, 5, 10, 50, 50], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       &FIRE_SPECIES_ROW(23.1, 6.0, [real :: 2, 5, 5, 10, 50, 50], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       &FIRE_SPECIES_ROW(23.1, 6.0, [real :: 2, 5, 5, 10, 50, 50], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! sitka spruce (ORIGINAL)
       &FIRE_SPECIES_ROW(20.6, 5.0, [real :: 2, 5, 5, 15, 50, 50], 2, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! lodgepole pine (ORIGINAL)
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2, 5, 5, 15, 50, 50], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! western redcedar (ORIGINAL)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 5, 15, 15, 30, 55, 55], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 10
       ! western hemlock (ORIGINAL)
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 1, 5, 5, 15, 50, 50], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! mountain hemlock (ORIGINAL)
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 1, 5, 5, 15, 50, 50], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! white spruce (ORIGINAL) Lutz's spruce black spruce other softwoods (ORIGINAL)
       &FIRE_SPECIES_ROW(23.1, 6.0, [real :: 2, 5, 5, 10, 50, 50], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! alder species red alder (ORIGINAL)
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! paper birch (paper birch in PN) Alaska birch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! balsam poplar black cottonwood (ORIGINAL) other hardwoods (ORIGINAL)
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! quaking aspen (quaking aspen in PN)
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! balsam poplar black cottonwood (ORIGINAL) other hardwoods (ORIGINAL)
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! willow species (willow in PN) Scouler's willow
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! balsam poplar black cottonwood (ORIGINAL) other hardwoods (ORIGINAL)
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1, 10, 15, 15, 50, 50], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 23

  ! BC native species rows from canada/fire/bc/fmvinit_bc_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_BC(MAXSP_BC) = [ &
       ! WESTERN WHITE PINE (USES PP FOR MOST WP ATTRIBUTES)
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 1
       ! WESTERN LARCH (USES SIMILARITY TO PP FOR SOME WL ATTRIBUTES)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 2
       ! DOUGLAS-FIR
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 3
       ! GRAND FIR
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 4
       ! WESTERN HEMLOCK
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 5
       ! WESTERN REDCEDAR (USES DF FOR SOME RC ATTRIBUTES)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 6
       ! LODGEPOLE PINE
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 7
       ! ENGELMANN SPRUCE
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 8
       ! SUBALPINE FIR
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 9
       ! PONDEROSA PINE
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! PAPER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! OTHER SOFTWOODS (USE DOUGLAS-FIR)
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 14
       ! OTHER HARDWOODS (USE BIRCH)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 15

  ! BM native species rows from fire/bm/fmvinit_bm_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_BM(MAXSP_BM) = [ &
       ! WESTERN WHITE PINE (1 = WP) (uses PP for some WP attributes)
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 75.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! WESTERN LARCH (2 = WL) (uses similarity to PP for some WL attributes)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! DOUGLAS-FIR (3 = DF) / west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 75.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! GRAND FIR (4 = GF)
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 60.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! MOUNTAIN HEMLOCK (5 = MH) (mostly from western hemlock)
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 70.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! WESTERN JUNIPER (6 = WJ) -- USE SO WJ
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 3.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! LODGEPOLE PINE (7 = LP)
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! ENGELMANN SPRUCE (8 = ES)
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 75.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! SUBALPINE FIR (9 = AF)
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 60.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! PONDEROSA PINE (10 = PP)
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 80.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! WHITEBARK PINE (11 = WB) USE SO WB VALUES / from white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! LIMBER PINE (12 = LM) USE SO WB VALUES / from white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! PACIFIC YEW (13 = PY) USE SO PY VALUES / baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! ALASKA CEDAR (14 = YC) USE WC YC VALUES
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! QUAKING ASPEN (15 = AS) USE SO AS VALUES
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 3.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! BLACK COTTONWOOD (16 = CW) USE SO CW VALUES
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 3.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! OTHER SOFTWOODS (17 = OS) (USE BM PONDEROSA PINE)
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 80.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! OTHER HARDWOODS (18 = OH) USE SO OH VALUES
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 3.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 18

  ! CA native species rows from fire/ca/fmvinit_ca_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_CA(MAXSP_CA) = [ &
       ! Port Orford cedar (borrows from western redcedar)
       &FIRE_SPECIES_ROW(24.3, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 1
       ! incense-cedar
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 2
       ! western redcedar (uses DF for some RC attributes)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 3
       ! white fir (CA); grand fir in OC (uses SO California grand fir settings)
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 4
       ! California red fir, Shasta red fir
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 5
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 6
       ! Douglas-fir / interior west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 7
       ! western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 8
       ! mountain hemlock
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 9
       ! pines: whitebark (10), knobcone (11), lodgepole (12), Coulter (13), limber (14), Jeffrey (15), sugar (16),
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 10
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 11
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 12
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 13
       ! pines: whitebark (10), knobcone (11), lodgepole (12), Coulter (13), limber (14), Jeffrey (15), sugar (16),
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 14
       ! sugar
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 15
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 16
       ! pines: whitebark (10), knobcone (11), lodgepole (12), Coulter (13), limber (14), Jeffrey (15), sugar (16),
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 17
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 18
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 19
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 20
       ! western juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 21
       ! Brewer spruce / Engelmann
       &FIRE_SPECIES_ROW(20.6, 8.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 22
       ! giant sequoia and coast redwood / use redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 23
       ! Pacific yew / use baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 24
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 25
       ! blue oak (28), Engelmann oak (29), Oregon white oak (30), California black oak (31), valley white oak
       ! (32), interior live oak (33), other hardwoods (49) / live oak
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 26
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 27
       ! oak (32), interior live oak (33), other hardwoods (49) / white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 28
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 29
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 30
       ! black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 31
       ! oak (32), interior live oak (33), other hardwoods (49) / white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 32
       ! blue oak (28), Engelmann oak (29), Oregon white oak (30), California black oak (31), valley white oak
       ! (32), interior live oak (33), other hardwoods (49) / live oak
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 33
       ! bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 34
       ! California buckeye / use white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 35
       ! red alder
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 36
       ! Pacific madrone (37) / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 37
       ! Golden chinkapin (38), tanoak (42) / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 38
       ! Pacific dogwood / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 39
       ! Oregon ash
       &FIRE_SPECIES_ROW(31.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 40
       ! walnut
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 41
       ! Golden chinkapin (38), tanoak (42) / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 42
       ! California sycamore / American sycamore
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 43
       ! quaking aspen
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 44
       ! black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 45
       ! willow / black willow
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 46
       ! California nutmeg / hickory-nutmeg
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 47
       ! California laurel / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 48
       ! black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 49
       ! giant sequoia and coast redwood / use redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0)] ! 50

  ! CI native species rows from fire/ci/fmvinit_ci_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_CI(MAXSP_CI) = [ &
       ! 1=WP, western white pine (NI uses PP for most WP attributes)
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.4, 0.4, 0.4, 0.4], 0.0), & ! 1
       ! 2=WL, western larch (NI)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 150.0, 1.1, 1.0, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 2
       ! 3=DF, Douglas-fir (NI) / north DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 75.0, 1.1, 0.9, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! 4=GF, grand fir
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.5, 1.5, 1.5, 1.5], 0.0), & ! 4
       ! 5=WH, western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 5
       ! 6=RC, western redcedar
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 300.0, 0.9, 0.3, [real :: 0.3, 0.3, 0.3, 0.3], 0.0), & ! 6
       ! 7=LP, lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 35.0, 0.9, 1.6, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 7
       ! 8=ES, Engelmann spruce special handling of FALLX(8) in **FMSNAG**
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 1.2, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 8
       ! 9=AF, subalpine fir
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 0.8, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 9
       ! 10=PP, ponderosa pine (NI)
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 10
       ! 11=WB, whitebark pine 16=LM, limber pine / w. white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 0.41, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 11
       ! 12=PY, Pacific yew / bald cypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! 13=AS, quaking aspen
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 13
       ! 14=WJ, western juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 14
       ! 15=MC, curlleaf mtn-mahogany
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! 11=WB, whitebark pine 16=LM, limber pine / w. white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 0.41, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 16
       ! 17=CW, black cottonwood 19=OH, other hardwoods / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 17
       ! 18=OS, other softwoods (mountain hemlock (snag params from EC-PSF))
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 30.0, 0.9, 0.9, [real :: 1.5, 1.5, 1.5, 1.5], 0.0), & ! 18
       ! 17=CW, black cottonwood 19=OH, other hardwoods / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.001, 0.001, 0.001, 0.001], 0.0)] ! 19

  ! CR native species rows from fire/cr/fmvinit_cr_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_CR(MAXSP_CR) = [ &
       ! subalpine fir & corkbark fir
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 1
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 2
       ! Douglas-fir / DF-south in Wood Handbook
       &FIRE_SPECIES_ROW(26.8, 5.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.1, 1.0, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 3
       ! grand fir, white fir
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 4
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 5
       ! mountain hemlock
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 6
       ! western redcedar (from NI, which uses DF for some RC attributes)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 7
       ! western larch (from NI, which uses similarity to PP for some WL attributes)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 150.0, 1.1, 0.9, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 8
       ! bristlecone pine (based on LP)
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 4, .TRUE., &
       &                 999.0, 0.9, 0.001, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 9
       ! whitebark & limber pine / use white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 10
       ! lodgepole pine & 'other' softwoods
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 11
       ! pinyon pine, singleleaf pinyon, border pinyon, Arizona pinyon
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 12
       ! ponderosa pine, chihuahua pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 13
       ! whitebark & limber pine / use white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 14
       ! southwestern white pine
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 15
       ! Utah juniper, alligator juniper, Rocky Mtn juniper, oneseed juniper Eastern redcedar
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 16
       ! Blue, Engelmann & white spruce
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 17
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 18
       &FIRE_SPECIES_ROW(23.1, 6.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 19
       ! quaking aspen, paper birch narrowleaf cottonwood, plains cottonwood other hardwoods
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 20
       ! narrowleaf cottonwood, plains cottonwood other hardwoods
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 21
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 22
       ! Gambel oak, Arizona white oak, emory oak, bur oak, silverleaf oak
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 23
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 24
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 25
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 26
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 27
       ! quaking aspen, paper birch narrowleaf cottonwood, plains cottonwood other hardwoods
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 28
       ! Utah juniper, alligator juniper, Rocky Mtn juniper, oneseed juniper Eastern redcedar
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 29
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 30
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 31
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 32
       ! pinyon pine, singleleaf pinyon, border pinyon, Arizona pinyon
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 33
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 34
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 35
       ! ponderosa pine, chihuahua pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 36
       ! lodgepole pine & 'other' softwoods
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 37
       ! quaking aspen, paper birch narrowleaf cottonwood, plains cottonwood other hardwoods
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0)] ! 38

  ! CS native species rows from fire/cs/fmvinit_cs_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_CS(MAXSP_CS) = [ &
       ! EASTERN REDCEDAR
       &FIRE_SPECIES_ROW(27.4, 5, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 100.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 1
       ! JUNIPER SPECIES
       &FIRE_SPECIES_ROW(27.4, 5, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 100.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 2
       ! SHORTLEAF PINE
       &FIRE_SPECIES_ROW(29.3, 4, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 3
       ! VIRGINIA PINE
       &FIRE_SPECIES_ROW(28.1, 3, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 4
       ! LOBLOLLY PINE
       &FIRE_SPECIES_ROW(29.3, 3, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 5
       ! OTHER SOFTWOOD SPECIES
       &FIRE_SPECIES_ROW(21.2, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 6
       ! EASTERN WHITE PINE
       &FIRE_SPECIES_ROW(21.2, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 7
       ! BLACK WALNUT
       &FIRE_SPECIES_ROW(31.8, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 8
       ! BUTTERNUT
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 9
       ! TUPELO SPECIES
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 10
       ! SWAMP TUPELO
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 11
       ! WATER TUPELO
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 12
       ! BLACKGUM / BLACK TUPELO
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 13
       ! SELECT HICKORY
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 14
       ! SHAGBARK HICKORY
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 15
       ! SHELLBARK HICKORY
       &FIRE_SPECIES_ROW(38.7, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 16
       ! MOCKERNUT HICKORY
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 17
       ! PIGNUT HICKORY
       &FIRE_SPECIES_ROW(41.2, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 18
       ! HICKORY SPECIES
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 19
       ! WATER HICKORY
       &FIRE_SPECIES_ROW(38.0, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 20
       ! BITTERNUT HICKORY
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 21
       ! PECAN
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 22
       ! BLACK HICKORY
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 23
       ! AMERICAN BEECH
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 24
       ! BLACK ASH
       &FIRE_SPECIES_ROW(28.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 25
       ! PUMPKIN ASH
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 26
       ! BLUE ASH
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 27
       ! EASTERN COTTONWOOD
       &FIRE_SPECIES_ROW(23.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 28
       ! RED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 29
       ! BOXELDER
       &FIRE_SPECIES_ROW(25.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 30
       ! SILVER MAPLE
       &FIRE_SPECIES_ROW(27.4, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 31
       ! BLACK CHERRY
       &FIRE_SPECIES_ROW(29.3, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 32
       ! AMERICAN ELM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 33
       ! SUGARBERRY
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 34
       ! HACKBERRY
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 35
       ! WINGED ELM
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 36
       ! ELM SPECIES
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 37
       ! SIBERIAN ELM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 38
       ! SLIPPERY ELM
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 39
       ! ROCK ELM
       &FIRE_SPECIES_ROW(35.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 40
       ! YELLOW-POPLAR
       &FIRE_SPECIES_ROW(24.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 41
       ! AMERICAN BASSWOOD
       &FIRE_SPECIES_ROW(20.0, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 42
       ! SUGAR MAPLE
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 43
       ! ASH SPECIES
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 44
       ! WHITE ASH
       &FIRE_SPECIES_ROW(34.3, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 45
       ! GREEN ASH
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 46
       ! WHITE OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 47
       ! NORTHERN RED OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 48
       ! SOUTHERN RED OAK
       &FIRE_SPECIES_ROW(32.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 49
       ! BLACK OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 50
       ! SCARLET OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 51
       ! BLACKJACK OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 52
       ! CHINKAPIN OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 53
       ! SWAMP WHITE OAK
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 54
       ! BUR OAK
       &FIRE_SPECIES_ROW(36.2, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 55
       ! SWAMP CHESTNUT OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 56
       ! POST OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 57
       ! DELTA POST OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 58
       ! CHESTNUT OAK
       &FIRE_SPECIES_ROW(35.6, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 59
       ! PIN OAK
       &FIRE_SPECIES_ROW(36.2, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 60
       ! CHERRYBARK OAK
       &FIRE_SPECIES_ROW(38.0, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 61
       ! SHINGLE OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 62
       ! OVERCUP OAK
       &FIRE_SPECIES_ROW(35.6, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 63
       ! WATER OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 64
       ! NUTTALL OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 65
       ! WILLOW OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 66
       ! SHUMARD OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 67
       ! OTHER UPLAND HARDWOODS
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 68
       ! SASSAFRAS
       &FIRE_SPECIES_ROW(26.2, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 69
       ! OHIO BUCKEYE
       &FIRE_SPECIES_ROW(20.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 70
       ! CATALPA
       &FIRE_SPECIES_ROW(23.7, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 71
       ! COMMON PERSIMMON
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 72
       ! HONEYLOCUST
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 73
       ! BALSAM POPLAR
       &FIRE_SPECIES_ROW(19.3, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 74
       ! BIGTOOTH ASPEN
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 75
       ! QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 76
       ! BLACK LOCUST
       &FIRE_SPECIES_ROW(41.2, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 1, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 77
       ! OTHER LOWLAND SPECIES
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 78
       ! SYCAMORE
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 79
       ! BALDCYPRESS
       &FIRE_SPECIES_ROW(26.2, 1, [real :: 1.0, 5.0, 5.0, 10.0, 25.0, 25.0], 3, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 80
       ! RIVER BIRCH
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 81
       ! SWEETGUM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 82
       ! WILLOW SPECIES
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 83
       ! BLACK WILLOW
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 84
       ! NON-COMMERCIAL HARDWOODS
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 85
       ! AMERICAN HORNBEAM
       &FIRE_SPECIES_ROW(36.2, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 86
       ! EASTERN REDBUD
       &FIRE_SPECIES_ROW(36.2, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 87
       ! FLOWERING DOGWOOD
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 88
       ! HAWTHORN SPECIES
       &FIRE_SPECIES_ROW(38.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 89
       ! KENTUCKY COFFEETREE
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 90
       ! OSAGE-ORANGE
       &FIRE_SPECIES_ROW(47.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 1, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 91
       ! CUCUMBERTREE
       &FIRE_SPECIES_ROW(27.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 92
       ! SWEETBAY
       &FIRE_SPECIES_ROW(26.2, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 93
       ! MULBERRY SPECIES
       &FIRE_SPECIES_ROW(36.8, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 1, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 94
       ! EASTERN HOPHORNBEAM
       &FIRE_SPECIES_ROW(39.3, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 95
       ! SOURWOOD
       &FIRE_SPECIES_ROW(31.2, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0)] ! 96

  ! EC native species rows from fire/ec/fmvinit_ec_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_EC(MAXSP_EC) = [ &
       ! white pine (NI)
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! western larch (NI)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! Douglas-fir (NI) / west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 75.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! Pacific silver fir (based in part on GF-NI)
       &FIRE_SPECIES_ROW(24.9, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! western redcedar (NI)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! grand fir (NI)
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! lodgepole pine (NI)
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 35.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! Engelmann spruce (NI)
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! subalpine fir (NI)
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 40.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! ponderosa pine (NI)
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! western hemlock; from WC
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! mountain hemlock; from SO via WC
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! Pacific yew; from CA via WC / baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! whitebark pine; from CA via WC / white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! noble fir; DF from SO, via WC
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! white fir; use WC grand fir
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! subalpine larch; WL from EC, via WC / western larch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! Alaska cedar; RC from EC, via WC
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! western juniper; from SO via WC
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! bigleaf maple; from CA via WC
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! vine maple; use bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! red alder; from CA via WC
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! paper birch; from WC
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 23
       ! golden chinkapin; from CA via WC
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 24
       ! Pacific dogwood; from CA via WC / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 25
       ! quaking aspen; from CA via WC
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 26
       ! black cottonwood; from CA via WC
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 27
       ! Oregon white oak; from CA via WC / Or white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 28
       ! cherry and plum species; BC from WC / black cherry
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 29
       ! willow species; from CA via WC
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 30
       ! other softwoods (HM - based in part on PP-NI)
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 31
       ! other hardwoods; use aspen
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 32

  ! EM native species rows from fire/em/fmvinit_em_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_EM(MAXSP_EM) = [ &
       ! WHITEBARK PINE / uses IE white pine
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 1
       ! WESTERN LARCH (USES SIMILARITY TO PP FOR SOME WL ATTRIBUTES)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 2
       ! DOUGLAS-FIR / use DF north; Wood Handbook
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 3
       ! LIMBER PINE -- USE IE LIMBER PINE / w. white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! SUBALPINE LARCH -- USE IE SUBALPINE LARCH / subalpine fir
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! ROCKY MOUNTAIN JUNIPER -- USE IE ROCKY MTN JUNIPER
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! LODGEPOLE PINE
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 7
       ! ENGELMANN SPRUCE
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 8
       ! SUBALPINE FIR
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 9
       ! PONDEROSA PINE
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! GREEN ASH -- USE IE COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! QUAKING ASPEN -- USE IE QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! BLACK COTTONWOOD -- USE IE COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! BALSAM POPLAR -- USE IE COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! PLAINS COTTONWOOD -- USE IE COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! NARROWLEAF COTTONWOOD -- USE IE COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! PAPER BIRCH -- USE IE PAPER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! OTHER SOFTWOODS
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! OTHER HARDWOODS -- USE IE COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 19

  ! IE native species rows from fire/ie/fmvinit_ie_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_IE(MAXSP_IE) = [ &
       ! WESTERN WHITE PINE (USES PP FOR MOST WP ATTRIBUTES)
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 1
       ! WESTERN LARCH (USES SIMILARITY TO PP FOR SOME WL ATTRIBUTES)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 2
       ! DOUGLAS-FIR
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 3
       ! GRAND FIR
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 4
       ! WESTERN HEMLOCK
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 5
       ! WESTERN REDCEDAR (USES DF FOR SOME RC ATTRIBUTES)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 6
       ! LODGEPOLE PINE
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 7
       ! ENGELMANN SPRUCE
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 8
       ! SUBALPINE FIR
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 9
       ! PONDEROSA PINE
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! MOUNTAIN HEMLOCK
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! WHITEBARK PINE / w. white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! LIMBER PINE / w. white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! SUBALPINE LARCH / subalpine fir
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! PINYON PINE
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! ROCKY MOUNTAIN JUNIPER
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! PACIFIC YEW / bald cypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! COTTONWOOD / black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! MOUNTAIN MAPLE / red maple
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! PAPER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! OTHER HARDWOODS
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! OTHER SOFTWOODS
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 23

  ! KT native species rows from fire/kt/fmvinit_kt_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_KT(MAXSP_KT) = [ &
       ! western white pine (uses PP for most WP attributes)
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 1
       ! western larch (uses similarity to PP for some WL attributes)
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 2
       ! Douglas-fir
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 110.0, 1.1, 0.9, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 3
       ! grand fir
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 4
       ! western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 5
       ! western redcedar (uses DF for some RC attributes)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 6
       ! lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 7
       ! Engelmann spruce
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 8
       ! subalpine fir
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 1.1, [real :: 1.1, 1.1, 1.1, 1.1], 0.0), & ! 9
       ! ponderosa pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! mountain hemlock
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 11

  ! LS native species rows from fire/ls/fmvinit_ls_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_LS(MAXSP_LS) = [ &
       ! JACK PINE
       &FIRE_SPECIES_ROW(24.9, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 30, 0.8, 1.33, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! SCOTCH PINE
       &FIRE_SPECIES_ROW(25.6, 3.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.2, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 2
       ! RED PINE (NATURAL)
       &FIRE_SPECIES_ROW(25.6, 4.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.2, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 3
       ! RED PINE PLANTATION
       &FIRE_SPECIES_ROW(25.6, 4.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.2, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 4
       ! EASTERN WHITE PINE
       &FIRE_SPECIES_ROW(21.2, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.0, 1.16, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 5
       ! WHITE SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 6
       ! NORWAY SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 7
       ! BALSAM FIR
       &FIRE_SPECIES_ROW(20.6, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 8
       ! BLACK SPRUCE
       &FIRE_SPECIES_ROW(23.7, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 9
       ! TAMARACK
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 10
       ! NORTHERN WHITE-CEDAR
       &FIRE_SPECIES_ROW(18.1, 2.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 11
       ! EASTERN HEMLOCK
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 12
       ! OTHER SOFTWOOD
       &FIRE_SPECIES_ROW(27.4, 5.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 13
       ! EASTERN REDCEDAR
       &FIRE_SPECIES_ROW(27.4, 5.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 14
       ! BLACK ASH
       &FIRE_SPECIES_ROW(28.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 15
       ! GREEN ASH
       &FIRE_SPECIES_ROW(33.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 16
       ! EASTERN COTTONWOOD
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 17
       ! SILVER MAPLE
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 18
       ! RED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 19
       ! BLACK CHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 20
       ! AMERICAN ELM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 21
       ! SLIPPERY ELM
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 22
       ! ROCK ELM
       &FIRE_SPECIES_ROW(35.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 23
       ! YELLOW BIRCH
       &FIRE_SPECIES_ROW(34.3, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 24
       ! AMERICAN BASSWOOD
       &FIRE_SPECIES_ROW(20.0, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 25
       ! SUGAR MAPLE
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 26
       ! BLACK MAPLE
       &FIRE_SPECIES_ROW(32.4, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 27
       ! AMERICAN BEECH
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 28
       ! WHITE ASH
       &FIRE_SPECIES_ROW(34.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 29
       ! WHITE OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 30
       ! SWAMP WHITE OAK
       &FIRE_SPECIES_ROW(39.9, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 31
       ! BUR OAK
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 32
       ! CHINKAPIN OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 33
       ! NORTHERN RED OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 34
       ! BLACK OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 35
       ! NORTHERN PIN OAK
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 36
       ! BITTERNUT HICKORY
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 37
       ! PIGNUT HICKORY
       &FIRE_SPECIES_ROW(41.2, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 38
       ! SHAGBARK HICKORY
       &FIRE_SPECIES_ROW(39.9, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 39
       ! BIGTOOTH ASPEN
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 40
       ! QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 41
       ! BALSAM POPLAR
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 42
       ! PAPER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 43
       ! COMMERICAL HARDWOOD
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 44
       ! BUTTERNUT
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 45
       ! BLACK WALNUT
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 46
       ! EASTERN HOPHORNBEAM
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 47
       ! BLACK LOCUST
       &FIRE_SPECIES_ROW(41.2, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 1, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 48
       ! NONCOMMERCIAL HARDWOOD
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 49
       ! BOXELDER
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 50
       ! STRIPED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 51
       ! MOUNTAIN MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 52
       ! AMERICAN HORNBEAM / MUSCLEWOOD
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 53
       ! AMERICAN CHESTNUT
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 54
       ! HACKBERRY
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 55
       ! FLOWERING DOGWOOD
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 56
       ! HAWTHORN
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 57
       ! APPLE
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 58
       ! BLACKGUM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 59
       ! AMERICAN SYCAMORE
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 60
       ! PIN CHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 61
       ! COMMON CHOKECHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 62
       ! CHERRY AND PLUM SPECIES
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 63
       ! WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 64
       ! BLACK WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 65
       ! DIAMOND WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 66
       ! SASSAFRAS
       &FIRE_SPECIES_ROW(26.2, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 67
       ! AMERICAN MOUNTAIN ASH
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0)] ! 68

  ! NC native species rows from fire/nc/fmvinit_nc_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_NC(MAXSP_NC) = [ &
       ! Douglas-fir, other conifers / interior west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 1
       ! sugar pine
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 2
       ! Douglas-fir, other conifers / interior west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 3
       ! white fir & red fir
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 4
       ! madrone / use tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 5
       ! incense cedar
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 6
       ! California black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 7
       ! tanoak & other hardwoods
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 8
       ! white fir & red fir
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 9
       ! ponderosa pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 10
       ! tanoak & other hardwoods
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 11
       ! coast redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0)] ! 12

  ! NE native species rows from fire/ne/fmvinit_ne_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_NE(MAXSP_NE) = [ &
       ! BALSAM FIR
       &FIRE_SPECIES_ROW(20.6, 8, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! TAMARACK
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 5.0, 5.0, 10.0, 25.0, 25.0], 3, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! WHITE SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! RED SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! NORWAY SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! BLACK SPRUCE
       &FIRE_SPECIES_ROW(23.7, 8, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! OTHER SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! RED PINE
       &FIRE_SPECIES_ROW(25.6, 4, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! EASTERN WHITE PINE
       &FIRE_SPECIES_ROW(21.2, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! LOBLOLLY PINE
       &FIRE_SPECIES_ROW(29.3, 3, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! VIRGINIA PINE
       &FIRE_SPECIES_ROW(28.1, 3, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! NORTHERN WHITE CEDAR
       &FIRE_SPECIES_ROW(18.1, 2, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! ATLANTIC WHITE CEDAR
       &FIRE_SPECIES_ROW(19.3, 3, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! EASTERN REDCEDAR
       &FIRE_SPECIES_ROW(27.4, 5, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! JUNIPER SPECIES
       &FIRE_SPECIES_ROW(27.4, 5, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! EASTERN HEMLOCK
       &FIRE_SPECIES_ROW(23.7, 3, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! HEMLOCK SPECIES
       &FIRE_SPECIES_ROW(26.2, 3, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .TRUE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! OTHER PINE
       &FIRE_SPECIES_ROW(25.6, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! JACK PINE
       &FIRE_SPECIES_ROW(24.9, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! SHORTLEAF PINE
       &FIRE_SPECIES_ROW(29.3, 4, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! TABLE MOUNTAIN PINE
       &FIRE_SPECIES_ROW(28.1, 3, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! PITCH PINE
       &FIRE_SPECIES_ROW(29.3, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! POND PINE
       &FIRE_SPECIES_ROW(31.8, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 23
       ! SCOTCH PINE
       &FIRE_SPECIES_ROW(25.6, 3, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 24
       ! OTHER SOFTWOOD SPECIES
       &FIRE_SPECIES_ROW(25.6, 2, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 25
       ! RED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 26
       ! SUGAR MAPLE
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 27
       ! BLACK MAPLE
       &FIRE_SPECIES_ROW(32.4, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 28
       ! SILVER MAPLE
       &FIRE_SPECIES_ROW(27.4, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 29
       ! YELLOW BIRCH
       &FIRE_SPECIES_ROW(34.3, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 30
       ! SWEET BIRCH
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 31
       ! RIVER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 32
       ! PAPER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 33
       ! GRAY BIRCH
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 34
       ! HICKORY SPECIES
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 35
       ! PIGNUT HICKORY
       &FIRE_SPECIES_ROW(41.2, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 36
       ! SHELLBARK HICKORY
       &FIRE_SPECIES_ROW(38.7, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 37
       ! SHAGBARK HICKORY
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 38
       ! MOCKERNUT HICKORY
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 39
       ! AMERICAN BEECH
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 40
       ! ASH SPECIES
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 41
       ! WHITE ASH
       &FIRE_SPECIES_ROW(34.3, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 42
       ! BLACK ASH
       &FIRE_SPECIES_ROW(28.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 43
       ! GREEN ASH
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 44
       ! PUMPKIN ASH
       &FIRE_SPECIES_ROW(33.1, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 45
       ! YELLOW-POPLAR
       &FIRE_SPECIES_ROW(24.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 46
       ! SWEETGUM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 47
       ! CUCUMBERTREE
       &FIRE_SPECIES_ROW(27.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 48
       ! QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 49
       ! BALSAM POPLAR
       &FIRE_SPECIES_ROW(19.3, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 50
       ! EASTERN COTTONWOOD
       &FIRE_SPECIES_ROW(23.1, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 51
       ! BIGTOOTH ASPEN
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 52
       ! SWAMP COTTONWOOD
       &FIRE_SPECIES_ROW(23.1, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 53
       ! BLACK CHERRY
       &FIRE_SPECIES_ROW(29.3, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 54
       ! WHITE OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 55
       ! BUR OAK
       &FIRE_SPECIES_ROW(36.2, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 56
       ! CHINKAPIN OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 57
       ! POST OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 58
       ! OAK SPECIES
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 59
       ! SCARLET OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 60
       ! SHINGLE OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 61
       ! WATER OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 62
       ! NORTHERN PIN OAK
       &FIRE_SPECIES_ROW(36.2, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 63
       ! CHESTNUT OAK
       &FIRE_SPECIES_ROW(35.6, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 64
       ! SWAMP WHITE OAK
       &FIRE_SPECIES_ROW(39.9, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 65
       ! SWAMP CHESTNUT OAK
       &FIRE_SPECIES_ROW(37.4, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 66
       ! NORTHERN RED OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 67
       ! SOUTHERN RED OAK
       &FIRE_SPECIES_ROW(32.4, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 68
       ! BLACK OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 69
       ! CHERRYBARK OAK
       &FIRE_SPECIES_ROW(38.0, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 70
       ! OTHER HARDWOODS
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 71
       ! BUCKEYE SPECIES
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 72
       ! YELLOW BUCKEYE
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 73
       ! WATER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 74
       ! COMMON HACKBERRY
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 75
       ! COMMON PERSIMMON
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 76
       ! AMERICAN HOLLY
       &FIRE_SPECIES_ROW(28.7, 3, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 77
       ! BUTTERNUT
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 78
       ! BLACK WALNUT
       &FIRE_SPECIES_ROW(31.8, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 79
       ! OSAGE-ORANGE
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 1, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 80
       ! MAGNOLIA
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 81
       ! SWEETBAY
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 82
       ! APPLE SPECIES
       &FIRE_SPECIES_ROW(29.3, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 83
       ! WATER TUPELO
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 84
       ! BLACK GUM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 85
       ! SOURWOOD
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 86
       ! PAULOWNIA
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 87
       ! SYCAMORE
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 88
       ! WILLOW OAK
       &FIRE_SPECIES_ROW(34.9, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 89
       ! BLACK LOCUST
       &FIRE_SPECIES_ROW(41.2, 1, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 1, .FALSE., &
       &                 50.0, 0.35, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 90
       ! BLACK WILLOW
       &FIRE_SPECIES_ROW(22.5, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 91
       ! SASSAFRAS
       &FIRE_SPECIES_ROW(26.2, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 92
       ! AMERICAN BASSWOOD
       &FIRE_SPECIES_ROW(20.0, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 93
       ! WHITE BASSWOOD
       &FIRE_SPECIES_ROW(20.0, 1, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 94
       ! ELM SPECIES
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 95
       ! AMERICAN ELM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 96
       ! SLIPPERY ELM
       &FIRE_SPECIES_ROW(29.9, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.07, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 97
       ! NON-COMMERCIAL HARDWOODS
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 98
       ! BOX ELDER
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 99
       ! STRIPED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 100
       ! TREE OF HEAVEN - AILANTHUS
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 101
       ! SERVICEBERRY
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 102
       ! AMERICAN HORNBEAM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 103
       ! FLOWERING DOGWOOD
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 104
       ! HAWTHORN SPECIES
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 105
       ! HOPHORNBEAM
       &FIRE_SPECIES_ROW(28.7, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 106
       ! PLUM SPECIES
       &FIRE_SPECIES_ROW(29.3, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 107
       ! PIN CHERRY
       &FIRE_SPECIES_ROW(29.3, 1, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50.0, 0.21, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 108

  ! OC native species rows from fire/ca/fmvinit_ca_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_OC(MAXSP_OC) = [ &
       ! Port Orford cedar (borrows from western redcedar)
       &FIRE_SPECIES_ROW(24.3, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 1
       ! incense-cedar
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 2
       ! western redcedar (uses DF for some RC attributes)
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 3
       ! white fir (CA); grand fir in OC (uses SO California grand fir settings)
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 4
       ! California red fir, Shasta red fir
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 5
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 6
       ! Douglas-fir / interior west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 7
       ! western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 8
       ! mountain hemlock
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 9
       ! pines: whitebark (10), knobcone (11), lodgepole (12), Coulter (13), limber (14), Jeffrey (15), sugar (16),
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 10
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 11
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 12
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 13
       ! pines: whitebark (10), knobcone (11), lodgepole (12), Coulter (13), limber (14), Jeffrey (15), sugar (16),
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 14
       ! sugar
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 15
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 16
       ! pines: whitebark (10), knobcone (11), lodgepole (12), Coulter (13), limber (14), Jeffrey (15), sugar (16),
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 17
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 18
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 19
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 20
       ! western juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 21
       ! Brewer spruce / Engelmann
       &FIRE_SPECIES_ROW(20.6, 8.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 22
       ! giant sequoia and coast redwood / use redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 23
       ! Pacific yew / use baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 24
       ! western white (17), ponderosa (18), Monterey (19), gray (20), other softwoods (25) / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 3, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 25
       ! blue oak (28), Engelmann oak (29), Oregon white oak (30), California black oak (31), valley white oak
       ! (32), interior live oak (33), other hardwoods (49) / live oak
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 26
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 27
       ! oak (32), interior live oak (33), other hardwoods (49) / white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 28
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 29
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 30
       ! black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 31
       ! oak (32), interior live oak (33), other hardwoods (49) / white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 32
       ! blue oak (28), Engelmann oak (29), Oregon white oak (30), California black oak (31), valley white oak
       ! (32), interior live oak (33), other hardwoods (49) / live oak
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 33
       ! bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 34
       ! California buckeye / use white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 35
       ! red alder
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 36
       ! Pacific madrone (37) / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 37
       ! Golden chinkapin (38), tanoak (42) / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 38
       ! Pacific dogwood / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 39
       ! Oregon ash
       &FIRE_SPECIES_ROW(31.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 40
       ! walnut
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 41
       ! Golden chinkapin (38), tanoak (42) / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 42
       ! California sycamore / American sycamore
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 43
       ! quaking aspen
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 44
       ! black cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 45
       ! willow / black willow
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 46
       ! California nutmeg / hickory-nutmeg
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 47
       ! California laurel / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 48
       ! black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 49
       ! giant sequoia and coast redwood / use redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0)] ! 50

  ! ON native species rows from fire/ls/fmvinit_ls_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_ON(MAXSP_ON) = [ &
       ! JACK PINE
       &FIRE_SPECIES_ROW(24.9, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 30, 0.8, 1.33, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! SCOTCH PINE
       &FIRE_SPECIES_ROW(25.6, 3.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.2, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 2
       ! RED PINE (NATURAL)
       &FIRE_SPECIES_ROW(25.6, 4.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.2, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 3
       ! RED PINE PLANTATION
       &FIRE_SPECIES_ROW(25.6, 4.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.2, 1.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 4
       ! EASTERN WHITE PINE
       &FIRE_SPECIES_ROW(21.2, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.0, 1.16, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 5
       ! WHITE SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 6
       ! NORWAY SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 7
       ! BALSAM FIR
       &FIRE_SPECIES_ROW(20.6, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 8
       ! BLACK SPRUCE
       &FIRE_SPECIES_ROW(23.7, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 9
       ! TAMARACK
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 10
       ! NORTHERN WHITE-CEDAR
       &FIRE_SPECIES_ROW(18.1, 2.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 11
       ! EASTERN HEMLOCK
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 12
       ! OTHER SOFTWOOD
       &FIRE_SPECIES_ROW(27.4, 5.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 13
       ! EASTERN REDCEDAR
       &FIRE_SPECIES_ROW(27.4, 5.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .TRUE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 14
       ! BLACK ASH
       &FIRE_SPECIES_ROW(28.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 15
       ! GREEN ASH
       &FIRE_SPECIES_ROW(33.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 16
       ! EASTERN COTTONWOOD
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 17
       ! SILVER MAPLE
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 18
       ! RED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 19
       ! BLACK CHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 20
       ! AMERICAN ELM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 21
       ! SLIPPERY ELM
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 22
       ! ROCK ELM
       &FIRE_SPECIES_ROW(35.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 23
       ! YELLOW BIRCH
       &FIRE_SPECIES_ROW(34.3, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 24
       ! AMERICAN BASSWOOD
       &FIRE_SPECIES_ROW(20.0, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 25
       ! SUGAR MAPLE
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 26
       ! BLACK MAPLE
       &FIRE_SPECIES_ROW(32.4, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 27
       ! AMERICAN BEECH
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 28
       ! WHITE ASH
       &FIRE_SPECIES_ROW(34.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 29
       ! WHITE OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 30
       ! SWAMP WHITE OAK
       &FIRE_SPECIES_ROW(39.9, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 31
       ! BUR OAK
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 32
       ! CHINKAPIN OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 33
       ! NORTHERN RED OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 34
       ! BLACK OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 35
       ! NORTHERN PIN OAK
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 36
       ! BITTERNUT HICKORY
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 37
       ! PIGNUT HICKORY
       &FIRE_SPECIES_ROW(41.2, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 38
       ! SHAGBARK HICKORY
       &FIRE_SPECIES_ROW(39.9, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 4, .FALSE., &
       &                 50, 2.3, .53, [real :: 0.45, 0.45, 0.45, 0.45], 0.0), & ! 39
       ! BIGTOOTH ASPEN
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 40
       ! QUAKING ASPEN
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 41
       ! BALSAM POPLAR
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 42
       ! PAPER BIRCH
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 43
       ! COMMERICAL HARDWOOD
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 44
       ! BUTTERNUT
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 45
       ! BLACK WALNUT
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 46
       ! EASTERN HOPHORNBEAM
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 47
       ! BLACK LOCUST
       &FIRE_SPECIES_ROW(41.2, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 1, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 48
       ! NONCOMMERCIAL HARDWOOD
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 49
       ! BOXELDER
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 50
       ! STRIPED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 51
       ! MOUNTAIN MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 52
       ! AMERICAN HORNBEAM / MUSCLEWOOD
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 53
       ! AMERICAN CHESTNUT
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 54
       ! HACKBERRY
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 55
       ! FLOWERING DOGWOOD
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 56
       ! HAWTHORN
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 57
       ! APPLE
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 58
       ! BLACKGUM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 59
       ! AMERICAN SYCAMORE
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 60
       ! PIN CHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 61
       ! COMMON CHOKECHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 62
       ! CHERRY AND PLUM SPECIES
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 63
       ! WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 64
       ! BLACK WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 65
       ! DIAMOND WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 66
       ! SASSAFRAS
       &FIRE_SPECIES_ROW(26.2, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 67
       ! AMERICAN MOUNTAIN ASH
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 50, 1.5, .83, [real :: 0.65, 0.65, 0.65, 0.65], 0.0), & ! 68
       ! JACK PINE
       &FIRE_SPECIES_ROW(24.9, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 30, 0.8, 1.33, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 69
       ! EASTERN WHITE PINE
       &FIRE_SPECIES_ROW(21.2, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 50, 1.0, 1.16, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 70
       ! WHITE SPRUCE
       &FIRE_SPECIES_ROW(23.1, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0), & ! 71
       ! BLACK SPRUCE
       &FIRE_SPECIES_ROW(23.7, 8.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .TRUE., &
       &                 10, 0.4, 1.66, [real :: 3.0, 3.0, 3.0, 3.0], 0.0)] ! 72

  ! OP native species rows from fire/base/fmvinit_base_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_OP(MAXSP_OP) = [ &
       ! Pacific silver fir - EC
       &FIRE_SPECIES_ROW(24.9, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! white fir - SO
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! grand fir - SO
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! subalpine fir - SO
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! California red fir/Shasta red fir - SO
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! PN: SITKA SPRUCE. WC USED THE DOUGLAS-FIR GROUP FOR INDEX 6. ITS OTHER DEFAULTS MATCH; KEEP V2T DISTINCT.
       &FIRE_SPECIES_ROW(20.6, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! noble fir - DF, SO
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! Alaska cedar/western larch - EC,RC
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! incense cedar - SO
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! Engelmann spruce - SO
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! lodgepole pine - SO
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! Jeffrey pine - CA
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 2.0, 3.0, 10.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! sugar pine - SO
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! western white pine - SO
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! ponderosa pine - SO
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! Douglas-fir, "not used" / coast
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! coast redwood - EC, sequoia
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! western redcedar - EC
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! mountain hemlock - SO
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! bigleaf maple - CA
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! red alder - CA
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! white alder/pacific madrone - CA / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 23
       ! giant chinkapin/tanoak - CA
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 24
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 25
       ! quaking aspen - CA
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 26
       ! black cottonwood - CA
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 27
       ! Oregon white oak/California black oak - CA / Or white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 28
       ! juniper - SO
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 29
       ! subalpine larch -  EC, western larch / western larch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 30
       ! whitebark pine - CA / white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 31
       ! knobcone pine - CA / lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 32
       ! Pacific yew - CA / baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 33
       ! Pacific dogwood - CA / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 34
       ! hawthorn (r4 definition) / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 35
       ! bitter cherry / black cherry
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 36
       ! willow - CA
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 37
       ! Douglas-fir, "not used" / coast
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 38
       ! paper birch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 39

  ! PN native species rows from fire/base/fmvinit_base_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_PN(MAXSP_PN) = [ &
       ! Pacific silver fir - EC
       &FIRE_SPECIES_ROW(24.9, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! white fir - SO
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! grand fir - SO
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! subalpine fir - SO
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! California red fir/Shasta red fir - SO
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! PN: SITKA SPRUCE. WC USED THE DOUGLAS-FIR GROUP FOR INDEX 6. ITS OTHER DEFAULTS MATCH; KEEP V2T DISTINCT.
       &FIRE_SPECIES_ROW(20.6, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! noble fir - DF, SO
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! Alaska cedar/western larch - EC,RC
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! incense cedar - SO
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! Engelmann spruce - SO
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! lodgepole pine - SO
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! Jeffrey pine - CA
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 2.0, 3.0, 10.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! sugar pine - SO
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! western white pine - SO
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! ponderosa pine - SO
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! Douglas-fir, "not used" / coast
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! coast redwood - EC, sequoia
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! western redcedar - EC
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! mountain hemlock - SO
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! bigleaf maple - CA
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! red alder - CA
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! white alder/pacific madrone - CA / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 23
       ! paper birch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 24
       ! giant chinkapin/tanoak - CA
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 25
       ! quaking aspen - CA
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 26
       ! black cottonwood - CA
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 27
       ! Oregon white oak/California black oak - CA / Or white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 28
       ! juniper - SO
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 29
       ! subalpine larch -  EC, western larch / western larch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 30
       ! whitebark pine - CA / white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 31
       ! knobcone pine - CA / lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 32
       ! Pacific yew - CA / baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 33
       ! Pacific dogwood - CA / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 34
       ! hawthorn (r4 definition) / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 35
       ! bitter cherry / black cherry
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 36
       ! willow - CA
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 37
       ! Douglas-fir, "not used" / coast
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 38
       ! paper birch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 39

  ! SN native species rows from fire/sn/fmvinit_sn_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_SN(MAXSP_SN) = [ &
       ! FIR SP. / used balsam fir
       &FIRE_SPECIES_ROW(20.6, 8.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .TRUE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 1
       ! REDCEDAR
       &FIRE_SPECIES_ROW(27.4, 5.0, [real :: 3.0, 5.0, 5.0, 10.0, 25.0, 25.0], 2, .TRUE., &
       &                 100.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 2
       ! SPRUCE / used red spruce
       &FIRE_SPECIES_ROW(23.1, 8.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .TRUE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 3
       ! SANDPINE
       &FIRE_SPECIES_ROW(28.7, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 4
       ! SHORTLEAF PINE
       &FIRE_SPECIES_ROW(29.3, 4.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 5
       ! SLASH PINE
       &FIRE_SPECIES_ROW(33.7, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 6
       ! SPRUCE PINE
       &FIRE_SPECIES_ROW(25.6, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 7
       ! LONGLEAF PINE
       &FIRE_SPECIES_ROW(33.7, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 8
       ! TABLE MOUNTAIN PINE / used virginia pine
       &FIRE_SPECIES_ROW(28.1, 3.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 9
       ! PITCH PINE
       &FIRE_SPECIES_ROW(29.3, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 10
       ! POND PINE
       &FIRE_SPECIES_ROW(31.8, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 11
       ! EASTERN WHITE PINE
       &FIRE_SPECIES_ROW(21.2, 2.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 12
       ! LOBLOLLY PINE
       &FIRE_SPECIES_ROW(29.3, 3.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 13
       ! VIRGINIA PINE
       &FIRE_SPECIES_ROW(28.1, 3.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 1, .TRUE., &
       &                 50.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 14
       ! BALDCYPRESS
       &FIRE_SPECIES_ROW(26.2, 1.0, [real :: 1.0, 5.0, 5.0, 10.0, 25.0, 25.0], 3, .TRUE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 15
       ! PONDCYPRESS / used baldcypress
       &FIRE_SPECIES_ROW(26.2, 1.0, [real :: 1.0, 5.0, 5.0, 10.0, 25.0, 25.0], 3, .TRUE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 16
       ! HEMLOCK
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .TRUE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 17
       ! FLORIDA MAPLE / used sugar maple
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 18
       ! BOXELDER / used red maple
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 19
       ! RED MAPLE
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 20
       ! SILVER MAPLE
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 21
       ! SUGAR MAPLE
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 22
       ! BUCKEYE/HORSECHESTNUT / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 23
       ! BIRCH SP. / used yellow birch
       &FIRE_SPECIES_ROW(34.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 24
       ! SWEET BIRCH
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 25
       ! AMERICAN HORNBEAM/MUSCLEWOOD / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 26
       ! HICKORY SP. / used shagbark/mockernut
       &FIRE_SPECIES_ROW(39.9, 1.0, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 4, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 27
       ! CATALPA / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 28
       ! HACKBERRY
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 29
       ! EASTERN REDBUD / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 30
       ! FLOWERING DOGWOOD / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 31
       ! PERSIMMON / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 32
       ! AMERICAN BEECH
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 33
       ! ASH / used green ash
       &FIRE_SPECIES_ROW(33.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 34
       ! WHITE ASH
       &FIRE_SPECIES_ROW(34.3, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 35
       ! BLACK ASH
       &FIRE_SPECIES_ROW(28.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 36
       ! GREEN ASH
       &FIRE_SPECIES_ROW(33.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 37
       ! HONEYLOCUST
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 38
       ! LOBLOLLY BAY / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 39
       ! SILVERBELL / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 40
       ! AMERICAN HOLLY / used black oak
       &FIRE_SPECIES_ROW(34.9, 3.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 41
       ! BUTTERNUT
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 42
       ! BLACK WALNUT
       &FIRE_SPECIES_ROW(31.8, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 43
       ! SWEET GUM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 44
       ! YELLOW-POPLAR
       &FIRE_SPECIES_ROW(24.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 45
       ! MAGNOLIA SP. / used cucumbertree
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 46
       ! CUCUMBERTREE
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 47
       ! SOUTHERN MAGNOLIA
       &FIRE_SPECIES_ROW(28.7, 2.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 48
       ! SWEETBAY / used cucumbertree
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 49
       ! BIGLEAF MAGNOLIA / used cucumbertree
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 50
       ! APPLE SP. / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 51
       ! MULBERRY SP. / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 52
       ! WATER TUPELO
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 53
       ! BLACKGUM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 54
       ! SWAMP TUPELO
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 55
       ! EASTERN HOPHORNBEAM/IRONWOOD / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 56
       ! SOURWOOD / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 57
       ! REDBAY / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 58
       ! SYCAMORE
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 59
       ! COTTONWOOD
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 60
       ! BIGTOOTH ASPEN
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 61
       ! BLACK CHERRY
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 62
       ! WHITE OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 63
       ! SCARLET OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 64
       ! SOUTHERN RED OAK
       &FIRE_SPECIES_ROW(32.4, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 65
       ! CHERRYBARK OAK/SWAMP RED OAK
       &FIRE_SPECIES_ROW(38.0, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 66
       ! TURKEY OAK / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 67
       ! LAUREL OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 68
       ! OVERCUP OAK
       &FIRE_SPECIES_ROW(35.6, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 69
       ! BLACKJACK OAK / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 70
       ! SWAMP CHESTNUT OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 71
       ! CHINKAPIN OAK / used white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 72
       ! WATER OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 73
       ! CHESTNUT OAK
       &FIRE_SPECIES_ROW(35.6, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 74
       ! NORTHERN RED OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 75
       ! SHUMARK OAK / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 76
       ! POST OAK
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 2.0, 2.0, 5.0, 10.0, 10.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 77
       ! BLACK OAK
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 3, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 78
       ! LIVE OAK
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 79
       ! BLACK LOCUST
       &FIRE_SPECIES_ROW(41.2, 1.0, [real :: 1.0, 3.0, 3.0, 6.0, 12.0, 12.0], 2, .FALSE., &
       &                 25.0, 0.35, 1.96, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 80
       ! WILLOW
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 1.0, 1.0, 2.0, 4.0, 4.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 81
       ! SASSAFRAS
       &FIRE_SPECIES_ROW(26.2, 1.0, [real :: 1.0, 1.0, 1.0, 4.0, 8.0, 8.0], 2, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 82
       ! BASSWOOD
       &FIRE_SPECIES_ROW(20.0, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 83
       ! ELM / used amer. elm
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 84
       ! WINGED ELM / used amer. elm
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 85
       ! AMERICAN ELM
       &FIRE_SPECIES_ROW(28.7, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 86
       ! SLIPPERY ELM
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 87
       ! SOFTWOODS, MISC. / used redcedar
       &FIRE_SPECIES_ROW(27.4, 2.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 1, .TRUE., &
       &                 6.0, 0.07, 7.17, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 88
       ! HARDWOODS, MISC. / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 89
       ! UNKNOWN OR NOT LISTED / used black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 1.0, 1.0, 3.0, 6.0, 6.0], 4, .FALSE., &
       &                 15.0, 0.21, 3.07, [real :: 0.0, 0.0, 0.0, 0.0], 0.0)] ! 90

  ! TT native species rows from fire/tt/fmvinit_tt_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_TT(MAXSP_TT) = [ &
       ! whitebark pine, limber pine, other softwoods / from white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 0.41, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 1
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 0.41, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 2
       ! Douglas-fir (NI) / north DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.1, 0.81, [real :: 1.01, 4.61, 1.01, 4.61], 0.0), & ! 3
       ! singleleaf pinyon
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 4
       ! Engelmann spruce, Blue spruce special handling of FALLX(8) in **FMSNAG**
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 0.61, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 5
       ! quaking aspen special rules following burn **FMSNAG**
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 15.0, 0.9, 2.4, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 6
       ! lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 50.0, 0.9, 1.60, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 7
       ! Engelmann spruce, Blue spruce special handling of FALLX(8) in **FMSNAG**
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 0.61, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 8
       ! subalpine fir
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 0.81, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 9
       ! ponderosa pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 0.001, 0.001, 0.001, 0.001], 0.0), & ! 10
       ! Utah juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 11
       ! Rocky Mtn juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 12
       ! bigtooth maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! Rocky Mtn maple / red maple
       &FIRE_SPECIES_ROW(30.6, 1.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! narrowleaf cottonwood
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 15
       ! curlleaf mountain-mahogany
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! whitebark pine, limber pine, other softwoods / from white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 90.0, 0.9, 0.41, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 17
       ! other hardwoods
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0)] ! 18

  ! UT native species rows from fire/ut/fmvinit_ut_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_UT(MAXSP_UT) = [ &
       ! whitebark & limber pine, other softwoods / use white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 1
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 2
       ! Douglas-fir / use DF South from Wood Handbook
       &FIRE_SPECIES_ROW(26.8, 5.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.1, 1.0, [real :: 0.9, 0.9, 0.9, 0.9], 0.0), & ! 3
       ! white fir
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 4
       ! Blue & Engelmann spruce
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 5
       ! quaking aspen
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 6
       ! lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 7
       ! Blue & Engelmann spruce
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 0.9, 1.0, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 8
       ! subalpine fir
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 9
       ! ponderosa pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 10
       ! common pinyon, singleleaf pinyon
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 11
       ! western juniper, RM juniper, Utah juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 12
       ! Gambel oak, other hardwoods
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0), & ! 13
       ! common pinyon, singleleaf pinyon
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 14
       ! western juniper, RM juniper, Utah juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 15
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 16
       ! GB bristlecone pine (based on LP)
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 10.0, 15.0, 20.0, 20.0, 20.0], 4, .TRUE., &
       &                 999.0, 0.9, 0.001, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 17
       ! narrowleaf cottonwood, Fremont cottonwood, box elder
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 18
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 19
       ! curlleaf mtn mahogany, bigtooth maple
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! narrowleaf cottonwood, Fremont cottonwood, box elder
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 2.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .FALSE., &
       &                 5.0, 0.9, 4.0, [real :: 0.0, 0.0, 0.0, 0.0], 0.0), & ! 22
       ! whitebark & limber pine, other softwoods / use white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 23
       ! Gambel oak, other hardwoods
       &FIRE_SPECIES_ROW(39.6, 1.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 40.0, 0.9, 2.5, [real :: 1.494, 1.494, 1.494, 1.494], 0.0)] ! 24

  ! WC native species rows from fire/base/fmvinit_base_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_WC(MAXSP_WC) = [ &
       ! Pacific silver fir - EC
       &FIRE_SPECIES_ROW(24.9, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 30.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 1
       ! white fir - SO
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 2
       ! grand fir - SO
       &FIRE_SPECIES_ROW(21.8, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 3
       ! subalpine fir - SO
       &FIRE_SPECIES_ROW(19.3, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 4
       ! California red fir/Shasta red fir - SO
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 5
       ! PN: SITKA SPRUCE. WC USED THE DOUGLAS-FIR GROUP FOR INDEX 6. ITS OTHER DEFAULTS MATCH; KEEP V2T DISTINCT.
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 6
       ! noble fir - DF, SO
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 7
       ! Alaska cedar/western larch - EC,RC
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 8
       ! incense cedar - SO
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 9
       ! Engelmann spruce - SO
       &FIRE_SPECIES_ROW(20.6, 6.0, [real :: 2.0, 5.0, 5.0, 10.0, 10.0, 10.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 10
       ! lodgepole pine - SO
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 11
       ! Jeffrey pine - CA
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 2.0, 3.0, 10.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 12
       ! sugar pine - SO
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 13
       ! western white pine - SO
       &FIRE_SPECIES_ROW(22.5, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 14
       ! ponderosa pine - SO
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 15
       ! Douglas-fir, "not used" / coast
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 16
       ! coast redwood - EC, sequoia
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 17
       ! western redcedar - EC
       &FIRE_SPECIES_ROW(19.3, 5.0, [real :: 2.0, 5.0, 5.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 300.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 18
       ! western hemlock
       &FIRE_SPECIES_ROW(26.2, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 19
       ! mountain hemlock - SO
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 20
       ! bigleaf maple - CA
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 21
       ! red alder - CA
       &FIRE_SPECIES_ROW(23.1, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 22
       ! white alder/pacific madrone - CA / tanoak
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 23
       ! paper birch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 24
       ! giant chinkapin/tanoak - CA
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 25
       ! quaking aspen - CA
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 26
       ! black cottonwood - CA
       &FIRE_SPECIES_ROW(19.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 27
       ! Oregon white oak/California black oak - CA / Or white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 28
       ! juniper - SO
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 29
       ! subalpine larch -  EC, western larch / western larch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 5.0, 5.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 150.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 30
       ! whitebark pine - CA / white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 31
       ! knobcone pine - CA / lodgepole pine
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 32
       ! Pacific yew - CA / baldcypress
       &FIRE_SPECIES_ROW(26.2, 7.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 1, .TRUE., &
       &                 100.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 33
       ! Pacific dogwood - CA / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 34
       ! hawthorn (r4 definition) / bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 35
       ! bitter cherry / black cherry
       &FIRE_SPECIES_ROW(29.3, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 36
       ! willow - CA
       &FIRE_SPECIES_ROW(22.5, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 37
       ! Douglas-fir, "not used" / coast
       &FIRE_SPECIES_ROW(28.1, 5.0, [real :: 2.0, 5.0, 5.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 110.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 38
       ! paper birch
       &FIRE_SPECIES_ROW(29.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0)] ! 39

  ! WS native species rows from fire/ws/fmvinit_ws_mod.f90.
  type(FIRE_SPECIES_ROW), parameter :: SPECIES_WS(MAXSP_WS) = [ &
       ! sugar pine
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 1
       ! Douglas-fir / interior west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 2
       ! white fir
       &FIRE_SPECIES_ROW(23.1, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 3
       ! giant sequoia / use redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 4
       ! incense cedar
       &FIRE_SPECIES_ROW(21.8, 5.0, [real :: 1.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 100.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 5
       ! jeffrey pine
       &FIRE_SPECIES_ROW(21.2, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 6
       ! red fir
       &FIRE_SPECIES_ROW(22.5, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 7
       ! ponderosa pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 10.0, 10.0, 10.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 8
       ! lodgepole pine / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 9
       ! whitebark pine / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 10
       ! western white pine
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 11
       ! singleleaf pinyon
       &FIRE_SPECIES_ROW(31.8, 3.0, [real :: 2.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 150.0, 0.9, 1.0, [real :: 0.0978, 0.0978, 0.0978, 0.0978], 0.0), & ! 12
       ! pacific silver fir
       &FIRE_SPECIES_ROW(24.9, 7.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 13
       ! knobcone pine / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 14
       ! foxtail pine / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 15
       ! Coulter pine / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 16
       ! limber pine / white
       &FIRE_SPECIES_ROW(22.5, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 17
       ! monterey pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 18
       ! gray or California foothill pine / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 19
       ! washoe pine / lodgepole/ponderosa
       &FIRE_SPECIES_ROW(23.7, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 20
       ! Great Basin bristlecone pine
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 4, .TRUE., &
       &                 999.0, 0.9, 0.001, [real :: 0.0462, 0.0462, 0.0462, 0.0462], 0.0), & ! 21
       ! bigcone Douglas-fir / interior west DF in Wood Handbook
       &FIRE_SPECIES_ROW(28.7, 5.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .TRUE., &
       &                 100.0, 999.0, 0.882, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 22
       ! redwood / use redwood
       &FIRE_SPECIES_ROW(21.2, 5.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 23
       ! mountain hemlock
       &FIRE_SPECIES_ROW(26.2, 4.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 24
       ! western juniper, Utah juniper, California juniper
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 25
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 26
       &FIRE_SPECIES_ROW(34.9, 4.0, [real :: 3.0, 10.0, 15.0, 20.0, 20.0, 20.0], 2, .TRUE., &
       &                 150.0, 999.0, 0.687, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 27
       ! California live oak, canyon live oak, blue oak, California black oak, California white/valley oak,
       ! interior live oak, bigleaf maple, other hardwoods / live oak
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 28
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 29
       ! other hardwoods / white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 30
       ! black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 31
       ! other hardwoods / white oak
       &FIRE_SPECIES_ROW(37.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 32
       ! California live oak, canyon live oak, blue oak, California black oak, California white/valley oak,
       ! interior live oak, bigleaf maple, other hardwoods / live oak
       &FIRE_SPECIES_ROW(49.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 33
       ! tanoak, giant chinkapin, quaking aspen, California-laurel, pacific madrone, pacific dogwood
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 34
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 35
       ! pacific madrone, pacific dogwood
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 36
       ! tanoak, giant chinkapin, quaking aspen, California-laurel, pacific madrone, pacific dogwood
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 37
       &FIRE_SPECIES_ROW(36.2, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 3, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 38
       ! bigleaf maple
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 39
       &FIRE_SPECIES_ROW(27.4, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 40
       ! curlleaf mountain-mahogany
       &FIRE_SPECIES_ROW(21.8, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .FALSE., &
       &                 90.0, 1.0, 1.0, [real :: 1.0, 1.0, 1.0, 1.0], 0.0), & ! 41
       ! other softwoods: use LP
       &FIRE_SPECIES_ROW(23.7, 3.0, [real :: 3.0, 10.0, 15.0, 15.0, 15.0, 15.0], 4, .TRUE., &
       &                 100.0, 999.0, 1.235, [real :: 1.0, 0.0, 1.0, 0.0], 0.0), & ! 42
       ! black oak
       &FIRE_SPECIES_ROW(34.9, 1.0, [real :: 1.0, 10.0, 15.0, 15.0, 15.0, 15.0], 2, .FALSE., &
       &                 50.0, 999.0, 1.545, [real :: 1.0, 0.0, 1.0, 0.0], 0.0)] ! 43


contains

  subroutine FMVINIT_SHARED
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case(CFG_VARIANTCD)
    case('AK')
       call SET_FIRE_DEFAULTS(STAND_AK,SPECIES_AK,.true.)
    case('BC')
       call SET_FIRE_DEFAULTS(STAND_BC,SPECIES_BC,.true.)
    case('BM')
       call SET_FIRE_DEFAULTS(STAND_BM,SPECIES_BM,.true.)
    case('CA')
       call SET_FIRE_DEFAULTS(STAND_CA,SPECIES_CA,.true.)
    case('CI')
       call SET_FIRE_DEFAULTS(STAND_CI,SPECIES_CI,.true.)
    case('CR')
       call SET_FIRE_DEFAULTS(STAND_CR,SPECIES_CR,.true.)
    case('CS')
       call SET_FIRE_DEFAULTS(STAND_CS,SPECIES_CS,.false.)
    case('EC')
       call SET_FIRE_DEFAULTS(STAND_EC,SPECIES_EC,.true.)
    case('EM')
       call SET_FIRE_DEFAULTS(STAND_EM,SPECIES_EM,.true.)
    case('IE')
       call SET_FIRE_DEFAULTS(STAND_CI,SPECIES_IE,.true.)
    case('KT')
       call SET_FIRE_DEFAULTS(STAND_CI,SPECIES_KT,.true.)
    case('LS')
       call SET_FIRE_DEFAULTS(STAND_LS,SPECIES_LS,.false.)
    case('NC')
       call SET_FIRE_DEFAULTS(STAND_NC,SPECIES_NC,.true.)
    case('NE')
       call SET_FIRE_DEFAULTS(STAND_NE,SPECIES_NE,.false.)
    case('OC')
       call SET_FIRE_DEFAULTS(STAND_CA,SPECIES_OC,.true.)
    case('ON')
       call SET_FIRE_DEFAULTS(STAND_LS,SPECIES_ON,.false.)
    case('OP')
       call SET_FIRE_DEFAULTS(STAND_BASE,SPECIES_OP,.true.)
    case('PN')
       call SET_FIRE_DEFAULTS(STAND_BASE,SPECIES_PN,.true.)
    case('SN')
       call SET_FIRE_DEFAULTS(STAND_SN,SPECIES_SN,.false.)
    case('TT')
       call SET_FIRE_DEFAULTS(STAND_TT,SPECIES_TT,.true.)
    case('UT')
       call SET_FIRE_DEFAULTS(STAND_CR,SPECIES_UT,.true.)
    case('WC')
       call SET_FIRE_DEFAULTS(STAND_BASE,SPECIES_WC,.true.)
    case('WS')
       call SET_FIRE_DEFAULTS(STAND_NC,SPECIES_WS,.true.)
    case default
       call DISPATCH_UNBOUND('FMVINIT_SHARED')
    end select
  end subroutine FMVINIT_SHARED

  subroutine SET_FIRE_DEFAULTS(DEFAULTS,SPECIES,LIMIT_FALL)
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: DKR, HTR1, HTR2, HTXSFT, LIMBRK, LVWEST, NZERO, OLDICT, OLDICT2, &
         &OLDICTWT, PBSCOR, PBSIZE, PBSMAL, PBSOFT, PBTIME, PRDUFF, PSOFT, SNPRCL, TODUFF
    use FMFCOM_MOD, only: CANCLS, CORFAC, IDRYB, IDRYE, LOWDBH, POTEMP, PREWND, SLCRIT, CCCRIT, &
         &CFIM_ON, CFIM_BD, CFIM_DC, CFIM_INPUT
    implicit none

    type(FIRE_STAND_DEFAULTS), intent(in) :: DEFAULTS
    type(FIRE_SPECIES_ROW), intent(in) :: SPECIES(:)
    logical, intent(in) :: LIMIT_FALL
    type(FIRE_SPECIES_ROW) :: ROW
    integer :: I

    LVWEST = DEFAULTS%LVWEST
    CANCLS = DEFAULTS%CANCLS
    CORFAC = DEFAULTS%CORFAC
    SNPRCL = DEFAULTS%SNPRCL
    LOWDBH = DEFAULTS%LOWDBH

    ! Potential fire temperatures and wind speeds.
    PREWND = DEFAULTS%PREWND
    POTEMP = DEFAULTS%POTEMP

    ! CR/UT apply the large CWD modifier to classes 2–4, including
    ! litter and duff (Brown et al. 1998, CJFR 28:932–936).
    ! TT adjusts the woody size classes only.
    DKR = DEFAULTS%DKR
    I = DEFAULTS%SCALED_SIZE_CLASSES
    DKR(:I,2:4) = DKR(:I,2:4) * 0.45
    PRDUFF = DEFAULTS%PRDUFF
    if (DEFAULTS%PRDUFF == -1.) then
       ! CA/OC set the decay rates during the first FMCBA cycle.
       TODUFF = 0.
    else
       TODUFF = DKR * PRDUFF
    end if

    NZERO = DEFAULTS%NZERO
    LIMBRK = DEFAULTS%LIMBRK
    HTXSFT = DEFAULTS%HTXSFT
    if (DEFAULTS%HTR_BEFORE_SPECIES) then
       HTR1 = DEFAULTS%HTR1
       HTR2 = DEFAULTS%HTR2
    end if
    if (DEFAULTS%RESET_PSOFT) PSOFT(:CFG_MAXSP) = 0.0
    do I = 1,CFG_MAXSP
       call SET_DEFAULT_ROW(SPECIES(I),LIMIT_FALL,ROW)
       call STORE_FIRE_SPECIES_ROW(I,ROW)
    end do
    if (.not.DEFAULTS%HTR_BEFORE_SPECIES) then
       HTR1 = DEFAULTS%HTR1
       HTR2 = DEFAULTS%HTR2
    end if

    ! Post-burn snag fall parameters and old cover class.
    PBSCOR = DEFAULTS%PBSCOR
    PBSOFT = DEFAULTS%PBSOFT
    PBSMAL = DEFAULTS%PBSMAL
    PBSIZE = DEFAULTS%PBSIZE
    PBTIME = DEFAULTS%PBTIME
    OLDICT = DEFAULTS%OLDICT
    if (DEFAULTS%RESET_SECOND_COVER) then
       OLDICT2 = 0
       OLDICTWT(1) = 1.0
       OLDICTWT(2) = 0.0
    end if
    IDRYB = DEFAULTS%IDRYB
    IDRYE = DEFAULTS%IDRYE
    SLCRIT = DEFAULTS%SLCRIT
    if (DEFAULTS%SET_CROWN_CRITERION) CCCRIT = 10.0

    ! BC coarse-fuel ignition model defaults. Other slots retain the
    ! values provided by the rest of the fire model.
    if (DEFAULTS%SET_CFIM) then
       CFIM_ON = .false.
       CFIM_BD = 80.0
       CFIM_DC = 300.0
       CFIM_INPUT(17) = 398.0
       CFIM_INPUT(16) = 3092
       CFIM_INPUT(19) = 5401.0
       CFIM_INPUT(21) = 0.00074
       CFIM_INPUT(23) = 0.10
       CFIM_INPUT(7) = 1.0
       CFIM_INPUT(8) = 150.0
       CFIM_INPUT(9) = 8.0
    end if
  end subroutine SET_FIRE_DEFAULTS

  subroutine SET_DEFAULT_ROW(DEFAULTS,LIMIT_FALL,ROW)
    type(FIRE_SPECIES_ROW), intent(in) :: DEFAULTS
    logical, intent(in) :: LIMIT_FALL
    type(FIRE_SPECIES_ROW), intent(out) :: ROW

    ROW = DEFAULTS
    if (LIMIT_FALL) then
       ! Dead leaf fall cannot exceed the live foliage lifetime. Keep
       ! crown class 2 at or below class 3 in the western forms.
       ROW%TFALL(0) = min(ROW%TFALL(0),ROW%LEAFLF)
       if (ROW%TFALL(2) .gt. ROW%TFALL(3)) ROW%TFALL(2) = ROW%TFALL(3)
    end if

    ! The native density coefficients above are in pounds per cubic foot.
    ROW%V2T = ROW%V2T / 2000.0
  end subroutine SET_DEFAULT_ROW

  ! The component chooser uses these entry points with the donor's
  ! native species number, independently of the receiving CFG_VARIANTCD.
  subroutine FMVINIT_AK_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_AK(I),.true.,ROW)
  end subroutine FMVINIT_AK_SPECIES

  subroutine FMVINIT_BC_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_BC(I),.true.,ROW)
  end subroutine FMVINIT_BC_SPECIES

  subroutine FMVINIT_BM_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_BM(I),.true.,ROW)
  end subroutine FMVINIT_BM_SPECIES

  subroutine FMVINIT_CI_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_CI(I),.true.,ROW)
  end subroutine FMVINIT_CI_SPECIES

  subroutine FMVINIT_CR_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_CR(I),.true.,ROW)
  end subroutine FMVINIT_CR_SPECIES

  subroutine FMVINIT_EC_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_EC(I),.true.,ROW)
  end subroutine FMVINIT_EC_SPECIES

  subroutine FMVINIT_EM_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_EM(I),.true.,ROW)
  end subroutine FMVINIT_EM_SPECIES

  subroutine FMVINIT_IE_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_IE(I),.true.,ROW)
  end subroutine FMVINIT_IE_SPECIES

  subroutine FMVINIT_KT_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_KT(I),.true.,ROW)
  end subroutine FMVINIT_KT_SPECIES

  subroutine FMVINIT_NC_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_NC(I),.true.,ROW)
  end subroutine FMVINIT_NC_SPECIES

  subroutine FMVINIT_TT_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_TT(I),.true.,ROW)
  end subroutine FMVINIT_TT_SPECIES

  subroutine FMVINIT_UT_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_UT(I),.true.,ROW)
  end subroutine FMVINIT_UT_SPECIES

  subroutine FMVINIT_WS_SPECIES(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW

    call SET_DEFAULT_ROW(SPECIES_WS(I),.true.,ROW)
  end subroutine FMVINIT_WS_SPECIES

end module FMVINIT_SHARED_MOD
