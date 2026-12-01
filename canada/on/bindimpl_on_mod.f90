!=================================!
!   canada/on : bindimpl_on_mod   !
!=================================!
! ON $Id$
! Binds the ON implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_ON first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_ON_MOD
  implicit none
  private
  public :: BINDIMPL_ON

contains

  subroutine BINDIMPL_ON()
    use BALMOD_MOD, only: BALMOD_ARGS6_BIND
    use BFVOL_MOD, only: BFVOL_BIND
    use BRATIO_MOD, only: BRATIO_BIND
    use CCFCAL_MOD, only: CCFCAL_BIND
    use CFTOPK_MOD, only: CFTOPK_BIND
    use CFVOL_MOD, only: CFVOL_BIND
    use CROWN_MOD, only: CRCONS_BIND, CROWN_BIND
    use CUTSTK_MOD, only: AUTSTK_BIND, CLSSTK_BIND, CUTSTK_BIND
    use CWCALC_MOD, only: CWCALC_BIND
    use DBSFMPF_MOD, only: DBSFMPF_BIND
    use DBSSTANDIN_MOD, only: DBSSTANDIN_BIND
    use DBSSUMRY_MOD, only: DBSSUMRY2_BIND, DBSSUMRY_ARGS28_BIND
    use DGBND_MOD, only: DGBND_BIND
    use DISPLY_MOD, only: DISPLY_BIND
    use DUNN_MOD, only: DUNN_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTCALC_MOD, only: HTCALC_ARGS14_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use NBOLT_MOD, only: NBOLT_BIND
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use VARMRT_MOD, only: VARMRT_ARGS4_BIND
    use BALMOD_ON_MOD, only: BALMOD_ON
    use BFVOL_LS_MOD, only: BFVOL_LS
    use BRATIO_ON_MOD, only: BRATIO_ON
    use CCFCAL_LS_MOD, only: CCFCAL_LS
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_LS_MOD, only: CFVOL_LS
    use CROWN_ON_MOD, only: CRCONS_ON, CROWN_ON
    use CUTSTK_ON_MOD, only: AUTSTK_ON, CLSSTK_ON, CUTSTK_ON
    use CWCALC_LS_MOD, only: CWCALC_LS
    use DBSFMPF_METRIC_MOD, only: DBSFMPF_METRIC
    use DBSSTANDIN_METRIC_MOD, only: DBSSTANDIN_METRIC
    use DBSSUMRY_METRIC_MOD, only: DBSSUMRY2_METRIC, DBSSUMRY_METRIC
    use DGBND_ON_MOD, only: DGBND_ON
    use DISPLY_METRIC_MOD, only: DISPLY_METRIC
    use DUNN_ON_MOD, only: DUNN_ON
    use FINDAG_ON_MOD, only: FINDAG_ON
    use FORKOD_ON_MOD, only: FORKOD_ON
    use FORMCL_BASE_MOD, only: FORMCL_BASE
    use FVSSTD_METRIC_MOD, only: FVSSTD_METRIC
    use GRINIT_ON_MOD, only: GRINIT_ON
    use HABTYP_AK_MOD, only: HABTYP_AK
    use HTCALC_ON_MOD, only: HTCALC_ON
    use HTGF_ON_MOD, only: HTCONS_ON, HTGF_ON
    use INITRE_ON_MOD, only: INITRE_ON
    use MAICAL_KT_MOD, only: MAICAL_KT
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use NBOLT_ON_MOD, only: NBOLT_ON
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_ON_MOD, only: SITSET_ON
    use SPCTRN_ON_MOD, only: SPCTRN_ON
    use SUMOUT_METRIC_MOD, only: SUMOUT_METRIC
    use VARMRT_ON_MOD, only: VARMRT_ON
    implicit none

    call BALMOD_ARGS6_BIND(BALMOD_ON)
    call BFVOL_BIND(BFVOL_LS)
    call BRATIO_BIND(BRATIO_ON)
    call CCFCAL_BIND(CCFCAL_LS)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_LS)
    call CRCONS_BIND(CRCONS_ON)
    call CROWN_BIND(CROWN_ON)
    call AUTSTK_BIND(AUTSTK_ON)
    call CLSSTK_BIND(CLSSTK_ON)
    call CUTSTK_BIND(CUTSTK_ON)
    call CWCALC_BIND(CWCALC_LS)
    call DBSFMPF_BIND(DBSFMPF_METRIC)
    call DBSSTANDIN_BIND(DBSSTANDIN_METRIC)
    call DBSSUMRY2_BIND(DBSSUMRY2_METRIC)
    call DBSSUMRY_ARGS28_BIND(DBSSUMRY_METRIC)
    call DGBND_BIND(DGBND_ON)
    call DISPLY_BIND(DISPLY_METRIC)
    call DUNN_BIND(DUNN_ON)
    call FINDAG_BIND(FINDAG_ON)
    call FORKOD_BIND(FORKOD_ON)
    call FORMCL_BIND(FORMCL_BASE)
    call FVSSTD_BIND(FVSSTD_METRIC)
    call GRINIT_BIND(GRINIT_ON)
    call HABTYP_LEN10_BIND(HABTYP_AK)
    call HTCALC_ARGS14_BIND(HTCALC_ON)
    call HTCONS_BIND(HTCONS_ON)
    call HTGF_BIND(HTGF_ON)
    call INITRE_BIND(INITRE_ON)
    call MAICAL_BIND(MAICAL_KT)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call NBOLT_BIND(NBOLT_ON)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_ON)
    call SPCTRN_BIND(SPCTRN_ON)
    call SUMOUT_BIND(SUMOUT_METRIC)
    call VARMRT_ARGS4_BIND(VARMRT_ON)
  end subroutine BINDIMPL_ON

end module BINDIMPL_ON_MOD
