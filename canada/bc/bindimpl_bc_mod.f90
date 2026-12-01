!=================================!
!   canada/bc : bindimpl_bc_mod   !
!=================================!
! BC $Id$
! Binds the BC implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_BC first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_BC_MOD
  implicit none
  private
  public :: BINDIMPL_BC

contains

  subroutine BINDIMPL_BC()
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
    use DUBSCR_MOD, only: DUBSCR_ARGS8_BC_BIND
    use DUNN_MOD, only: DUNN_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN20_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use R6CRWD_MOD, only: R6CRWD_BIND
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use BRATIO_VBASE_MOD, only: BRATIO_VBASE
    use CCFCAL_BC_MOD, only: CCFCAL_BC
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_BC_MOD, only: CFVOL_BC
    use CROWN_BC_MOD, only: CRCONS_BC, CROWN_BC
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_METRIC_MOD, only: DBSFMPF_METRIC
    use DBSSTANDIN_METRIC_MOD, only: DBSSTANDIN_METRIC
    use DBSSUMRY_METRIC_MOD, only: DBSSUMRY2_METRIC, DBSSUMRY_METRIC
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_METRIC_MOD, only: DISPLY_METRIC
    use DUBSCR_BC_MOD, only: DUBSCR_BC
    use DUNN_IE_MOD, only: DUNN_IE
    use FINDAG_IE_MOD, only: FINDAG_IE
    use FORKOD_BC_MOD, only: FORKOD_BC
    use FVSSTD_METRIC_MOD, only: FVSSTD_METRIC
    use GRINIT_BC_MOD, only: GRINIT_BC
    use HABTYP_BC_MOD, only: HABTYP_BC
    use HTGF_BC_MOD, only: HTCONS_BC, HTGF_BC
    use INITRE_BC_MOD, only: INITRE_BC
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use R6CRWD_BC_MOD, only: R6CRWD_BC
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_BC_MOD, only: SITSET_BC
    use SPCTRN_BC_MOD, only: SPCTRN_BC
    use SUMOUT_METRIC_MOD, only: SUMOUT_METRIC
    implicit none

    call BRATIO_BIND(BRATIO_VBASE)
    call CCFCAL_BIND(CCFCAL_BC)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_BC)
    call CRCONS_BIND(CRCONS_BC)
    call CROWN_BIND(CROWN_BC)
    call AUTSTK_BIND(AUTSTK_IE)
    call CLSSTK_BIND(CLSSTK_IE)
    call CUTSTK_BIND(CUTSTK_IE)
    call CWCALC_BIND(CWCALC_VIE)
    call DBSFMPF_BIND(DBSFMPF_METRIC)
    call DBSSTANDIN_BIND(DBSSTANDIN_METRIC)
    call DBSSUMRY2_BIND(DBSSUMRY2_METRIC)
    call DBSSUMRY_ARGS28_BIND(DBSSUMRY_METRIC)
    call DGBND_BIND(DGBND_IE)
    call DISPLY_BIND(DISPLY_METRIC)
    call DUBSCR_ARGS8_BC_BIND(DUBSCR_BC)
    call DUNN_BIND(DUNN_IE)
    call FINDAG_BIND(FINDAG_IE)
    call FORKOD_BIND(FORKOD_BC)
    call FVSSTD_BIND(FVSSTD_METRIC)
    call GRINIT_BIND(GRINIT_BC)
    call HABTYP_LEN20_BIND(HABTYP_BC)
    call HTCONS_BIND(HTCONS_BC)
    call HTGF_BIND(HTGF_BC)
    call INITRE_BIND(INITRE_BC)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call R6CRWD_BIND(R6CRWD_BC)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_BC)
    call SPCTRN_BIND(SPCTRN_BC)
    call SUMOUT_BIND(SUMOUT_METRIC)
  end subroutine BINDIMPL_BC

end module BINDIMPL_BC_MOD
