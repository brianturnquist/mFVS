!==========================!
!   ie : bindimpl_ie_mod   !
!==========================!
! IE $Id$
! Binds the IE implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_IE first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_IE_MOD
  implicit none
  private
  public :: BINDIMPL_IE

contains

  subroutine BINDIMPL_IE()
    use BADIST_MOD, only: BADIST_BIND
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
    use DBSSUMRY_MOD, only: DBSSUMRY2_BIND, DBSSUMRY_ARGS30_BIND
    use DGBND_MOD, only: DGBND_BIND
    use DISPLY_MOD, only: DISPLY_BIND
    use DUBSCR_MOD, only: DUBSCR_ARGS8_BIND
    use DUNN_MOD, only: DUNN_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS7_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use PVREF1_MOD, only: PVREF1_ARGS6_BIND
    use R6CRWD_MOD, only: R6CRWD_BIND
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use BADIST_CR_MOD, only: BADIST_CR
    use BFVOL_IE_MOD, only: BFVOL_IE
    use BRATIO_VBASE_MOD, only: BRATIO_VBASE
    use CCFCAL_IE_MOD, only: CCFCAL_IE
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_IE_MOD, only: CRCONS_IE, CROWN_IE
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_IE_MOD, only: DUBSCR_IE
    use DUNN_IE_MOD, only: DUNN_IE
    use FINDAG_IE_MOD, only: FINDAG_IE
    use FORKOD_IE_MOD, only: FORKOD_IE
    use FORMCL_IE_MOD, only: FORMCL_IE
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_IE_MOD, only: GRINIT_IE
    use HABTYP_IE_MOD, only: HABTYP_IE
    use HTGF_IE_MOD, only: HTCONS_IE, HTGF_IE
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_VBASE_MOD, only: LOGS_VBASE
    use MAICAL_IE_MOD, only: MAICAL_IE
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use PVREF1_IE_MOD, only: PVREF1_IE
    use R6CRWD_VSO_MOD, only: R6CRWD_VSO
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_IE_MOD, only: SITSET_IE
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    implicit none

    call BADIST_BIND(BADIST_CR)
    call BFVOL_BIND(BFVOL_IE)
    call BRATIO_BIND(BRATIO_VBASE)
    call CCFCAL_BIND(CCFCAL_IE)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_IE)
    call CROWN_BIND(CROWN_IE)
    call AUTSTK_BIND(AUTSTK_IE)
    call CLSSTK_BIND(CLSSTK_IE)
    call CUTSTK_BIND(CUTSTK_IE)
    call CWCALC_BIND(CWCALC_VIE)
    call DBSFMPF_BIND(DBSFMPF_VDBSQLITE)
    call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
    call DBSSUMRY2_BIND(DBSSUMRY2_VDBSQLITE)
    call DBSSUMRY_ARGS30_BIND(DBSSUMRY_VDBSQLITE)
    call DGBND_BIND(DGBND_IE)
    call DISPLY_BIND(DISPLY_VBASE)
    call DUBSCR_ARGS8_BIND(DUBSCR_IE)
    call DUNN_BIND(DUNN_IE)
    call FINDAG_BIND(FINDAG_IE)
    call FORKOD_BIND(FORKOD_IE)
    call FORMCL_BIND(FORMCL_IE)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_IE)
    call HABTYP_LEN10_BIND(HABTYP_IE)
    call HTCONS_BIND(HTCONS_IE)
    call HTGF_BIND(HTGF_IE)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_VBASE)
    call MAICAL_BIND(MAICAL_IE)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call PVREF1_ARGS6_BIND(PVREF1_IE)
    call R6CRWD_BIND(R6CRWD_VSO)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_IE)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
  end subroutine BINDIMPL_IE

end module BINDIMPL_IE_MOD
