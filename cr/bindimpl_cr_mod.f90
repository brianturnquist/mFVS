!==========================!
!   cr : bindimpl_cr_mod   !
!==========================!
! CR $Id$
! Binds the CR implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_CR first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_CR_MOD
  implicit none
  private
  public :: BINDIMPL_CR

contains

  subroutine BINDIMPL_CR()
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
    use DUBSCR_MOD, only: DUBSCR_ARGS6_BIND
    use DUNN_MOD, only: DUNN_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FNDAG_MOD, only: FNDAG_ARGS7_BIND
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
    use RCON_MOD, only: RCON_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use VARMRT_MOD, only: VARMRT_ARGS3_BIND
    use BADIST_CR_MOD, only: BADIST_CR
    use BFVOL_WC_MOD, only: BFVOL_WC
    use BRATIO_CR_MOD, only: BRATIO_CR
    use CCFCAL_CR_MOD, only: CCFCAL_CR
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_CR_MOD, only: CRCONS_CR, CROWN_CR
    use CUTSTK_CR_MOD, only: AUTSTK_CR, CLSSTK_CR, CUTSTK_CR
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_CR_MOD, only: DUBSCR_CR
    use DUNN_IE_MOD, only: DUNN_IE
    use FINDAG_CR_MOD, only: FINDAG_CR
    use FNDAG_CR_MOD, only: FNDAG_CR
    use FORKOD_CR_MOD, only: FORKOD_CR
    use FORMCL_BASE_MOD, only: FORMCL_BASE
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_CR_MOD, only: GRINIT_CR
    use HABTYP_CR_MOD, only: HABTYP_CR
    use HTGF_CR_MOD, only: HTCONS_CR, HTGF_CR
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_VBASE_MOD, only: LOGS_VBASE
    use MAICAL_CR_MOD, only: MAICAL_CR
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use RCON_IE_MOD, only: RCON_IE
    use SITSET_CR_MOD, only: SITSET_CR
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    use VARMRT_CR_MOD, only: VARMRT_CR
    implicit none

    call BADIST_BIND(BADIST_CR)
    call BFVOL_BIND(BFVOL_WC)
    call BRATIO_BIND(BRATIO_CR)
    call CCFCAL_BIND(CCFCAL_CR)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_CR)
    call CROWN_BIND(CROWN_CR)
    call AUTSTK_BIND(AUTSTK_CR)
    call CLSSTK_BIND(CLSSTK_CR)
    call CUTSTK_BIND(CUTSTK_CR)
    call CWCALC_BIND(CWCALC_VIE)
    call DBSFMPF_BIND(DBSFMPF_VDBSQLITE)
    call DBSSTANDIN_BIND(DBSSTANDIN_VDBSQLITE)
    call DBSSUMRY2_BIND(DBSSUMRY2_VDBSQLITE)
    call DBSSUMRY_ARGS30_BIND(DBSSUMRY_VDBSQLITE)
    call DGBND_BIND(DGBND_IE)
    call DISPLY_BIND(DISPLY_VBASE)
    call DUBSCR_ARGS6_BIND(DUBSCR_CR)
    call DUNN_BIND(DUNN_IE)
    call FINDAG_BIND(FINDAG_CR)
    call FNDAG_ARGS7_BIND(FNDAG_CR)
    call FORKOD_BIND(FORKOD_CR)
    call FORMCL_BIND(FORMCL_BASE)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_CR)
    call HABTYP_LEN10_BIND(HABTYP_CR)
    call HTCONS_BIND(HTCONS_CR)
    call HTGF_BIND(HTGF_CR)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS7_BIND(LOGS_VBASE)
    call MAICAL_BIND(MAICAL_CR)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call RCON_BIND(RCON_IE)
    call SITSET_BIND(SITSET_CR)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
    call VARMRT_ARGS3_BIND(VARMRT_CR)
  end subroutine BINDIMPL_CR

end module BINDIMPL_CR_MOD
