!==========================!
!   nc : bindimpl_nc_mod   !
!==========================!
! NC $Id$
! Binds the NC implementations of the dispatched equation families (MOD12 +
! SP10) to their dispatchers in dispatch/. BLKINIT calls BINDIMPL_NC first,
! when the program or library is loaded, so every dispatcher is bound before
! any model routine runs. Each binding is checked: the implementation must
! have the interface the dispatcher declares.
module BINDIMPL_NC_MOD
  implicit none
  private
  public :: BINDIMPL_NC

contains

  subroutine BINDIMPL_NC()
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
    use DUNN_MOD, only: DUNN_BIND, GETDUNN_BIND
    use ECOCLS_MOD, only: ECOCLS_BIND
    use FINDAG_MOD, only: FINDAG_BIND
    use FORKOD_MOD, only: FORKOD_BIND
    use FORMCL_MOD, only: FORMCL_BIND
    use FVSSTD_MOD, only: FVSSTD_BIND
    use GRINIT_MOD, only: GRINIT_BIND
    use HABTYP_MOD, only: HABTYP_LEN10_BIND
    use HTCALC_MOD, only: HTCALC_ARGS6_BIND
    use HTGF_MOD, only: HTCONS_BIND, HTGF_BIND
    use INITRE_MOD, only: INITRE_BIND
    use LOGS_MOD, only: LOGS_ARGS10_BIND
    use MAICAL_MOD, only: MAICAL_BIND
    use MORTS_MOD, only: MORCON_BIND, MORTS_BIND
    use R6CRWD_MOD, only: R6CRWD_BIND
    use RCON_MOD, only: RCON_BIND
    use SICHG_MOD, only: SICHG_ARGS4_BIND
    use SITSET_MOD, only: SITSET_BIND
    use SPCTRN_MOD, only: SPCTRN_BIND
    use SUMOUT_MOD, only: SUMOUT_BIND
    use BFVOL_NC_MOD, only: BFVOL_NC
    use BRATIO_NC_MOD, only: BRATIO_NC
    use CCFCAL_NC_MOD, only: CCFCAL_NC
    use CFTOPK_IE_MOD, only: CFTOPK_IE
    use CFVOL_IE_MOD, only: CFVOL_IE
    use CROWN_NC_MOD, only: CRCONS_NC, CROWN_NC
    use CUTSTK_IE_MOD, only: AUTSTK_IE, CLSSTK_IE, CUTSTK_IE
    use CWCALC_VIE_MOD, only: CWCALC_VIE
    use DBSFMPF_VDBSQLITE_MOD, only: DBSFMPF_VDBSQLITE
    use DBSSTANDIN_VDBSQLITE_MOD, only: DBSSTANDIN_VDBSQLITE
    use DBSSUMRY_VDBSQLITE_MOD, only: DBSSUMRY2_VDBSQLITE, DBSSUMRY_VDBSQLITE
    use DGBND_IE_MOD, only: DGBND_IE
    use DISPLY_VBASE_MOD, only: DISPLY_VBASE
    use DUBSCR_NC_MOD, only: DUBSCR_NC
    use DUNN_VBASE_MOD, only: DUNN_VBASE, GETDUNN_VBASE
    use ECOCLS_NC_MOD, only: ECOCLS_NC
    use FINDAG_NC_MOD, only: FINDAG_NC
    use FORKOD_NC_MOD, only: FORKOD_NC
    use FORMCL_NC_MOD, only: FORMCL_NC
    use FVSSTD_VBASE_MOD, only: FVSSTD_VBASE
    use GRINIT_NC_MOD, only: GRINIT_NC
    use HABTYP_NC_MOD, only: HABTYP_NC
    use HTCALC_NC_MOD, only: HTCALC_NC
    use HTGF_NC_MOD, only: HTCONS_NC, HTGF_NC
    use INITRE_VBASE_MOD, only: INITRE_VBASE
    use LOGS_NC_MOD, only: LOGS_NC
    use MAICAL_KT_MOD, only: MAICAL_KT
    use MORTS_VBASE_MOD, only: MORCON_VBASE, MORTS_VBASE
    use R6CRWD_VSO_MOD, only: R6CRWD_VSO
    use RCON_IE_MOD, only: RCON_IE
    use SICHG_NC_MOD, only: SICHG_NC
    use SITSET_NC_MOD, only: SITSET_NC
    use SPCTRN_VIE_MOD, only: SPCTRN_VIE
    use SUMOUT_VBASE_MOD, only: SUMOUT_VBASE
    implicit none

    call BFVOL_BIND(BFVOL_NC)
    call BRATIO_BIND(BRATIO_NC)
    call CCFCAL_BIND(CCFCAL_NC)
    call CFTOPK_BIND(CFTOPK_IE)
    call CFVOL_BIND(CFVOL_IE)
    call CRCONS_BIND(CRCONS_NC)
    call CROWN_BIND(CROWN_NC)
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
    call DUBSCR_ARGS8_BIND(DUBSCR_NC)
    call DUNN_BIND(DUNN_VBASE)
    call GETDUNN_BIND(GETDUNN_VBASE)
    call ECOCLS_BIND(ECOCLS_NC)
    call FINDAG_BIND(FINDAG_NC)
    call FORKOD_BIND(FORKOD_NC)
    call FORMCL_BIND(FORMCL_NC)
    call FVSSTD_BIND(FVSSTD_VBASE)
    call GRINIT_BIND(GRINIT_NC)
    call HABTYP_LEN10_BIND(HABTYP_NC)
    call HTCALC_ARGS6_BIND(HTCALC_NC)
    call HTCONS_BIND(HTCONS_NC)
    call HTGF_BIND(HTGF_NC)
    call INITRE_BIND(INITRE_VBASE)
    call LOGS_ARGS10_BIND(LOGS_NC)
    call MAICAL_BIND(MAICAL_KT)
    call MORCON_BIND(MORCON_VBASE)
    call MORTS_BIND(MORTS_VBASE)
    call R6CRWD_BIND(R6CRWD_VSO)
    call RCON_BIND(RCON_IE)
    call SICHG_ARGS4_BIND(SICHG_NC)
    call SITSET_BIND(SITSET_NC)
    call SPCTRN_BIND(SPCTRN_VIE)
    call SUMOUT_BIND(SUMOUT_VBASE)
  end subroutine BINDIMPL_NC

end module BINDIMPL_NC_MOD
