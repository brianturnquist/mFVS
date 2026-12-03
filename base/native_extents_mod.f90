!=================================================!
!   Native dimensions of the variant model tables  !
!=================================================!
!     COMPILE-TIME LENGTHS FOR COEFFICIENTS WITH ONE ENTRY PER NATIVE
!     SPECIES, SPROUTING SPECIES OR FOREST CODE. THESE TABLES ARE
!     COMPILED IN EVERY BUILD, EVEN WHEN THEIR VARIANT IS INACTIVE.
module NATIVE_EXTENTS_MOD
  implicit none

  integer, parameter :: MAXSP_AK = 23, NSPSPE_AK = 9, MXFRCDS_AK = 20
  integer, parameter :: MAXSP_BC = 15, NSPSPE_BC = 4, MXFRCDS_BC = 20
  integer, parameter :: MAXSP_BM = 18, NSPSPE_BM = 3, MXFRCDS_BM = 20
  integer, parameter :: MAXSP_CA = 50, NSPSPE_CA = 25, MXFRCDS_CA = 20
  integer, parameter :: MAXSP_CI = 19, NSPSPE_CI = 3, MXFRCDS_CI = 20
  integer, parameter :: MAXSP_CR = 38, NSPSPE_CR = 11, MXFRCDS_CR = 23
  integer, parameter :: MAXSP_CS = 96, NSPSPE_CS = 87, MXFRCDS_CS = 20
  integer, parameter :: MAXSP_EC = 32, NSPSPE_EC = 11, MXFRCDS_EC = 20
  integer, parameter :: MAXSP_EM = 19, NSPSPE_EM = 7, MXFRCDS_EM = 20
  integer, parameter :: MAXSP_IE = 23, NSPSPE_IE = 5, MXFRCDS_IE = 20
  integer, parameter :: MAXSP_KT = 11, NSPSPE_KT = 1, MXFRCDS_KT = 20
  integer, parameter :: MAXSP_LS = 68, NSPSPE_LS = 52, MXFRCDS_LS = 20
  integer, parameter :: MAXSP_NC = 12, NSPSPE_NC = 4, MXFRCDS_NC = 20
  integer, parameter :: MAXSP_NE = 108, NSPSPE_NE = 82, MXFRCDS_NE = 20
  integer, parameter :: MAXSP_OC = 50, NSPSPE_OC = 25, MXFRCDS_OC = 20
  integer, parameter :: MAXSP_ON = 72, NSPSPE_ON = 52, MXFRCDS_ON = 20
  integer, parameter :: MAXSP_OP = 39, NSPSPE_OP = 14, MXFRCDS_OP = 20
  integer, parameter :: MAXSP_PN = 39, NSPSPE_PN = 14, MXFRCDS_PN = 20
  integer, parameter :: MAXSP_SN = 90, NSPSPE_SN = 72, MXFRCDS_SN = 20
  integer, parameter :: MAXSP_SO = 33, NSPSPE_SO = 11, MXFRCDS_SO = 20
  integer, parameter :: MAXSP_TT = 18, NSPSPE_TT = 4, MXFRCDS_TT = 20
  integer, parameter :: MAXSP_UT = 24, NSPSPE_UT = 6, MXFRCDS_UT = 20
  integer, parameter :: MAXSP_WC = 39, NSPSPE_WC = 14, MXFRCDS_WC = 20
  integer, parameter :: MAXSP_WS = 43, NSPSPE_WS = 14, MXFRCDS_WS = 20

end module NATIVE_EXTENTS_MOD
