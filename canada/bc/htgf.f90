!======================================!
!   Compute large tree height growth   !
!======================================!
! CANADA-BC $Id$
! External compatibility wrapper for HTGF_BC_MOD's V3HTG (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function V3HTG(ISPC,HT,DBH,DG)
  use HTGF_BC_MOD, only: V3HTG_CHECKED => V3HTG
  implicit none
  integer :: ISPC
  real :: HT
  real :: DBH
  real :: DG
  real :: V3HTG
  V3HTG = V3HTG_CHECKED(ISPC,HT,DBH,DG)
  return
end function V3HTG
