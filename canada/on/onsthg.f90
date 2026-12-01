!========================!
!   canada/on : onsthg   !
!========================!
! CANADA-ON $Id$
! External compatibility wrapper for ONSTHG_MOD's ONSTHG (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine ONSTHG(HTG,ISPC,D,HT,SI,BAL)
  use ONSTHG_MOD, only: ONSTHG_CHECKED => ONSTHG
  implicit none
  real :: HTG
  integer :: ISPC
  real :: D
  real :: HT
  real :: SI
  real :: BAL
  call ONSTHG_CHECKED(HTG,ISPC,D,HT,SI,BAL)
  return
end subroutine ONSTHG
