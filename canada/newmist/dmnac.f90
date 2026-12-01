!============================!
!   canada/newmist : dmnac   !
!============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMNAC_MOD's DMNAC (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine DMNAC(A,B)
  use DMNAC_MOD, only: DMNAC_CHECKED => DMNAC
  implicit none
  real :: A
  real :: B
  call DMNAC_CHECKED(A,B)
  return
end subroutine DMNAC
