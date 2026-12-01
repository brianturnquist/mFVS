!====================!
!   vcovr : cvcbms   !
!====================!
! VCOVR $Id$
! External compatibility wrapper for CVCBMS_MOD's CVCBMS (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVCBMS(LTHIN)
  use CVCBMS_MOD, only: CVCBMS_CHECKED => CVCBMS
  implicit none
  logical :: LTHIN
  call CVCBMS_CHECKED(LTHIN)
  return
end subroutine CVCBMS
