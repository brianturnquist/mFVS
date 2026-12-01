!========================!
!   fire/base : fmsadd   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSADD_MOD's FMSADD (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSADD(YEAR,ITYP)
  use FMSADD_MOD, only: FMSADD_CHECKED => FMSADD
  implicit none
  integer :: YEAR
  integer :: ITYP
  call FMSADD_CHECKED(YEAR,ITYP)
  return
end subroutine FMSADD
