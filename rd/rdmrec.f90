!=================!
!   rd : rdmrec   !
!=================!
! RD $Id$
! External compatibility wrapper for RDMREC_MOD's RDMREC (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDMREC(ITYP,I,KSP,OAMOVE)
  use RDMREC_MOD, only: RDMREC_CHECKED => RDMREC
  implicit none
  integer :: ITYP
  integer :: I
  integer :: KSP
  real :: OAMOVE(3)
  call RDMREC_CHECKED(ITYP,I,KSP,OAMOVE)
  return
end subroutine RDMREC
