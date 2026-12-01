!=============================!
!   canada/newmist : dmauto   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMAUTO_MOD's DMAUTO (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMAUTO(TRGDMR,RQ,D,S)
  use DMAUTO_MOD, only: DMAUTO_CHECKED => DMAUTO
  implicit none
  integer :: TRGDMR
  integer :: RQ
  real :: D(0:6)
  real :: S(0:6)
  call DMAUTO_CHECKED(TRGDMR,RQ,D,S)
  return
end subroutine DMAUTO
