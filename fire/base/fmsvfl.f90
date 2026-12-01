!========================!
!   fire/base : fmsvfl   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrappers for FMSVFL_MOD's FMSVFL and FMGETFL (SP11 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine FMSVFL(NOUT)
  use FMSVFL_MOD, only: FMSVFL_CHECKED => FMSVFL
  implicit none
  integer :: NOUT
  call FMSVFL_CHECKED(NOUT)
  return
end subroutine FMSVFL

subroutine FMGETFL(ASIZE,FLINE)
  use FMSVFL_MOD, only: FMGETFL_CHECKED => FMGETFL
  implicit none
  integer :: ASIZE
  real :: FLINE(ASIZE)
  call FMGETFL_CHECKED(ASIZE,FLINE)
  return
end subroutine FMGETFL
