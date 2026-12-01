!===========================!
!   dispatch : spctrn_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for SPCTRN_MOD's SPCTRN (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine SPCTRN(SPCIN,ISPC1)
  use SPCTRN_MOD, only: SPCTRN_CHECKED => SPCTRN
  implicit none
  character(len=*) :: SPCIN
  integer :: ISPC1
  call SPCTRN_CHECKED(SPCIN,ISPC1)
  return
end subroutine SPCTRN
