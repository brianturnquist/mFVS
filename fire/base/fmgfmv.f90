!========================!
!   fire/base : fmgfmv   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMGFMV_MOD's FMGFMV (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMGFMV(IYR,IFMD)
  use FMGFMV_MOD, only: FMGFMV_CHECKED => FMGFMV
  implicit none
  integer :: IYR
  integer :: IFMD
  call FMGFMV_CHECKED(IYR,IFMD)
  return
end subroutine FMGFMV
