!==========================!
!   fire/base : fmsvtobj   !
!==========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSVTOBJ_MOD's FMSVTOBJ (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSVTOBJ(IFTYP)
  use FMSVTOBJ_MOD, only: FMSVTOBJ_CHECKED => FMSVTOBJ
  implicit none
  integer :: IFTYP
  call FMSVTOBJ_CHECKED(IFTYP)
  return
end subroutine FMSVTOBJ
