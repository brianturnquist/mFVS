!==========================!
!   fire/base : fmsvtree   !
!==========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSVTREE_MOD's FMSVTREE (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSVTREE(NOUT,ISVOBJ)
  use FMSVTREE_MOD, only: FMSVTREE_CHECKED => FMSVTREE
  implicit none
  integer :: NOUT
  integer :: ISVOBJ
  call FMSVTREE_CHECKED(NOUT,ISVOBJ)
  return
end subroutine FMSVTREE
