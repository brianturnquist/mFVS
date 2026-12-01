!=============================!
!   fire/base : fmphotocode   !
!=============================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMPHOTOCODE_MOD's FMPHOTOCODE (SP11 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine FMPHOTOCODE(FOTOREF,CFOTOCODE,FOTOCODE,ICALL)
  use FMPHOTOCODE_MOD, only: FMPHOTOCODE_CHECKED => FMPHOTOCODE
  implicit none
  integer :: FOTOREF
  character(len=13) :: CFOTOCODE
  integer :: FOTOCODE
  integer :: ICALL
  call FMPHOTOCODE_CHECKED(FOTOREF,CFOTOCODE,FOTOCODE,ICALL)
  return
end subroutine FMPHOTOCODE
