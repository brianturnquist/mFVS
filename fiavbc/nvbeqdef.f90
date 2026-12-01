!=======================!
!   fiavbc : nvbeqdef   !
!=======================!
! External compatibility wrapper for NVBEQDEF_MOD's NVBEQDEF (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine NVBEQDEF(SPCD,VOLEQ)
  use NVBEQDEF_MOD, only: NVBEQDEF_CHECKED => NVBEQDEF
  implicit none
  integer :: SPCD
  character(len=11) :: VOLEQ
  call NVBEQDEF_CHECKED(SPCD,VOLEQ)
  return
end subroutine NVBEQDEF
