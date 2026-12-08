!=======================!
!   dispatch : sitset   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for SITSET (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! CA and OC share SITSET_CALIFORNIA, PN and WC share SITSET_PACIFIC,
! and TT and UT share SITSET_TETONS_UTAH. The other variants keep their
! native SITSET procedures.
module SITSET_MOD
  implicit none
  private

  public :: SITSET, SITSET_BIND

  public :: SITSET_IFACE

  abstract interface
    subroutine SITSET_IFACE()
      implicit none
    end subroutine SITSET_IFACE
  end interface

  procedure(SITSET_IFACE), pointer :: SITSET_IMPL => null()

contains

  subroutine SITSET_BIND(IMPL)
    procedure(SITSET_IFACE) :: IMPL
    SITSET_IMPL => IMPL
  end subroutine SITSET_BIND

  subroutine SITSET()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(SITSET_IMPL)) call DISPATCH_UNBOUND('SITSET')
    call SITSET_IMPL()
  end subroutine SITSET

end module SITSET_MOD
