!=======================!
!   dispatch : balmod   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for BALMOD (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: BALMOD_CS (CS); BALMOD_LS (LS); BALMOD_NE (NE); BALMOD_ON
! (ON). BALMOD has implementations with different argument lists, so its name
! is a generic interface with one specific per argument list and no legacy
! external symbol; each variant binds only the specific its implementation
! has.
module BALMOD_MOD
  implicit none
  private

  public :: BALMOD, BALMOD_ARGS3_BIND, BALMOD_ARGS6_BIND

  abstract interface
    subroutine BALMOD_ARGS3_IFACE(ISPC,D,GMOD)
      implicit none
      integer :: ISPC
      real :: D
      real :: GMOD
    end subroutine BALMOD_ARGS3_IFACE
    subroutine BALMOD_ARGS6_IFACE(ISPC,D,BA,RMSQD,GM,DEBUG)
      implicit none
      integer :: ISPC
      real :: D
      real :: BA
      real :: RMSQD
      real :: GM
      logical :: DEBUG
    end subroutine BALMOD_ARGS6_IFACE
  end interface

  procedure(BALMOD_ARGS3_IFACE), pointer :: BALMOD_ARGS3_IMPL => null()
  procedure(BALMOD_ARGS6_IFACE), pointer :: BALMOD_ARGS6_IMPL => null()

  interface BALMOD
    module procedure BALMOD_ARGS3
    module procedure BALMOD_ARGS6
  end interface

contains

  subroutine BALMOD_ARGS3_BIND(IMPL)
    procedure(BALMOD_ARGS3_IFACE) :: IMPL
    BALMOD_ARGS3_IMPL => IMPL
  end subroutine BALMOD_ARGS3_BIND

  subroutine BALMOD_ARGS3(ISPC,D,GMOD)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: GMOD
    if (.not.associated(BALMOD_ARGS3_IMPL)) call DISPATCH_UNBOUND('BALMOD')
    call BALMOD_ARGS3_IMPL(ISPC,D,GMOD)
  end subroutine BALMOD_ARGS3

  subroutine BALMOD_ARGS6_BIND(IMPL)
    procedure(BALMOD_ARGS6_IFACE) :: IMPL
    BALMOD_ARGS6_IMPL => IMPL
  end subroutine BALMOD_ARGS6_BIND

  subroutine BALMOD_ARGS6(ISPC,D,BA,RMSQD,GM,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: BA
    real :: RMSQD
    real :: GM
    logical :: DEBUG
    if (.not.associated(BALMOD_ARGS6_IMPL)) call DISPATCH_UNBOUND('BALMOD')
    call BALMOD_ARGS6_IMPL(ISPC,D,BA,RMSQD,GM,DEBUG)
  end subroutine BALMOD_ARGS6

end module BALMOD_MOD
