!======================!
!   dispatch : fndag   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for FNDAG (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FNDAG_CR (CR); FNDAG_UT (TT, UT). FNDAG has implementations
! with different argument lists, so its name is a generic interface with one
! specific per argument list and no legacy external symbol; each variant binds
! only the specific its implementation has.
module FNDAG_MOD
  implicit none
  private

  public :: FNDAG, FNDAG_ARGS5_BIND, FNDAG_ARGS7_BIND

  abstract interface
    subroutine FNDAG_ARGS5_IFACE(TAGE,SITE,RHT,BAUTBA,DEBUG)
      implicit none
      real :: TAGE
      real :: SITE
      real :: RHT
      real :: BAUTBA
      logical :: DEBUG
    end subroutine FNDAG_ARGS5_IFACE
    subroutine FNDAG_ARGS7_IFACE(I,TAGE,SITE,RHT,BAUTBA,ISPC,DEBUG)
      implicit none
      integer :: I
      real :: TAGE
      real :: SITE
      real :: RHT
      real :: BAUTBA
      integer :: ISPC
      logical :: DEBUG
    end subroutine FNDAG_ARGS7_IFACE
  end interface

  procedure(FNDAG_ARGS5_IFACE), pointer :: FNDAG_ARGS5_IMPL => null()
  procedure(FNDAG_ARGS7_IFACE), pointer :: FNDAG_ARGS7_IMPL => null()

  interface FNDAG
    module procedure FNDAG_ARGS5
    module procedure FNDAG_ARGS7
  end interface

contains

  subroutine FNDAG_ARGS5_BIND(IMPL)
    procedure(FNDAG_ARGS5_IFACE) :: IMPL
    FNDAG_ARGS5_IMPL => IMPL
  end subroutine FNDAG_ARGS5_BIND

  subroutine FNDAG_ARGS5(TAGE,SITE,RHT,BAUTBA,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: TAGE
    real :: SITE
    real :: RHT
    real :: BAUTBA
    logical :: DEBUG
    if (.not.associated(FNDAG_ARGS5_IMPL)) call DISPATCH_UNBOUND('FNDAG')
    call FNDAG_ARGS5_IMPL(TAGE,SITE,RHT,BAUTBA,DEBUG)
  end subroutine FNDAG_ARGS5

  subroutine FNDAG_ARGS7_BIND(IMPL)
    procedure(FNDAG_ARGS7_IFACE) :: IMPL
    FNDAG_ARGS7_IMPL => IMPL
  end subroutine FNDAG_ARGS7_BIND

  subroutine FNDAG_ARGS7(I,TAGE,SITE,RHT,BAUTBA,ISPC,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: TAGE
    real :: SITE
    real :: RHT
    real :: BAUTBA
    integer :: ISPC
    logical :: DEBUG
    if (.not.associated(FNDAG_ARGS7_IMPL)) call DISPATCH_UNBOUND('FNDAG')
    call FNDAG_ARGS7_IMPL(I,TAGE,SITE,RHT,BAUTBA,ISPC,DEBUG)
  end subroutine FNDAG_ARGS7

end module FNDAG_MOD
