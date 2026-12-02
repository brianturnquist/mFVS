!=======================!
!   dispatch : esnspe   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESNSPE (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESNSPE_AK (AK); ESNSPE_ESTB (CI, EM, IE, KT). ESNSPE has
! implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module ESNSPE_MOD
  implicit none
  private

  public :: ESNSPE, ESNSPE_ARGS5_BIND, ESNSPE_ARGS5_AK_BIND

  abstract interface
    subroutine ESNSPE_ARGS5_IFACE(PSPE,TPPLN,ISER,ITPP,TPP)
      implicit none
      real :: PSPE(6)
      real :: TPPLN
      integer :: ISER
      integer :: ITPP
      real :: TPP
    end subroutine ESNSPE_ARGS5_IFACE
    subroutine ESNSPE_ARGS5_AK_IFACE(IFT,PSPE,ITPP,DEBUG,JOSTND)
      implicit none
      integer :: IFT
      real :: PSPE(6)
      integer :: ITPP
      logical :: DEBUG
      integer :: JOSTND
    end subroutine ESNSPE_ARGS5_AK_IFACE
  end interface

  procedure(ESNSPE_ARGS5_IFACE), pointer :: ESNSPE_ARGS5_IMPL => null()
  procedure(ESNSPE_ARGS5_AK_IFACE), pointer :: ESNSPE_ARGS5_AK_IMPL => null()

  interface ESNSPE
    module procedure ESNSPE_ARGS5
    module procedure ESNSPE_ARGS5_AK
  end interface

contains

  subroutine ESNSPE_ARGS5_BIND(IMPL)
    procedure(ESNSPE_ARGS5_IFACE) :: IMPL
    ESNSPE_ARGS5_IMPL => IMPL
  end subroutine ESNSPE_ARGS5_BIND

  subroutine ESNSPE_ARGS5(PSPE,TPPLN,ISER,ITPP,TPP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: PSPE(6)
    real :: TPPLN
    integer :: ISER
    integer :: ITPP
    real :: TPP
    if (.not.associated(ESNSPE_ARGS5_IMPL)) call DISPATCH_UNBOUND('ESNSPE')
    call ESNSPE_ARGS5_IMPL(PSPE,TPPLN,ISER,ITPP,TPP)
  end subroutine ESNSPE_ARGS5

  subroutine ESNSPE_ARGS5_AK_BIND(IMPL)
    procedure(ESNSPE_ARGS5_AK_IFACE) :: IMPL
    ESNSPE_ARGS5_AK_IMPL => IMPL
  end subroutine ESNSPE_ARGS5_AK_BIND

  subroutine ESNSPE_ARGS5_AK(IFT,PSPE,ITPP,DEBUG,JOSTND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFT
    real :: PSPE(6)
    integer :: ITPP
    logical :: DEBUG
    integer :: JOSTND
    if (.not.associated(ESNSPE_ARGS5_AK_IMPL)) call DISPATCH_UNBOUND('ESNSPE')
    call ESNSPE_ARGS5_AK_IMPL(IFT,PSPE,ITPP,DEBUG,JOSTND)
  end subroutine ESNSPE_ARGS5_AK

end module ESNSPE_MOD
