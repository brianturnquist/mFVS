!======================!
!   base : cicom_mod
!======================!
! Central Idaho habitat-type index and recognized habitat types.
module CICOM_MOD
  implicit none
  private

  public :: ICINDX, ICITYP

  ! Variables
  integer :: ICINDX

  integer :: ICITYP(130)

  !  DEFINITIONS OF VARIABLES IN 'CICOM' COMMON BLOCK:

  !    ICINDX -- THE INDEX OF THE IDENTIFIED CENTRAL IDAHO HABITAT TYPE
  !              SET IN **HABTYP** AND **GRINIT**.
  !              USED IN **DGF** AND **MORTS**.
  !    ICITYP -- HABITAT TYPES RECOGNIZED BY THE CENTRAL IDAHO VARIANT
  !              THESE ARE LOADED IN **BLKDAT***, AND USED IN **HABTYP**
end module CICOM_MOD
