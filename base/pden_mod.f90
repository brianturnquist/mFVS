!=====================!
!   base : pden_mod
!=====================!
! Point density statistics loaded by DENSE.
module PDEN_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: OLDFNT, REGNBK, BAAA, OVER, PCCF, PTPA, PRDA, PTPAA

  ! Variables
  real    :: OLDFNT,REGNBK

  real    :: BAAA(MAXPLT),OVER(MAXSP,MAXPLT),PCCF(MAXPLT),PTPA(MAXPLT)
  real    :: PRDA(MAXPLT),PTPAA(MAXPLT)

  !  VARIABLE DEFINITIONS:

  !  OLDFNT =
  !    PCCF = POINT CCF, LOADED IN **DENSE**.
  !    PTPA = POINT TPA, LOADED IN **DENSE**.
  !    BAAA = POINT BASAL AREA > REGNBK, LOADED IN **DENSE**.
  !    OVER = POINT BASAL AREA BY SPECIES > REGNBK, LOADED
  !           IN **DENSE**.
  !   PTPAA = POINT TPA > REGNBK, LOADED IN **DENSE**.
  !    PRDA = POINT RELATIVE DENSITY (ZEIDE/SDIMAX)> REGNBK,
  !           LOADED IN **DENSE**.
  !  REGNBK = BREAK DBH BETWEEN UNDERSTORY AND OVERSTORY TREES.
  !           SET IN BLKDAT, USED DENSE, ESTAB, ESFLTR.
end module PDEN_MOD
