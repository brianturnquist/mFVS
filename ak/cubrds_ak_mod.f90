!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! AK $Id$
! Checked home of CUBRDS_AK (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; ak/cubrds_ak.f90 keeps the
! legacy external procedure.
module CUBRDS_AK_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_AK
  implicit none
  private
  public :: CUBRDS_AK

contains

  subroutine CUBRDS_AK
    !  FORMERLY BLOCK DATA CUBRDS (SP07): ITS DATA STATEMENTS ARE NOW
    !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
    use VOLSTD_MOD, only: IBTRAN, ICTRAN, BFVEQL, BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
    implicit none

    !  DEFAULT PARAMETERS FOR THE CUBIC AND BOARD FOOT VOLUME EQUATIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    !  DATA STATEMENTS:

    ! WS  WRC  PSF   MH   WH  AYC   LP   SS   SAF  RA   CW  OH  OS
    !  SPECIES ORDER:
    !  1   2   3   4   5   6   7   8   9   10  11  12
    !  SF  AF  YC  TA  WS  LS  BE  SS  LP  RC  WH  MH

    !  13  14  15  16  17  18  19  20  21  22  23
    !  OS  AD  RA  PB  AB  BA  AS  CW  WI  SU  OH

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

    CFVEQS(:,1:MAXSP_TABLE) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(:,1:MAXSP_TABLE)))

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE. 1 ROW PER SPECIES, EACH ROW HAS 7 COEFFS.

    CFVEQL(:,1:MAXSP_TABLE) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQL(:,1:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
    !  1 PER SPECIES.

    ICTRAN(1:MAXSP_TABLE) = [integer :: 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
         & 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
    !  FOR LARGER SIZE TREES.  1 PER SPECIES.

    CTRAN(1:MAXSP_TABLE) = [real :: &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

    BFVEQS(:,1:MAXSP_TABLE) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(BFVEQS(:,1:MAXSP_TABLE)))

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE. 1 ROW PER SPECIES, 7 COEFFS PER ROW.

    BFVEQL(:,1:MAXSP_TABLE) = reshape([real :: &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0, &
         & 0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(BFVEQL(:,1:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H
    !  1 PER SPECIES.

    IBTRAN(1:MAXSP_TABLE) = [integer :: &
         & 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
         & 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE
    !  COEFFICIENTS FOR LARGER SIZE TREES.  1 PER SPECIES.

    BTRAN(1:MAXSP_TABLE) = [real :: &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]

  end subroutine CUBRDS_AK

end module CUBRDS_AK_MOD
