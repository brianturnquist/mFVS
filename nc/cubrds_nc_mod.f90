!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! NC $Id$
! Checked home of CUBRDS_NC (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; nc/cubrds_nc.f90 keeps the
! legacy external procedure.
module CUBRDS_NC_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NC
  implicit none
  private
  public :: CUBRDS_NC

contains

  subroutine CUBRDS_NC
    !  FORMERLY BLOCK DATA CUBRDS (SP07): ITS DATA STATEMENTS ARE NOW
    !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
    use VOLSTD_MOD, only: IBTRAN, ICTRAN, BFVEQL, BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
    implicit none

    !  DEFAULT PARAMETERS FOR THE CUBIC AND BOARD FOOT VOLUME EQUATIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE

    CFVEQS(:,1:MAXSP_TABLE) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.030288,      0.0,     0.0,0.002213,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(:,1:MAXSP_TABLE)))

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE

    CFVEQL(:,1:MAXSP_TABLE) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00184,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00234,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00205,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.002782,  1.9041, 1.0488,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &0.0,      0.0,0.003865,0.001714,     0.0,     0.0,    0.0,&
         &-1.557103,      0.0,     0.0,0.002474,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0, 0.00233,     0.0,     0.0,    0.0], shape(CFVEQL(:,1:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

    ICTRAN(1:MAXSP_TABLE) = [integer :: 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL COEFFICIENTS
    !  FOR LARGER SIZE TREES.

    CTRAN(1:MAXSP_TABLE) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,  6000.0,     0.0,     0.0]

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE

    BFVEQS(:,1:MAXSP_TABLE) = reshape([real :: &
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0], shape(BFVEQS(:,1:MAXSP_TABLE)))

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE

    BFVEQL(:,1:MAXSP_TABLE) = reshape([real :: &
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0], shape(BFVEQL(:,1:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

    IBTRAN(1:MAXSP_TABLE) = [integer :: 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
    !  FOR LARGER SIZE TREES.

    BTRAN(1:MAXSP_TABLE) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,    20.5,   20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5]
  end subroutine CUBRDS_NC

end module CUBRDS_NC_MOD
