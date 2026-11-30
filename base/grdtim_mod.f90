!====================================!
!   Read the current date and time   !
!====================================!
! BASE $Id$
! Checked home of GRDTIM (MOD10a). Internal callers import it from this
! module, so the compiler checks their arguments; base/grdtim.f90 keeps the
! legacy external procedure.
module GRDTIM_MOD
  implicit none
  private
  public :: GRDTIM

contains

  subroutine GRDTIM (DAT,TIM)
    implicit none

    !     THE TIME AND DATE STAMPS FOR THE PROGNOSIS HEADING.

    ! Variables
    character(len=10) :: DAT
    character(len=8) :: TIM
    !***  CHARACTER TIME1*10
    !**   CHARACTER UDAT*11,UTIM*9
    !**   CHARACTER CFCDAT*8,CFCTIM*8
    !**   CHARACTER LAHDAT*8
    character(len=8) :: IBMDAT
    character(len=10) :: IBMTIM
    character(len=5) :: IBMZ
    integer :: IBMDT(8)
    integer :: IDATIM(8),IDAT(3),ITIM(3)
    equivalence (IDAT,IDATIM),(ITIM,IDATIM(4))

    !     DUMMY DATE AND TIME RETURNS BLANK FIELDS.

    DAT = ' '
    TIM = ' '

    !     CALL THE DATE AND TIME ROUTINE.  IBM FORTRAN VERSION 2.

    !*    CALL DATIM (IDATIM)
    !*    WRITE (DAT,'(I2.2,''-'',I2.2,''-'',I4.4)')
    !*   >             IDATIM(7),IDATIM(6),IDATIM(8)
    !*    WRITE (TIM,'(I2.2,'':'',I2.2,'':'',I2.2)')
    !*   >             IDATIM(5),IDATIM(4),IDATIM(3)

    !     CALL THE DATE AND TIME ROUTINES.  DG VERSION.

    !*    CALL DATE (IDAT)
    !*    CALL TIME (ITIM)
    !*    WRITE (DAT,'(I2.2,''-'',I2.2,''-'',I4.4)')
    !*   >             IDAT(2),  IDAT(3),   IDAT(1)
    !*    WRITE (TIM,'(I2.2,'':'',I2.2,'':'',I2.2)') ITIM

    !  CALL DATE AND TIME ROUTINES--RYAN MCFARLAND PC VERSION.

    !*    CALL GETDAT (IYEAR,IMONTH,IDAY)
    !*    CALL GETTIM (IHOUR,IMIN,ISEC,IHUND)
    !*    WRITE (DAT,'(I2.2,''-'',I2.2,''-'',I4.4)')
    !*   >             IMONTH,    IDAY,      IYEAR
    !*    WRITE (TIM,'(I2.2,'':'',I2.2,'':'',I2.2)')
    !*   >             IHOUR,     IMIN,      ISEC

    !     CALL THE DATE AND TIME ROUTINES.  LAHEY F77L VERSION.

    !**   CALL DATE (LAHDAT)
    !**   IF (LAHDAT(7:8).GE.'98') THEN
    !**      DAT = LAHDAT(1:2)//'-'//LAHDAT(4:5)//'-19'//LAHDAT(7:8)
    !**   ELSE
    !**      DAT = LAHDAT(1:2)//'-'//LAHDAT(4:5)//'-20'//LAHDAT(7:8)
    !**   ENDIF
    !**   CALL TIME (TIM)

    !     CALL THE DATE AND TIME ROUTINE.  LAHEY LF90 AND LF95 VERSIONS.

    !***  CALL DATE_AND_TIME (LAHDAT,TIME1)
    !***  IF (LAHDAT(3:4).GE.'98') THEN
    !***  DAT = LAHDAT(5:6)//'-'//LAHDAT(7:8)//'-19'//LAHDAT(3:4)
    !***  ELSE
    !***  DAT = LAHDAT(5:6)//'-'//LAHDAT(7:8)//'-20'//LAHDAT(3:4)
    !***  ENDIF
    !***  TIM= TIME1(1:2)//':'//TIME1(3:4)//':'//TIME1(5:6)

    !  CALL DATE AND TIME ROUTINES--MICROSOFT PC VERSION.

    !     CALL GETDAT (IYEAR,IMONTH,IDAY)
    !     CALL GETTIM (IHOUR,IMIN,ISEC,IHUND)
    !     WRITE (DAT, '(I2,''-'',I2,''-'',I4)')
    !    >              IMONTH, IDAY, IYEAR
    !     WRITE (TIM, '(I2,'':'',I2,'':'',I2)')
    !    >               IHOUR, IMIN,  ISEC

    !  CALL DATE AND TIME ROUTINES -- xlf (IBM rs6000) VERSION

    call DATE_AND_TIME (IBMDAT,IBMTIM,IBMZ,IBMDT)
    write (DAT,'(I2.2,''-'',I2.2,''-'',I4.4)') &
         & IBMDT(2),IBMDT(3),IBMDT(1)
    write (TIM, '(I2.2,'':'',I2.2,'':'',I2.2)') &
         & IBMDT(5),IBMDT(6),IBMDT(7)
    return
  end subroutine GRDTIM

end module GRDTIM_MOD
