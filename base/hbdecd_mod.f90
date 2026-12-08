!===============================!
!   Decode habitat type codes   !
!===============================!
! BASE $Id$
! Checked home of HBDECD (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/hbdecd.f90 keeps the legacy
! external procedure.
module HBDECD_MOD
  implicit none
  private
  public :: HBDECD, HABITAT_NUMBER

contains

  pure integer function HABITAT_NUMBER(VALUE) result(NUMBER)
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    real, intent(in) :: VALUE
    double precision, parameter :: LIMIT = DBLE(HUGE(0)) + 1.0D0

    ! Zero leaves the habitat text available for a name lookup. Compare in
    ! double precision so the upper integer boundary is exact.
    NUMBER = 0
    if (.not.ieee_is_finite(VALUE)) return
    if (DBLE(VALUE).ge.-LIMIT.and. DBLE(VALUE).lt.LIMIT) NUMBER = INT(VALUE)
  end function HABITAT_NUMBER

  subroutine HBDECD (IHB,CNHB,MAXHB,ARRAY2,KARD2)
    use UPCASE_MOD, only: UPCASE
    implicit none

    !  CALLED FROM SUBROUTINE **HABTYP**.

    !     DECODE THE HABITAT TYPE/PLANT ASSOCIATION CODE.
    !     HT/PA CODE IS IN THE SECOND POSITION OF KARD AND ARRAY
    !     AND IS USED AS A SCALAR KARD2 AND ARRAY2 IN THIS ROUTINE.

    !     IHB   = NUMERIC HABITAT CODE, ZERO IF NO HABITAT FOUND.
    !     CNHB  = C*8 VECTOR OF LENGTH MAXHB, HABITAT CODES.
    !     MAXHB = LENGTH OF CNHB.

    ! Variables
    integer :: IHB,MAXHB,J,I
    character(len=10) :: KARD2
    character(len=8) :: CNHB(MAXHB)
    character(len=8) :: TEMP
    real    :: ARRAY2

    IHB = HABITAT_NUMBER(ARRAY2)

    !  IF IHB IS OUT OF RANGE, SET FLAG TO LOAD DEFAULT CODE.

    if (IHB.ge.0 .and. IHB.le.MAXHB) then

       !  IF IHB IS ZERO, THEN THE ALPHA CODE MAY BE PRESENT.

       if (IHB.eq.0) then

          !  LOAD TEMP WITH UP TO EIGHT NON-BLANK CHARS IN KARD2.

          TEMP = 'UNKNOWN'
          J = 0
          do I = 1,10
             if (KARD2(I:I).ne.' ') then
                TEMP = ' '
                do J = 1,MIN(8,10-I+1)
                   if ((KARD2(I+J-1:I+J-1).eq.'0').and.(J.eq.1)) then
                      TEMP = 'DEFAULT'
                      go to 50
                   end if
                   TEMP(J:J) = KARD2(I+J-1:I+J-1)
                   call UPCASE(TEMP(J:J))
                   5 continue
                end do
                go to 20
             end if
             10 continue
          end do

          !  NOTHING WAS FOUND.

          TEMP = 'DEFAULT'
          go to 50
          20 continue

          !  TRY TO DECODE THE HABITAT CODE.
          !  'UNKNOWN' IS HABITAT CODE ZERO.

          if (TEMP.ne.'UNKNOWN') then
             do I = 1,MAXHB
                if (TEMP(1:8).eq.CNHB(I)(1:8)) then
                   IHB = I
                   go to 50
                end if
                30 continue
             end do

             !  NO VALID HABITAT CODE WAS FOUND.  SET FLAG TO LOAD DEFAULT.

             IHB = -1
             KARD2 = TEMP
             go to 60
          end if

          !  VALID HABITAT CODE FOUND.

          50 continue
          KARD2 = TEMP
          ARRAY2 = FLOAT(IHB)
       else
          KARD2 = CNHB(IHB)(1:8)
       end if
    else
       IHB = -1
    end if
    60 continue
    return
  end subroutine HBDECD

end module HBDECD_MOD
