!======================================!
!   dbsqlite : text inside SQL strings !
!======================================!
! SQL_TEXT trims TEXT and doubles its single quotes, so that a stand ID such as
! O'Brien can be written between single quotes in an SQL statement.
module DB_TEXT_MOD
  implicit none
  private
  public :: SQL_TEXT

contains

  pure integer function SQL_TEXT_LENGTH(TEXT)
    character(len=*), intent(in) :: TEXT
    integer :: I

    SQL_TEXT_LENGTH = LEN_TRIM(TEXT)
    do I = 1,LEN_TRIM(TEXT)
       if (TEXT(I:I).eq."'") SQL_TEXT_LENGTH = SQL_TEXT_LENGTH+1
    end do
  end function SQL_TEXT_LENGTH

  pure function SQL_TEXT(TEXT)
    character(len=*), intent(in) :: TEXT
    character(len=SQL_TEXT_LENGTH(TEXT)) :: SQL_TEXT
    integer :: I,J

    J = 0
    do I = 1,LEN_TRIM(TEXT)
       J = J+1
       SQL_TEXT(J:J) = TEXT(I:I)
       if (TEXT(I:I).eq."'") then
          J = J+1
          SQL_TEXT(J:J) = "'"
       end if
    end do
  end function SQL_TEXT

end module DB_TEXT_MOD
