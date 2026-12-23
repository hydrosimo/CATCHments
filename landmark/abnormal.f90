module AB_Normal
! -------------------------------------------------------------------------------------------------!
! contiene parti non standard                                                                      !
! in particolare OPEN (... , ACCESS="transparent", ...)                                            !
!                WRITE(... , pos= posizione, ...)                                                  !
!                READ (... , pos= posizione, ...)                                                  !
! per Lahey LF95 occorre decommentare le linee marcate con ##LF95## e commentare  ##G95##          !
! per G95        occorre decommentare le linee marcate con ##G95##  e commentare  ##LF95##         !
! -------------------------------------------------------------------------------------------------!
implicit none
contains

! int BYTEWRITE(FILE **uni, char *a, int *nbytes, int *posizione)

function ByteWrite(uni, a, nbytes, posizione)
integer:: ByteWrite
  INTEGER,          INTENT(IN):: uni
  CHARACTER(LEN=*), INTENT(IN):: a
  INTEGER,          INTENT(IN):: nbytes
  INTEGER,          INTENT(IN):: posizione
  INTEGER:: i, num
  num= min(nbytes, len(a) )
 write(uni, pos= posizione, IOSTAT=i) a(:num)  !##G95##
!  write(uni, rec= posizione, IOSTAT=i) a(:num)  !##LF95##
  if (i==0) then
     ByteWrite = num
   else
     ByteWrite = 0
  endif
end function ByteWrite



!int BYTEREAD(FILE **uni, char *a, int *nbytes, int *posizione)
function ByteRead(uni, a, nbytes , posizione)
  integer:: ByteRead
  INTEGER,          INTENT(IN):: uni
  CHARACTER(LEN=*), INTENT(OUT):: a
  INTEGER,          INTENT(IN):: nbytes
  INTEGER,          INTENT(IN):: posizione
  INTEGER:: i, num
  num= min(nbytes, len(a) )
  read(uni, pos= posizione, IOSTAT=i) a(:num)   !##G95##
!  read(uni, rec= posizione, IOSTAT=i) a(:num)   !##LF95##
  if (i==0) then
     ByteRead = num
   else
     ByteRead = 0
  endif
end function  ByteRead



function Byte_Pos(uni)
  INTEGER:: Byte_Pos
  INTEGER, INTENT(IN):: uni
  INTEGER:: i
  INQUIRE(uni, pos= i )                    !##G95##
!  INQUIRE(uni, NEXTREC= i )               !##LF95##
  Byte_Pos = i
end function Byte_Pos



function Byte_Open(uni, filename, azione)
  integer:: Byte_Open
  INTEGER,          INTENT(out):: uni  !fortran unit#
  CHARACTER(LEN=*), INTENT(IN):: fileName
  INTEGER,          INTENT(IN):: azione
  INTEGER:: ii
  uni= UnitaLibera()
  select case(azione)
    case(0)
      OPEN(UNIT=uni, FILE= fileName, ACTION= "READ"     , STATUS="OLD"    , ACCESS="stream", IOSTAT=ii)   !##G95##
!	  OPEN(UNIT=uni, FILE= fileName, ACTION= "READ"     , STATUS="OLD"    , ACCESS="transparent", IOSTAT=ii)   !##LF95##
    case(1)
      OPEN(UNIT=uni, FILE= fileName, ACTION= "READWRITE", STATUS="REPLACE", ACCESS="stream", IOSTAT=ii)   !##G95##
!      OPEN(UNIT=uni, FILE= fileName, ACTION= "READWRITE", STATUS="REPLACE", ACCESS="transparent", IOSTAT=ii)   !##LF95##
    case(2)
      OPEN(UNIT=uni, FILE= fileName, ACTION= "READWRITE", STATUS="OLD"    , ACCESS="stream", IOSTAT=ii)   !##G95##
!	  OPEN(UNIT=uni, FILE= fileName, ACTION= "READWRITE", STATUS="OLD"    , ACCESS="transparent", IOSTAT=ii)   !##LF95##
    case(3)
      OPEN(UNIT=uni,                 ACTION= "READWRITE", STATUS="SCRATCH", ACCESS="stream", IOSTAT=ii)   !##G95##
!      OPEN(UNIT=uni,                 ACTION= "READWRITE", STATUS="SCRATCH", ACCESS="transparent", IOSTAT=ii)   !##LF95##
  end select
  Byte_Open= ii
end function Byte_Open

subroutine Byte_Close(uni)
INTEGER,          INTENT(IN):: uni  !fortran unit#
close(unit= uni)
end subroutine Byte_Close

function UnitaLibera()
INTEGER:: UnitaLibera
INTEGER:: i
LOGICAL:: aperto
do i= 500, 1000
  INQUIRE(UNIT=i, OPENED= aperto)
  if (.not. aperto) exit
enddo
unitaLibera= i
end function

end module AB_Normal
