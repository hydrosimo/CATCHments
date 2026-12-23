!     Last change:  MC   10 Feb 2009   11:04 am
module DBF
! gestione di files DBF sia in lettura che in scrittura
!
! specidfcihe dei files DBF  (from http://www.clicketyclick.dk/databases/xbase/format/index.html)
!
!00h /   0| Version number      *1|  ^
!         |-----------------------|  |
!01h /   1| Date of last update   |  |
!02h /   2|      YYMMDD        *21|  |
!03h /   3|                    *14|  |
!         |-----------------------|  |
!04h /   4| Number of records     | Record
!05h /   5| in data file          | header
!06h /   6| ( 32 bits )        *14|  |
!07h /   7|                       |  |
!         |-----------------------|  |
!08h /   8| Length of header   *14|  |
!09h /   9| structure ( 16 bits ) |  |
!         |-----------------------|  |
!0Ah /  10| Length of each record |  |
!0Bh /  11| ( 16 bits )     *2*14|  |
!         |-----------------------|  |
!0Ch /  12| ( Reserved )        *3|  |
!0Dh /  13|                       |  |
!         |-----------------------|  |
!0Eh /  14| Incomplete transac.*12|  |
!         |-----------------------|  |
!0Fh /  15| Encryption flag    *13|  |
!         |-----------------------|  |
!10h /  16| Free record thread    |  |
!11h /  17| (reserved for LAN     |  |
!12h /  18|  only )               |  |
!13h /  19|                       |  |
!         |-----------------------|  |
!14h /  20| ( Reserved for        |  |            _        |=======================| ______
!         |   multi-user dBASE )  |  |           / 00h /  0| Field name in ASCII   |  ^
!         : ( dBASE III+- )      :  |          /          : (terminated by 00h)   :  |
!         :                       :  |         |           |                       |  |
!1Bh /  27|                       |  |         |   0Ah/10|                       |  |
!         |-----------------------|  |         |           |-----------------------| For
!1Ch /  28| MDX flag (dBASE IV)*14|  |         |   0Bh/11| Field type (ASCII) *20| each
!         |-----------------------|  |         |           |-----------------------| field
!1Dh /  29| Language driver     *5|  |        /    0Ch/12| Field data address    |  |
!         |-----------------------|  |       /             |                     *6|  |
!1Eh /  30| ( Reserved )          |  |      /              | (in memory !!!)       |  |
!1Fh /  31|                     *3|  |     /       0Fh/15| (dBASE III+)          |  |
!         |=======================|__|____/                |-----------------------|  | <-
!20h /  32|                       |  |  ^          10h/16| Field length       *22|  |   |
!         |- - - - - - - - - - - -|  |  |                  |-----------------------|  |   | *7
!         |                    *19|  |  |          11h/17| Decimal count      *23|  |   |
!         |- - - - - - - - - - - -|  |  Field              |-----------------------|  | <-
!         |                       |  | Descriptor  12h/18| ( Reserved for        |  |
!         :. . . . . . . . . . . .:  |  |array     13h/19|   multi-user dBASE)*18|  |
!         :                       :  |  |                  |-----------------------|  |
!      n  |                       |__|__v_         14h/20| Work area ID       *16|  |
!         |-----------------------|  |    \                |-----------------------|  |
!      n+1| Terminator (0Dh)      |  |     \       15h/21| ( Reserved for        |  |
!         |=======================|  |      \      16h/22|   multi-user dBASE )  |  |
!      m  | Database Container    |  |       \             |-----------------------|  |
!         :                    *15:  |        \    17h/23| Flag for SET FIELDS   |  |
!         :                       :  |         |           |-----------------------|  |
!    / m+263                      |  |         |   18h/24| ( Reserved )          |  |
!         |=======================|__v_ ___    |           :                       :  |
!         :                       :    ^       |           :                       :  |
!         :                       :    |       |           :                       :  |
!         :                       :    |       |   1Eh/30|                       |  |
!         | Record structure      |    |       |           |-----------------------|  |
!         |                       |    |        \  1Fh/31| Index field flag    *8|  |
!         |                       |    |         \_        |=======================| _v_____
!         |                       | Records
!         |-----------------------|    |
!         |                       |    |          _        |=======================| _______
!         |                       |    |         / 00h /  0| Record deleted flag*9|  ^
!         |                       |    |        /          |-----------------------|  |
!         |                       |    |       /           | Data               *10|  One
!         |                       |    |      /            : (ASCII)            *17: record
!         |                       |____|_____/             |                       |  |
!         :                       :    |                   |                       | _v_____
!         :                       :____|_____              |=======================|
!         :                       :    |     \             | Field deleted flag  *9|
!         |                       |    |      \            |-----------------------|
!         |                       |    |       \           |                       |
!         |                       |    |        \          |                       |
!         |                       |    |         \_        |-----------------------|
!         |                       |    |
!         |=======================|    |
!         |__End_of_File__________| ___v____  End of file ( 1Ah )  *11
!
!
USE ByteStreamer

implicit none
private

PUBLIC:: DBFfile

PUBLIC:: dbase_lib_info

PUBLIC:: InitDbf, LoadRecord, CloseDbf, dbtest
PUBLIC:: CompattaDB  !elimina i record cancellati e chiude il DB
PUBLIC:: NormalizzaDB  ! riscrive il DB, riscrive i campi INTERI e REAL fissa i decimali a 2
PUBLIC:: DisplayRecord
PUBLIC:: DisplayRecordLinea, DisplayFieldNamesLinea

PUBLIC:: DBF_to_SQL  ! converte il file DBF in SQL

PUBLIC:: RecordAttuale

PUBLIC:: NumRecords, NumFields
PUBLIC:: FieldName, FieldType, FieldLen, FieldDec
PUBLIC:: DisplayStruct

PUBLIC:: FindRecord
PUBLIC:: GetField, iField, FieldPresent
public:: GetField_Integer, GetField_Real

PUBLIC:: CreaIndice, FindIndice


PUBLIC:: CreaDB  ! crea un nuovo file di database vuoto
PUBLIC:: Add_Record, Del_Record
PUBLIC:: Scrivi_Record  ! aggiorna il record attuale SCRIVENDOLO
PUBLIC:: Set_Record    ! travasa vettore char in record poi bisogna chiamare Scrivi_Record
PUBLIC:: Set_Field     ! non scrive, poi bisogna chiamare Scrivi_Record per rendere effettivo il cambiamento

interface Set_Field
    module procedure Set_Field_stri,    Set_Field_stri_direct
    module procedure Set_Field_real,    Set_Field_real_direct
    module procedure Set_Field_integer, Set_Field_integer_direct
    module procedure Set_Field_logical
    module procedure Set_Field_data
end interface


interface GetField
    module procedure GetField1
    module procedure GetField2
end interface

interface GetField_Integer
    module procedure GetField_Integer1
    module procedure GetField_Integer2
end interface

interface GetField_Real
    module procedure GetField_Real1
    module procedure GetField_Real2
end interface

CHARACTER(LEN = 80):: dbase_lib_info= "Libreria di accesso DBF: versione 2.03 20/10/2009-maurizio.cingi@eniaspa.it"

integer, parameter:: R32b = selected_real_kind(6, 20)  ! Real binary32 (Single Precision)
integer, parameter:: R64b = selected_real_kind(14, 27)  ! Real binary64 (Extended Precision)
integer, parameter:: I8b  = selected_int_kind(2)  ! Integer binary8
integer, parameter:: I16b = selected_int_kind(4)  ! Integer binary16 (Half Precision)
integer, parameter:: I32b = selected_int_kind(9)  ! Integer binary32 (Single Precision)
integer, parameter:: I64b = selected_int_kind(16)  ! Integer binary64 (Extended Precision)

TYPE FieldDescr
!  sequence                            !                                     lunghezza (bytes)
  CHARACTER(LEN = 11)::  FieldName       !                                     11
  CHARACTER(LEN = 1)::  FieldType       !                                      1
  INTEGER::            FieldAddress    !                                      4
  INTEGER::            FieldLength     !                                      1
  INTEGER::            Decimal         !                                      1
  INTEGER::            Reserv          !                                      2
  INTEGER::            WorkAreaID      !                                      1
  INTEGER::            SetField        !                                      1
  CHARACTER(LEN = 2)::  MultiUser       !                                      2
  character(LEN = 7)::  Reserv2         !                                      7
  INTEGER(KIND = I8b)  ::  MdxIndex        !                                      1
end type

TYPE Header
!  sequence              !                                     lunghezza (bytes)
  INTEGER:: byte00      !                                                   1
  INTEGER:: y, m, d     ! Last update                                       1
  INTEGER:: Nrecord = 0   ! number of records in file                         4
  INTEGER:: HeaderSize  ! Header size                                       2
  INTEGER:: RecordSize  ! Record size (compreso il byte flag deleted *)     2
  INTEGER:: Reserved    !                                                   2
  INTEGER:: Transaction  ! 01 begin transaction 00 end transaction           1
  INTEGER:: Encripted   ! 01 encripted  00 normal visible                   1
  character(len = 12):: Multiuser               !                            12
  INTEGER:: IndexExists  ! 01 production index exists 00 index upon demand   1
  INTEGER:: Language    ! language driver ID                                1
  INTEGER:: Reserved2   !                                                   2
end type

TYPE DBFfile
  private
  CHARACTER(LEN = 1024):: NomeFile= ""
  INTEGER            :: uni      = 0
  TYPE(Header)       :: Head
  INTEGER            :: NFields  = 0
  LOGICAL            :: Scrittura= .false.
  TYPE(FieldDescr), DIMENSION(:), POINTER:: F => NULL()
  INTEGER::                                 iRecord = 0          ! record corrente
  CHARACTER(LEN = 1), DIMENSION(:), POINTER:: Record => NULL()    ! contenuto del record corrente
  LOGICAL::                                 del    = .false.    ! flag deleted del record corrente
  INTEGER, DIMENSION(:), POINTER         :: indice => NULL()
end type

CHARACTER(LEN = 1), PARAMETER:: tab_char = CHAR(9)

contains

function GetField0(db, iField)
TYPE(DBFfile), INTENT(in):: db
INTEGER, INTENT(IN):: iField
CHARACTER(LEN = 256):: GetField0
INTEGER:: inizio, j
GetField0=""
if (iField < 1 .OR. iField > db%NFields) return

inizio = db%f(iField)%FieldAddress-1
do j = 1, db%f(iField)%FieldLength
  GetField0(j:j) = db%Record(inizio+j)
enddo
end function GetField0

function GetField1(db, iField)
TYPE(DBFfile), INTENT(in):: db
INTEGER, INTENT(IN):: iField
CHARACTER(LEN = 256):: GetField1
GetField1=""
if (iField < 1 .OR. iField > db%NFields) return

select case (db%f(iField)%FieldType)
  case("I")
    write(GetField1, "(I20)") GetField_Integer(db, iField)
    GetField1 = adjustl(GetField1)
  case("O")
    write(GetField1, "(E22.15)") GetField_Real(db, iField)
    GetField1 = adjustl(GetField1)
  case default
    GetField1 = GetField0(db, iField)
end select
end function


function GetField2(db, nomeField)
   TYPE(DBFfile), INTENT(in):: db
   CHARACTER(LEN=*), INTENT(IN):: nomeField
   CHARACTER(LEN = 256):: GetField2
   INTEGER:: ifi
   ifi = iField(db, nomeField)
   GetField2 = GetField1(db, ifi)
end function

function GetField_Integer1(db, ifi)
   TYPE(DBFfile), INTENT(in):: db
   integer, INTENT(IN):: ifi
   INTEGER:: GetField_Integer1
   real(kind = R64b)   :: R8
   integer(kind = I32b):: I4
   INTEGER:: ii
   CHARACTER(LEN = 256):: Atemp

   select case(db%f(ifi)%FieldType)
            case("I")
             I4 = transfer(GetField0(db, ifi), i4)
            case("O")
             R8 = transfer(GetField0(db, ifi), R8)
             I4 = INT(R8, 4)
         case default          
           Atemp = GetField0(db, ifi)
           read(Atemp, "(I20)", iostat = ii) I4   
           !read(GetField0(db, ifi), "(I20)", iostat = ii) I4
           if (ii /= 0) I4 = 0
    end select
    GetField_Integer1 = I4
end function GetField_Integer1

function GetField_Integer2(db, nomeField)
  TYPE(DBFfile), INTENT(in):: db
  CHARACTER(LEN=*), INTENT(IN):: nomeField
  Integer:: GetField_Integer2
  integer:: ifi
  ifi = iField(db, nomeField)
  GetField_Integer2 = GetField_Integer1(db, ifi)
end function GetField_Integer2

function GetField_Real2(db, nomeField)
  TYPE(DBFfile), INTENT(in):: db
  CHARACTER(LEN=*), INTENT(IN):: nomeField
  real(kind = R64b):: GetField_Real2
  integer:: ifi
  ifi = iField(db, nomeField)
  GetField_Real2 = GetField_Real1(db, ifi)
end function GetField_Real2


function GetField_Real1(db, ifi)
  TYPE(DBFfile), INTENT(in):: db
  integer, INTENT(IN):: ifi
  real(kind = R64b):: GetField_Real1
  real(kind = R64b)   :: R8
  integer(kind = I32b):: I4
  INTEGER:: ii
  CHARACTER(LEN = 256):: Atemp
  select case(db%f(ifi)%FieldType)
        case("I")
         I4 = transfer(GetField0(db, ifi), I4)
         R8 = real(I4, R64b)
        case("O")
         R8 = transfer(GetField0(db, ifi), R8)
        case default
          Atemp = GetField0(db, ifi)
          read(Atemp, "(F20.0)", iostat = ii) R8   
!         read(GetField0(db, ifi), "(F20.0)", iostat = ii) R8
          if (ii /= 0) R8 = 0.0_R64b
  end select
  GetField_Real1 = R8
end function GetField_Real1

function FieldPresent(db, nomeField)
   TYPE(DBFfile), INTENT(in):: db
   CHARACTER(LEN=*), INTENT(IN):: nomeField
   LOGICAL:: FieldPresent

   FieldPresent= (iField(db, nomeField) /= 0)
end function


function NumRecords(db)
TYPE(DBFfile), INTENT(in):: db
INTEGER:: NumRecords
NumRecords = db%head%Nrecord
end function


function NumFields(db)
TYPE(DBFfile), INTENT(in):: db
INTEGER:: NumFields
NumFields = db%NFields
end function




subroutine InitDbf(nome, db, uni, ConsentiScrittura, esito)
CHARACTER(LEN=*), INTENT(IN):: nome
TYPE(DBFfile), INTENT(INOUT):: db
INTEGER, INTENT(IN), OPTIONAL:: uni
logical, INTENT(IN), OPTIONAL:: ConsentiScrittura
logical, INTENT(OUT), OPTIONAL:: esito

integer(kind = I8b):: i
CHARACTER(LEN = 1):: aaa
INTEGER:: ibyte, nFields, Addr, ii

call CloseDbf(db)

if (PRESENT(ConsentiScrittura) ) then
  db%scrittura = ConsentiScrittura
 else
  db%scrittura= .false.
end if

if (PRESENT(esito) ) esito= .false.


db%uni = 11
if (PRESENT(uni) ) then
   if (uni > 1) db%uni = uni
endif
db%uni = UnitaLibera(db%uni)

db%NomeFile = nome
db%iRecord = 0
if (.not. Stream_Open(uni = db%uni, fileName = nome, scrittura = db%scrittura, stato = 1)) then
  write(*,*) "Funit:", db%uni
  write(*,*) "FileName:",trim(nome)
  stop "InitDbf: apertura"
endif

db%Head%byte00      = Stream_Read_Integer(db%uni,  1, posizione = 1, unsigned= .TRUE.)
db%Head%y           = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%m           = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%d           = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%Nrecord     = Stream_Read_Integer(db%uni,  4, unsigned= .TRUE.)
db%Head%HeaderSize  = Stream_Read_Integer(db%uni,  2, unsigned= .TRUE.)
db%Head%RecordSize  = Stream_Read_Integer(db%uni,  2, unsigned= .TRUE.)
db%Head%Reserved    = Stream_Read_Integer(db%uni,  2, unsigned= .TRUE.)
db%Head%Transaction = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%Encripted   = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%Multiuser   = Stream_Read_Char(db%uni, 12)
db%Head%IndexExists = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%Language    = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
db%Head%Reserved2   = Stream_Read_Integer(db%uni,  2, unsigned= .TRUE.)

nFields=  (db%Head%HeaderSize-1) / 32-1
db%NFields = nFields

ALLOCATE(db%F(nFields))
ALLOCATE(db%Record(db%Head%RecordSize-1))
db%Record=""
ibyte = 33
Addr = 1
do i = 1, nFields
  db%f(i)%FieldName   = Stream_Read_Char(db%uni, 11, posizione = ibyte)
  db%f(i)%FieldType   = Stream_Read_Char(db%uni,  1)

  db%f(i)%FieldAddress = Stream_Read_Integer(db%uni,  4, unsigned= .TRUE.)
  db%f(i)%FieldLength = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
  db%f(i)%Decimal     = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
  db%f(i)%Reserv      = Stream_Read_Integer(db%uni,  2, unsigned= .TRUE.)
  db%f(i)%WorkAreaID  = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
  db%f(i)%MultiUser   = Stream_Read_Char(db%uni, 2  )
  db%f(i)%SetField    = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
  db%f(i)%Reserv2     = Stream_Read_Char(db%uni, 7)
  db%f(i)%MdxIndex    = Stream_Read_Integer(db%uni,  1, unsigned= .TRUE.)
  db%f(i)%FieldAddress = Addr
  Addr = Addr+db%f(i)%FieldLength
  ibyte = ibyte+32
  ii = INDEX(db%f(i)%FieldName, CHAR(0))
  if (ii > 0) db%f(i)%FieldName(ii:)= ""
end do
ii = Stream_Pos(db%uni)
aaa = Stream_Read_Char(db%uni, 1)
if ( aaa == CHAR(13) ) then  ! controllo terminator
  if (PRESENT(esito) ) esito= .true.
 else
  WRITE(*,*) "terminatore", ICHAR(aaa), " in posizione ", ii
  READ(*,*)
!  call CloseDbf(db)
endif
end subroutine




subroutine CloseDbf(db)
TYPE(DBFfile), INTENT(INOUT):: db
character(len = 10):: datadbf
if (db%uni /= 0) then
  datadbf = data_dbf()
  if (db%scrittura)  call Stream_Write (db%uni, datadbf, nbytes = 3, posizione = 2)
  call Stream_Close(db%uni)
  db%uni = 0
endif
db%Head%Nrecord = 0
db%nFields      = 0
db%iRecord      = 0
if (ASSOCIATED(db%F)     ) DEALLOCATE(db%F)
if (ASSOCIATED(db%Record)) DEALLOCATE(db%Record)
end subroutine




subroutine LoadRecord(db, irecord, esito)
TYPE(DBFfile), INTENT(INOUT):: db
INTEGER, OPTIONAL, INTENT(IN):: irecord
logical, OPTIONAL, INTENT(OUT):: esito
INTEGER:: irec
CHARACTER(LEN = 1):: delFlag
INTEGER:: iad, Lrecord
if (PRESENT(esito)) esito= .false.

if (.not. ASSOCIATED(db%Record) ) return
if (PRESENT(irecord) ) then
 irec = irecord
else
 irec = db%iRecord+1
endif

if (irec > 0 .AND. irec <= db%head%nRecord)  then
  iad = db%Head%HeaderSize+ (irec-1)* (db%Head%RecordSize)+ 1
  delFlag   = Stream_Read_Char(db%uni, 1, posizione = iad)  ! Flag cancellazione
  Lrecord   = db%Head%RecordSize-1                       ! RecordSize comprende Flag cancellazione
  db%Record = TRANSFER( Stream_Read_Char(db%uni, Lrecord), db%Record)
  db%del= (delFlag== "*")
  db%iRecord = irec
  if (PRESENT(esito)) esito= .true.
 else
  db%Record= ""
  db%del= .false.
  db%iRecord = 0
endif

end subroutine



function RecordAttuale(db)
TYPE(DBFfile), INTENT(IN):: db
INTEGER:: RecordAttuale
RecordAttuale = db%iRecord
end function

subroutine DisplayRecord(db, stri)
TYPE(DBFfile), INTENT(IN):: db
CHARACTER(LEN=*), INTENT(OUT):: stri
CHARACTER(LEN = 2048):: aa
INTEGER:: i
stri=""
if (db%iRecord < 1 .OR. db%iRecord > db%head%nRecord) then
  stri= "-- nessun record caricato--"
 else
  WRITE(aa, "(A, I5.5)") "record #", db%iRecord
  if (db%del ) stri = TRIM(stri)// " **D E L E T E D**"
  call AttaccaLinea(stri, aa)
  do i = 1, db%nFields
    WRITE(aa, "(A)") FieldName(db, i)//"-"//TRIM(GetField(db, i))//"-"
    call AttaccaLinea(stri, aa)
  end do
endif
end subroutine


subroutine DisplayRecordLinea(db, lin)
TYPE(DBFfile), INTENT(IN):: db
INTEGER:: i
CHARACTER(LEN=*), INTENT(OUT):: lin
lin=""
do i = 1, db%nFields
  lin = TRIM(lin)//TRIM(adjustl(GetField(db, i)) ) // tab_char
end do
end subroutine

subroutine DisplayFieldNamesLinea(db, lin)
TYPE(DBFfile), INTENT(IN):: db
INTEGER:: i
CHARACTER(LEN=*), INTENT(OUT):: lin
lin=""
do i = 1, db%nFields
  lin = TRIM(lin)//TRIM(adjustl(FieldName(db, i)) )// tab_char
end do
end subroutine


function FieldName(db, iField)
TYPE(DBFfile), INTENT(IN):: db
INTEGER, INTENT(IN):: iField
CHARACTER(LEN = 11):: FieldName
if (iField > 0 .AND. iField <= db%NFields) then
  FieldName = db%f(iField)%FieldName
 else
  FieldName= ""
endif
end function

function FieldLen(db, iField)
TYPE(DBFfile), INTENT(IN):: db
INTEGER, INTENT(IN):: iField
INTEGER:: FieldLen
FieldLen = db%f(iField)%FieldLength
end function

function FieldDec(db, iField)
TYPE(DBFfile), INTENT(IN):: db
INTEGER, INTENT(IN):: iField
INTEGER:: FieldDec
FieldDec = db%f(iField)%Decimal
end function




function FieldType(db, iField)
TYPE(DBFfile), INTENT(IN):: db
INTEGER, INTENT(IN):: iField
CHARACTER(LEN = 20):: FieldType
if (iField > 0 .AND. iField <= db%NFields) then
  select case (db%f(iField)%FieldType)
      case ("C")
         FieldType="ASCII"
      case ("D")
         FieldType="DATE"
      case ("F")
         FieldType="NUMERIC FLOAT"
      case ("N")
         FieldType="NUMERIC FIX"
      case ("L")
         FieldType="LOGICAL"
      case ("M")
         FieldType="MEMO"
      case ("V")
         FieldType="VARIABLE BIN"
      case ("P")
         FieldType="PICTURE"
      case ("B")
         FieldType="BINARY DATA"
      case ("G")
         FieldType="OLE object"
      case ("I")
         FieldType="Long INT"
      case ("O")
         FieldType="double IEEE"
      case default
         FieldType="unknow"
  end select
 else
  FieldType= ""
endif
FieldType = db%f(iField)%FieldType//trim(FieldType)
end function

function iField(db, nome)
INTEGER:: iField
TYPE(DBFfile),    INTENT(IN):: db
CHARACTER(LEN=*), INTENT(IN):: nome
INTEGER:: i
do i = 1, db%nFields
  if (db%f(i)%FieldName == nome) then
     iField = i
     return
  end if
end do
iField = 0
end function

subroutine DisplayStruct(database, stri)
TYPE(DBFfile), INTENT(IN):: database
CHARACTER(LEN=*), INTENT(OUT):: stri
CHARACTER(LEN = 1024):: LL
INTEGER:: i, itemp
if (.NOT. ASSOCIATED(database%F) ) then
  stri="- Database non valido -"
 else
  stri=""
  WRITE(LL, "(A)") "---- begin Display struttura DataBase--------------------------------- "
  call AttaccaLinea(stri, LL)
  WRITE(LL, "(A, 1X, Z2.2)") "Type of file ", database%Head%byte00
  call AttaccaLinea(stri, LL)
  WRITE(LL, "(A, 1X, 2(I2.2, '/'), I4.4)") "Last updated ", database%Head%d, database%Head%m, database%Head%y+1900
  call AttaccaLinea(stri, LL)
  WRITE(LL, "(A, I10, A)") "il file contiene ",   NumRecords(database), " records "
  call AttaccaLinea(stri, LL)
  call AttaccaLinea(stri, "---------------------------------------------")
  WRITE(LL, "(A, I5, A, I8, A)") "il record contiene ", NumFields(database), " campi, ", database%Head%RecordSize, " bytes"
  call AttaccaLinea(stri, LL)
  call AttaccaLinea(stri, "---------------------------------------------")
  itemp = 0
  do i = 1, NumFields(database)
    WRITE(LL, "(1X, I2.2, 2(1X, A), 2I5, I10)") i, FieldName(database, i), FieldType(database, i), FieldLen(database, i), &
                                     & FieldDec(database, i), database%f(i)%FieldAddress
    call AttaccaLinea(stri, LL)
    itemp = itemp+FieldLen(database, i)
  end do
  call AttaccaLinea(stri, "----end Display struttura DataBase--------------------------------- ")
endif
end subroutine

subroutine AttaccaLinea(stri, linea)
CHARACTER(LEN=*), INTENT(INOUT):: stri
CHARACTER(LEN=*), INTENT(IN)   :: linea
if (stri/="") stri = TRIM(stri)//CHAR(13)//CHAR(10)
stri = TRIM(stri)//linea
end subroutine


subroutine DBTest(nome)
TYPE(DBFfile):: database
INTEGER:: i
CHARACTER(LEN = 1024):: linea
CHARACTER(LEN = 20480):: stri
CHARACTER(LEN=*), INTENT(IN):: nome

call InitDbf(TRIM(nome)//".dbf", database, 11)
OPEN(12, FILE = TRIM(nome)//".txt.",FORM="formatted")
call DisplayStruct(database, stri)
WRITE(12, "(A)") TRIM(stri)
call DisplayFieldNamesLinea(database, linea)
WRITE(12, "(A)") TRIM(linea)
do i = 1, NumRecords(database)
  call LoadRecord(database, i)
  call DisplayRecordLinea(database, linea)
  WRITE(12, "(A)") TRIM(linea)
end do
call CloseDbf(database)
end subroutine


subroutine DBF_to_SQL(nomeDbf, nomeSql, tableName)
TYPE(DBFfile):: database
INTEGER:: i, j
CHARACTER(LEN = 24):: aa
CHARACTER(LEN=*), INTENT(IN):: nomeDbf, nomeSql, tableName

call InitDbf(TRIM(nomeDbf), database, 11)
OPEN(12, FILE = TRIM(nomeSql), FORM="formatted")
write(12, "(A)") "DROP TABLE "//trim(tableName) //" ;"
write(12, "(A)", advance="YES" )"CREATE TABLE "//tablename//" ( "
write(12, "(A)", advance="NO" )"cat INTEGER PRIMARY KEY AUTOINCREMENT "
do i = 1, NumFields(database)
  write(12, "(A)", advance="YES" )","
  write(12, "(A)", advance="NO" ) char(34)//trim(FieldName(database, i) )//char(34)
  select case (FieldType(database, i) )
       case ("FNUMERIC FLOAT")
           write(12, "(A)", advance="NO" ) " REAL /*"//FieldType(database, i)//" */  "
       case ("NNUMERIC FIX")
           if (FieldDec(database, i) == 0) then
              write(12, "(A)", advance="NO" ) " INTEGER /*"//FieldType(database, i)//" */  "
             else
              write(12, "(A)", advance="NO" ) " REAL /*"//FieldType(database, i)//" */  "
           endif
       case default
           write(12, "(A, I3, A)", advance="NO" ) " VARCHAR(", FieldLen(database, i), ")  /*"//FieldType(database, i)//" */"
  end select
end do
write(12, "(A)", advance="YES" ) "); "

write(12, "(A)") "BEGIN TRANSACTION; "
do i = 1, NumRecords(database)
  call LoadRecord(database, i)
  write(aa, "(I10)") i
  write(12, "(A)", advance="NO" ) "INSERT INTO "//trim(tablename)//" VALUES ("//trim(adjustl(aa))
  do j = 1, database%nFields
    write(12, "(A)", advance="NO" ) ","
    call FieldToSQL(database, j, 12)
  end do
  write(12, "(A)", advance="YES" ) "); "
end do
call CloseDbf(database)
write(12, "(A)") "COMMIT TRANSACTION; "
close(12)
end subroutine

subroutine FieldToSQL(db, ifield, unita)
TYPE(DBFfile), intent(in):: db
INTEGER, intent(in):: ifield
integer, intent(in):: unita
character(len = 256):: aa
!integer:: i, j, ii
integer:: i, ii
real:: x
aa = GetField(db, ifield)
if (aa=="") then
   write(unita, "(A)", ADVANCE="NO")  "NULL"
 else
        select case ( db%f(ifield)%FieldType )
          case ("N","F")
             aa = adjustl(aa)
             read(aa, "(F255.0)", iostat = ii) x
             if (ii /= 0) then
                write(unita, "(A)", ADVANCE="NO")  "NULL"
               else
                write(unita, "(A)", ADVANCE="NO") trim(aa)
             endif
          case default
!            j = 2
             write(unita, "(A)", ADVANCE="NO") "'"
             if (index(aa, "'") ==0 ) then
            write(unita, "(A)", ADVANCE="NO") trim(aa)
          else
                    do i = 1, len_trim(aa)
                  write(unita, "(A)", ADVANCE="NO") aa(i:i)
                  if (aa(i:i) == "'" ) write(unita, "(A)", ADVANCE="NO")  "'"
                enddo
         endif
             write(unita, "(A)", ADVANCE="NO") "'"
        end select
endif
end subroutine FieldToSQL



!function FieldToSQL(db, ifield)
!character(len = 256):: FieldToSQL
!TYPE(DBFfile), intent(in):: db
!INTEGER, intent(in):: ifield
!character(len = 256):: aa
!integer:: i, j, ii
!real:: x
!aa = GetField(db, ifield)
!if (aa=="") then
!   FieldToSQL= "NULL"
! else
!       select case ( db%f(ifield)%FieldType )
!         case ("N","F")
!            aa = adjustl(aa)
!            read(aa, "(F255.0)", iostat = ii) x
!            if (ii /= 0) then
!               FieldToSQL= "NULL"
!              else
!               FieldToSQL = adjustl(aa)
!            endif
!         case default
!            j = 2
!            FieldToSQL= "'"
!                do i = 1, len_trim(aa)
!                FieldToSQL(j:j) = aa(i:i)
!                j = j+1
!                    if (aa(i:i) == "'" ) then
!                  FieldToSQL(j:j) = "'"
!                  j = j+1
!                endif
!            enddo
!            FieldToSQL(j:j) = "'"
!       end select
!endif
!end function FieldToSQL



function FindRecord(db, nomeField, valore, next)
INTEGER:: FindRecord
TYPE(DBFfile):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField, valore
LOGICAL, INTENT(IN), OPTIONAL:: next
INTEGER:: i, j

CHARACTER(LEN = 1):: tipo
CHARACTER(LEN = 20):: for
CHARACTER(LEN = 256):: val1
REAL(KIND = R32b):: xval
INTEGER:: inizio

inizio = 1
if (PRESENT(next)) then
  if (next) then
    inizio = db%iRecord+1
  endif
endif

FindRecord = 0
j = iField(db, nomeField)
if (j == 0) return
tipo = db%f(j)%FieldType

select case (tipo)
  case ("N")
    READ(valore, "(F20.0)") xval
    if (db%f(j)%Decimal > 0) then
      WRITE(for, "('(F',I2.2, '.',I2.2, ')')") db%f(j)%FieldLength, db%f(j)%Decimal
      WRITE(val1, for) xval
     else
      WRITE(for, "('(I',I2.2, ')')") db%f(j)%FieldLength
      WRITE(val1, for) INT(xval)
    endif
  case ("F")
    READ(valore, "(F20.0)") xval
    WRITE(for, "('(E',I2.2, '.',I2.2, ')')") db%f(j)%FieldLength, db%f(j)%Decimal
    WRITE(val1, for) xval
  case default
    val1 = valore
end select

do i = inizio, NumRecords(db)
   call LoadRecord(db, i)
   if ((GetField(db, j) == val1)) then
     FindRecord = i
     return
   endif
end do
end function

subroutine CreaDB(nome, nfields, NomiCampi, TipoCampi, lungCampi, decimCampi, unita, esito)
CHARACTER(LEN=*), INTENT(IN):: nome
INTEGER, INTENT(IN):: nfields
CHARACTER(LEN=*), DIMENSION(nfields), INTENT(IN):: NomiCampi
CHARACTER(LEN = 1), DIMENSION(nfields), INTENT(IN):: TipoCampi
integer         , DIMENSION(nfields), INTENT(IN):: lungCampi
integer         , DIMENSION(nfields), INTENT(IN):: decimCampi
CHARACTER(LEN = 11):: NomeField, datadbf
INTEGER, INTENT(IN), OPTIONAL:: unita
LOGICAL, INTENT(OUT), OPTIONAL:: esito
!TipoCampi -> C ascii D date yyyymmdd F numeric N numeric (int?) L logical "YyNnTtFf ?"

INTEGER:: uni, Hsize, i

uni = 11
if (PRESENT(esito) ) esito= .false.
if (PRESENT(unita) ) then
   if (unita > 1) uni = unita
endif
uni = UnitaLibera(uni)
if (.not. Stream_Open(uni = uni, fileName = nome, scrittura= .true. , stato = 4)) return


! dbf version number     plain dbf                    bytes  0 :  0
call Stream_Write (uni, 3, nbytes = 1, posizione = 1)

! date of last update                                 bytes  1 :  3      y-1900, m, d
datadbf = data_dbf()
call Stream_Write (uni, datadbf, nbytes = 3)

! number of records in file       0 records nel file  bytes  4 :  7
call Stream_Write (uni, 0, nbytes = 4)

! Header size in bytes                         bytes  8 :  9
HSize = 32* (nfields+1 ) + 1
call Stream_Write (uni, Hsize, nbytes = 2, unsigned=.true.)

! Record size   (compreso deleted flag)        bytes 10 : 11
call Stream_Write (uni, SUM(lungCampi, 1)+ 1, nbytes = 2, unsigned=.true.)

! Reserved                                     bytes 12 : 13
call Stream_Write (uni, 0, nbytes = 2)

! Incomplete transaction                       bytes 14 : 14
call Stream_Write (uni, 0, nbytes = 1)

! Encrypted        normal visible              bytes 15 : 15
call Stream_Write (uni, 0, nbytes = 1)

! Free record thread (reserved for LAN only)   bytes 16 : 19
call Stream_Write (uni, 0, nbytes = 4)

! Reserved for multiuser dBASE)                bytes 20 : 27
call Stream_Write (uni, 0, nbytes = 4)
call Stream_Write (uni, 0, nbytes = 4)

! MDX flag (index)   index upon demand         bytes 28 : 28
call Stream_Write (uni, 0, nbytes = 1)

! Language driver    windows ANSI              bytes 29 : 29
call Stream_Write (uni, 3, nbytes = 1)

! Reserved                                     bytes 30 : 31
call Stream_Write (uni, 0, nbytes = 2)



! Field descriptors-------------------------------------
do i = 1, nfields
  nomefield = TRIM(NomiCampi(i) )//CHAR(0)
  ! field name
  call Stream_Write (uni, nomefield, nbytes = 11)

  !field type
  call Stream_Write (uni, TipoCampi(i), nbytes = 1)

  ! field address in memory
  call Stream_Write (uni, 0, nbytes = 4)

  ! field length
  call Stream_Write (uni, lungCampi(i), nbytes = 1, unsigned=.true.)

  ! decimal count
  call Stream_Write (uni, decimCampi(i), nbytes = 1, unsigned=.true.)

  ! reserved
  call Stream_Write (uni, 0, nbytes = 2)

  ! work area ID
  call Stream_Write (uni, 0, nbytes = 1)

  ! reserved for multi-user dB
  call Stream_Write (uni, 0, nbytes = 2)

  ! reserved for SET FIELDS
  call Stream_Write (uni, 0, nbytes = 1)

  ! reserved
  call Stream_Write (uni, 0, nbytes = 4)
  call Stream_Write (uni, 0, nbytes = 2)
  call Stream_Write (uni, 0, nbytes = 1)

  ! index field flag
  call Stream_Write (uni, 0, nbytes = 1)

end do
!--------------------------------------------------------

! Header Record Terminator
  call Stream_Write (uni, 13, nbytes = 1)

! End_Of_File
  call Stream_Write (uni, 26, nbytes = 1)
call Stream_Close(uni)
if (PRESENT(esito) ) esito= .true.

end subroutine


subroutine Add_Record(db)
TYPE(DBFfile), INTENT(inout):: db
INTEGER:: ibyte
if (.not. db%scrittura) return
ibyte = db%Head%HeaderSize+ (db%Head%Nrecord*db%Head%RecordSize)+ 1

db%Record=""
call Stream_Write (db%uni, CHAR(32)   , nbytes = 1, posizione = ibyte)
call WriteDBrecord(db)
call Stream_Write (db%uni, 26, nbytes = 1)  ! End_Of_File

db%Head%Nrecord = db%Head%Nrecord+1
call Stream_Write (db%uni, db%Head%Nrecord, nbytes = 4, posizione = 5)
db%iRecord = db%Head%Nrecord
end subroutine

subroutine CompattaDB(db)
TYPE(DBFfile), INTENT(inout):: db
INTEGER:: i, nre
if (.not. db%scrittura) return

do i = 1, db%NFields
  if ( db%f(i)%FieldType=="N") then
    if ( db%f(i)%Decimal /= 0) then
      db%f(i)%FieldType="F"
      call Stream_Write (db%uni,  "F" , nbytes = 1, posizione = i*32+12)
    endif
  endif
end do


nre = 0
do i = 1, db%Head%Nrecord
  call LoadRecord(db, i)
  if ( db%del ) cycle
  nre = nre+1
  db%iRecord = nre
  call Scrivi_Record(db)
end do
call Stream_Write (db%uni, 26, nbytes = 1)  ! End_Of_File
db%Head%Nrecord = nre
call Stream_Write (db%uni, db%Head%Nrecord, nbytes = 4, posizione = 5)
db%iRecord = db%Head%Nrecord
call DBCompattaFile(db)
end subroutine


subroutine DBCompattaFile(db)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN = 1024):: nomedb
LOGICAL:: aperto, nominato
INTEGER:: nbytes, ntotbytes, i
CHARACTER(LEN = 1024):: buf
integer:: file177, file178
INQUIRE(db%uni, OPENED = aperto, NAMED = nominato, NAME = nomedb)
if (aperto .AND. nominato) then
   ntotbytes = db%Head%HeaderSize+db%Head%Nrecord*db%Head%RecordSize+1
   call CloseDbf(db)

   if (Stream_Open(file178, nomedb   , scrittura=.false., stato = 1) .and. &
      (Stream_Open(file177, "tmp.dbf", scrittura=.true. , stato = 3) )  ) then  ! scratch file
      do i = 1, ntotbytes, 1024
        nbytes = MIN(1024, (ntotbytes-i+ 1))
        buf = Stream_Read_Char(file178, nbytes, i)
        call Stream_Write(file177, buf, nbytes, i)
      end do
      call Stream_Close(file178)

      if (Stream_Open(file178, nomedb   , scrittura=.true., stato = 4)) then
         do i = 1, ntotbytes, 1024
           nbytes = MIN(1024, (ntotbytes-i+ 1))
           buf = Stream_Read_Char(file177, nbytes, i)
           call Stream_Write(file178, buf, nbytes, i)
         end do
         call Stream_Close(file177)
        else
         call Stream_Close(file177)
         STOP "errore nella scittura: backup del DB in tmp.dbf"
      end if
   endif
endif
end subroutine




subroutine WriteDBrecord(db)
TYPE(DBFfile), INTENT(in):: db
INTEGER:: i
do i = 1, db%Head%RecordSize-1    ! RecordSize comprende Flag cancellazione
  call Stream_Write (db%uni, db%Record(i), nbytes = 1)
end do
end subroutine WriteDBrecord


subroutine Scrivi_Record(db)
TYPE(DBFfile), INTENT(inout):: db
INTEGER:: ibyte
CHARACTER(LEN = 1):: flag
if (.not. db%scrittura) return
if (db%iRecord < 1  .OR. db%iRecord > db%head%Nrecord ) return
ibyte = db%Head%HeaderSize+ (db%iRecord-1) * db%Head%RecordSize+1
if ( db%del ) then
  flag="*"
 else
  flag=" "
endif
call Stream_Write (db%uni, flag   , nbytes = 1, posizione = ibyte)
call WriteDBrecord(db)
end subroutine

subroutine Del_Record(db)
TYPE(DBFfile), INTENT(inout):: db
if (.not. db%scrittura) return
db%del= .true.
db%Record= ""
call Scrivi_Record(db)
end subroutine Del_Record

subroutine Set_Record(db, stri)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: stri
db%Record = TRANSFER(stri, db%record, db%Head%RecordSize-1)
end subroutine

subroutine Set_Field_stri(db, nomeField, stri)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField
CHARACTER(LEN=*), INTENT(IN):: stri
INTEGER:: i

i = iField(db, nomeField)
if (i == 0) return
call Set_Field_stri_direct(db, i, stri)
end subroutine


subroutine Set_Field_stri_direct(db, iField, stri)
TYPE(DBFfile), INTENT(inout):: db
integer         , INTENT(IN):: iField
CHARACTER(LEN=*), INTENT(IN):: stri
CHARACTER(LEN = 256):: ss
INTEGER:: i, inizio, fine

i = iField
if (i == 0) return
ss = stri

inizio = db%f(i)%FieldAddress
fine  = db%f(i)%FieldAddress+db%f(i)%FieldLength-1
db%Record(inizio: fine)= TRANSFER(ss, db%record, db%f(i)%FieldLength)
end subroutine



subroutine Set_Field_real_direct(db, iField, x)
TYPE(DBFfile), INTENT(inout):: db
integer, INTENT(IN):: iField
real, INTENT(IN):: x
CHARACTER(LEN = 20):: stri
CHARACTER(LEN = 10):: formato
INTEGER:: inizio, fine
integer(kind = I16b):: i2
integer(kind = I32b):: i4
real(kind = R64b)    :: r8

if (iField <= 0 .or. iField > db%nFields) return
inizio = db%f(iField)%FieldAddress
fine  = db%f(iField)%FieldAddress+db%f(iField)%FieldLength-1

select case ( db%f(iField)%FieldType  )
  case("F")
      WRITE(formato, "('(F',I3.3, '.',I3.3, ')')")  db%f(iField)%FieldLength, db%f(iField)%Decimal
      WRITE(stri, formato) x
      if (stri(1:1)=="*") then
        WRITE(formato, "('(E',I3.3, '.',I3.3, ')')")  db%f(iField)%FieldLength, db%f(iField)%FieldLength-5
        WRITE(stri, formato) x
      endif
      db%Record(inizio: fine)= TRANSFER(stri, db%record, db%f(iField)%FieldLength)
  case("N")
      if (db%f(iField)%Decimal == 0) then
        WRITE(formato, "('(I',I3.3, ')')")  db%f(iField)%FieldLength
        WRITE(stri, formato) NINT(x)
       else
        WRITE(formato, "('(F',I3.3, '.',I3.3, ')')")  db%f(iField)%FieldLength, db%f(iField)%Decimal
        WRITE(stri, formato) x
      endif
    case ("2")
        i2 = x
      stri = transfer(i2, stri)
    case ("I")
        i4 = x
      stri = transfer(i4, stri)
    case ("O")
        R8 = x
      stri = transfer(R8, stri)
end select
db%Record(inizio: fine)= TRANSFER(stri, db%record, db%f(iField)%FieldLength)
end subroutine





subroutine Set_Field_real(db, nomeField, x)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField
real, INTENT(IN):: x
INTEGER:: i
i = iField(db, nomeField)
if (i /= 0) call Set_Field_real_direct(db, i, x)
end subroutine

subroutine Set_Field_integer(db, nomeField, iVal)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField
integer,          INTENT(IN):: iVal
INTEGER:: i
i = iField(db, nomeField)
if (i /= 0) call Set_Field_integer_direct(db, i, iVal)
end subroutine


subroutine Set_Field_integer_direct(db, iFF, iVal)
TYPE(DBFfile), INTENT(inout):: db
INTEGER,          INTENT(IN):: iFF
integer,          INTENT(IN):: iVal
integer(kind = I16b):: i2
integer(kind = I32b):: i4
real(kind = R64b)    :: r8
CHARACTER(LEN = 20):: stri
CHARACTER(LEN = 10):: formato
INTEGER:: inizio, fine
if (iFF <= 0 .or. iFF > db%nFields) return
inizio = db%f(iFF)%FieldAddress
fine  = db%f(iFF)%FieldAddress+db%f(iFF)%FieldLength-1
select case(db%f(iFF)%FieldType)
  case("F")
      WRITE(formato, "('(F',I3.3, '.',I3.3, ')')")  db%f(iFF)%FieldLength, db%f(iFF)%Decimal
      WRITE(stri, formato) REAL(iVal)
      if (stri(1:1)=="*") then
        WRITE(formato, "('(E',I3.3, '.',I3.3, ')')")  db%f(iFF)%FieldLength, db%f(iFF)%FieldLength-5
        WRITE(stri, formato) REAL(iVal)
      endif
    case ("N")
    if (db%f(iFF)%Decimal == 0) then
      WRITE(formato, "('(I',I3.3, ')')")  db%f(iFF)%FieldLength
      WRITE(stri, formato) iVal
     else
      WRITE(formato, "('(F',I3.3, '.',I3.3, ')')")  db%f(iFF)%FieldLength, db%f(iFF)%Decimal
      WRITE(stri, formato) REAL(iVal)
    endif
    case ("2")
        i2 = iVal
      stri = transfer(i2, stri)
    case ("I")
        i4 = iVal
      stri = transfer(i4, stri)
    case ("O")
        R8 = iVal
      stri = transfer(R8, stri)
end select

db%Record(inizio: fine)= TRANSFER(stri, db%record, db%f(iFF)%FieldLength)
end subroutine

subroutine Set_Field_logical(db, nomeField, x)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField
logical, INTENT(IN):: x
CHARACTER(LEN = 20):: stri

INTEGER:: i, inizio, fine
i = iField(db, nomeField)
if (i == 0) return
inizio = db%f(i)%FieldAddress
fine  = db%f(i)%FieldAddress+db%f(i)%FieldLength-1
if (db%f(i)%FieldType/="L") return
if (x) then
  stri="T"
 else
  stri="F"
endif
db%Record(inizio: fine)= TRANSFER(stri, db%record, db%f(i)%FieldLength)
end subroutine


subroutine Set_Field_data(db, nomeField, giorno, mese, anno)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField
integer, INTENT(IN)::  giorno, mese, anno
CHARACTER(LEN = 20):: stri
INTEGER:: i, inizio, fine
i = iField(db, nomeField)
if (i == 0) return
inizio = db%f(i)%FieldAddress
fine  = db%f(i)%FieldAddress+db%f(i)%FieldLength-1
if (db%f(i)%FieldType/="D") return
WRITE(stri, "(I4.4, I2.2, I2.2)") anno, mese, giorno
db%Record(inizio: fine)= TRANSFER(stri, db%record, db%f(i)%FieldLength)
end subroutine

function DATA_DBF()
CHARACTER(LEN = 3) data_dbf
CHARACTER(LEN = 8) date
INTEGER:: yy, mm, dd

call DATE_AND_TIME(date)
READ(date, "(I4, I2, I2)") yy, mm, dd
yy = yy-1900
DATA_DBF(1:1)= TRANSFER(yy, DATA_DBF)
DATA_DBF(2:2)= TRANSFER(mm, DATA_DBF)
DATA_DBF(3:3)= TRANSFER(dd, DATA_DBF)
end function


subroutine CreaIndice(db, nomeField)
TYPE(DBFfile), INTENT(inout):: db
CHARACTER(LEN=*), INTENT(IN):: nomeField
INTEGER:: n, i, j
CHARACTER(LEN = 40):: aa
if (ASSOCIATED(db%indice)  ) DEALLOCATE(db%indice)
if (db%scrittura) return
n = NumRecords(db)
if (n < 1) return
j = iField(db, nomeField )
if (j == 0) return
ALLOCATE(db%indice(n) )
do i = 1, n
 call LoadRecord(db, i)
 aa = GetField(db, j)
 READ(aa, "(I40)") db%indice(i)
end do
end subroutine


function FindIndice(db, indi)
INTEGER                     :: FindIndice
TYPE(DBFfile), INTENT(inout):: db
INTEGER, INTENT(IN)        :: indi
INTEGER:: i
FindIndice = 0
if (.not. ASSOCIATED(db%indice)  ) return
do i = 1, NumRecords(db)
  if (db%indice(i)== indi ) then
       FindIndice = i
       return
  endif
end do
end function

subroutine NormalizzaDB(nomeDB)
CHARACTER(LEN=*), INTENT(IN):: nomeDB
TYPE(DBFfile):: db
INTEGER:: i, j, nre, ii
REAL:: x
LOGICAL:: esit
CHARACTER(LEN = 256):: Atemp

call InitDbf( nomeDB, db, ConsentiScrittura= .true., esito = esit)
if (.NOT. esit) return

do i = 1, db%NFields
!  if ( db%f(i)%FieldType=="N") then
!    if ( db%f(i)%Decimal /= 0) then
!      db%f(i)%FieldType="F"
!      call Stream_Write (db%uni,  "F" , nbytes = 1, posizione = i*32+12)
!    endif
!  endif

  if (  db%f(i)%FieldType=="N") then
      db%f(i)%Decimal = 2
      call Stream_Write (db%uni,  db%f(i)%Decimal, nbytes = 1, posizione = i*32+18)
  endif
end do

nre = 0
do i = 1, db%Head%Nrecord
  call LoadRecord(db, i)
  if ( db%del ) cycle
  nre = nre+1
  db%iRecord = nre
  do j = 1, db%NFields
    if (db%f(j)%FieldType=="N".or. db%f(j)%FieldType=="F" ) then
      Atemp = GetField(db, j)
      read(Atemp, "(F40.0)", iostat = ii) x
!      READ(GetField(db, j), "(F40.0)", IOSTAT = ii ) x
      if (ii == 0) then
        call Set_Field(db, j, x)
       else
        call Set_Field(db, j, -999.99)
      endif
    endif
  enddo
  call Scrivi_Record(db)
end do
call Stream_Write (db%uni, 26, nbytes = 1)  ! End_Of_File
db%Head%Nrecord = nre
call Stream_Write (db%uni, db%Head%Nrecord, nbytes = 4, posizione = 5)
db%iRecord = db%Head%Nrecord
call DBCompattaFile(db)
end subroutine

function UnitaLibera(i)
integer:: UnitaLibera
integer, intent(in):: i
logical:: occupato
integer:: j
j = i
 do
  inquire(j, OPENED = occupato)
  if (.not. occupato) exit
  j = j+1
enddo
UnitaLibera = j
end function UnitaLibera


end module









module GestoreCampi
USE DBF
implicit none
private
PUBLIC:: ResetCampi, SetCampo, CreaFileDb
INTEGER, parameter:: maxFields = 128
CHARACTER(LEN = 10), DIMENSION(maxFields):: NomiCampi
CHARACTER(LEN = 1), DIMENSION(maxFields):: TipoCampi   ! C ascii D date yyyymmdd F numeric N numeric (int?) L logical "YyNnTtFf ?"
integer         , DIMENSION(maxFields):: lungCampi
integer         , DIMENSION(maxFields):: decimCampi

contains

 subroutine ResetCampi()
     NomiCampi = ""
     TipoCampi = ""
     lungCampi =  0
     decimCampi=  0
 end subroutine

 subroutine SetCampo(nome, tipo, lunghezza, decimali)
  INTEGER, INTENT(IN)::  lunghezza, decimali
  CHARACTER(LEN=*), INTENT(IN):: nome, tipo
  INTEGER:: i
  do i = 1, maxFields
   if (NomiCampi(i)=="" .or.  NomiCampi(i)== nome) then
     NomiCampi (i)= nome
     TipoCampi (i)= tipo
     lungCampi (i)= lunghezza
     decimCampi(i)= decimali
     return
   end if
  end do
 end subroutine

 function ContaCampi()
 INTEGER:: ContaCampi
 INTEGER:: i
  do i = 1, maxFields
   if (NomiCampi(i)=="" ) exit
  end do
  ContaCampi = i-1
 end function

 function CreaFileDb(nome)
   LOGICAL::  CreaFileDb
   CHARACTER(LEN=*), INTENT(IN):: nome
   INTEGER:: nfields
   nfields = ContaCampi()
   if (nfields < 1) return
   call CreaDB(TRIM(nome), nfields, NomiCampi, TipoCampi, lungCampi, decimCampi, esito = CreaFileDb)
 end function CreaFileDb



end module

