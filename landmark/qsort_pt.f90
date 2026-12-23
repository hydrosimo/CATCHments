!-----------------------------------------------------------------------------
!
! QSORT Pointer
!
! Quicksort
!
!
! NB: ordimamento non viene fatto fisicamente come in qsort_old ma solo cambiamdo
! il puntmento dei puntatori.
!
!-----------------------------------------------------------------------------

  subroutine qsort_pt(nel,arr,brr)

  use pnt_net
  implicit none


  integer(IEP) nel,MM,NSTACK
  type(Z_type), intent(inout), dimension(:) :: arr
  type(qoi_type), intent(inout), dimension(:) :: brr
  parameter (MM=7,NSTACK=50)
  

! il tipo di variabile � definito in questo modo
!type qoi_type
!    integer (kind=4), pointer :: id_pnt
!end type
!
!type Z_type
!    real (kind=4), pointer :: Z
!end type
! questa parte � di commento

! Sorts an array arr(1:nel) into ascending order using Quicksort, while
! making corresponding rearrangement of the array brr(1:nel).

  integer(kind=ISP) i,ir,j,jstack,k,l,istack(NSTACK)
  integer(kind=ISP), pointer :: b,temp_b
  real(kind=RSP), pointer :: a,temp_a
  jstack=0
  l=1
  ir=nel

! Insertion sort when subarray small enough.

1 if (ir-l.lt.MM) then
     do j=l+1,ir
        a => arr(j)%Z
        b => brr(j)%id_pnt
        do i=j-1,1,-1
           if (arr(i)%Z.le.a) goto 2
           arr(i+1)%Z => arr(i)%Z
           brr(i+1)%id_pnt => brr(i)%id_pnt
        end do
        i=0
2       arr(i+1)%Z => a
        brr(i+1)%id_pnt => b
     end do
     if (jstack.eq.0) return
     ir=istack(jstack) ! Pop stack and begin a new round of partiti
     l=istack(jstack-1)
     jstack=jstack-2
  else

! Choose median on left, center and right elements as partitioning eleme
! Also rearrange so that a(l+1) .leq. a(l) .leq. a(ir).

     k=(l+ir)/2
     temp_a => arr(k)%Z
     arr(k)%Z => arr(l+1)%Z
     arr(l+1)%Z => temp_a
     temp_b => brr(k)%id_pnt
     brr(k)%id_pnt => brr(l+1)%id_pnt
     brr(l+1)%id_pnt => temp_b
     if (arr(l+1)%Z.gt.arr(ir)%Z) then
        temp_a => arr(l+1)%Z
        arr(l+1)%Z => arr(ir)%Z
        arr(ir)%Z => temp_a
        temp_b => brr(l+1)%id_pnt
        brr(l+1)%id_pnt => brr(ir)%id_pnt
        brr(ir)%id_pnt => temp_b
     end if
     if (arr(l)%Z.gt.arr(ir)%Z) then
        temp_a => arr(l)%Z
        arr(l)%Z => arr(ir)%Z
        arr(ir)%Z => temp_a
        temp_b => brr(l)%id_pnt
        brr(l)%id_pnt => brr(ir)%id_pnt
        brr(ir)%id_pnt => temp_b
     end if
     if (arr(l+1)%Z.gt.arr(l)%Z) then
        temp_a => arr(l+1)%Z
        arr(l+1)%Z => arr(l)%Z
        arr(l)%Z => temp_a
        temp_b => brr(l+1)%id_pnt
        brr(l+1)%id_pnt => brr(l)%id_pnt
        brr(l)%id_pnt => temp_b
     end if

! Initialize pointers for partitioning.

     i=l+1
     j=ir
     a => arr(l)%Z ! Partitioning element.
     b => brr(l)%id_pnt
3    continue ! Beginning of innermost loop.
     i=i+1 ! Scan up to find element .gt. a.
     if (arr(i)%Z.lt.a) goto 3
4    continue
     j=j-1 ! Scan down to find element .lt. a.
     if (arr(j)%Z.gt.a) goto 4
     if (j.lt.i) goto 5 ! Pointers crossed. Partitioning complete.
     temp_a => arr(i)%Z ! Exchange elements of both arrays.
     arr(i)%Z => arr(j)%Z
     arr(j)%Z => temp_a
     temp_b => brr(i)%id_pnt
     brr(i)%id_pnt => brr(j)%id_pnt
     brr(j)%id_pnt => temp_b
     goto 3 ! End of the innermost loop.
5    arr(l)%Z => arr(j)%Z ! Insert partitioning element in both arrays.
     arr(j)%Z => a
     brr(l)%id_pnt => brr(j)%id_pnt
     brr(j)%id_pnt => b
     jstack=jstack+2

! Push pointers to larger subarray on stack, process smaller subarray
! immediately.

     if (jstack.gt.NSTACK) then
        write(6,*) 'NSTACK too small!'
        stop
     end if
     if (ir-i+1.ge.j-l) then
        istack(jstack)=ir
        istack(jstack-1)=i
        ir=j-1
     else
        istack(jstack)=j-1
        istack(jstack-1)=l
        l=i
     end if
  end if
  goto 1

  end subroutine qsort_pt
