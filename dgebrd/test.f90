program test_dgebrd_small
implicit none

external dgebrd

! Parameters
integer, parameter :: m = 3
integer, parameter :: n = 2
integer, parameter :: lda = m
integer, parameter :: lwork = 100

! Arguments
double precision :: a(lda, n)
double precision :: d(min(m,n))
double precision :: e(min(m,n)-1)
double precision :: tauq(min(m,n))
double precision :: taup(min(m,n))
double precision :: work(lwork)
integer :: info

integer :: i, j

! ------------------------------------------------------------
! Upper bidiagonal case:
!   m >= n
!   DGEBRD reduces a 3x2 general matrix A to bidiagonal form.
!
! A is stored column-wise in Fortran order.
! ------------------------------------------------------------
a = reshape( (/ &
     4.0d0, -1.0d0,  2.5d0, &
     7.0d0,  8.5d0, -2.0d0  /), (/ lda, n /) )

d = 0.0d0
e = 0.0d0
tauq = 0.0d0
taup = 0.0d0
work = 0.0d0
info = 0

print *, 'M:', m
print *, 'N:', n
print *

print *, 'A before DGEBRD:'
do i = 1, m
    do j = 1, n
        write(*,'(ES25.17E3)', advance='no') a(i,j)
    end do
    print *
end do

call dgebrd(m, n, a, lda, d, e, tauq, taup, work, lwork, info)

print *
print *, 'A after DGEBRD:'
do i = 1, m
    do j = 1, n
        write(*,'(ES25.17E3)', advance='no') a(i,j)
    end do
    print *
end do

print *
print *, 'D:'
do i = 1, min(m,n)
    write(*,'(ES25.17E3)') d(i)
end do

print *
print *, 'E:'
do i = 1, min(m,n)-1
    write(*,'(ES25.17E3)') e(i)
end do

print *
print *, 'TAUQ:'
do i = 1, min(m,n)
    write(*,'(ES25.17E3)') tauq(i)
end do

print *
print *, 'TAUP:'
do i = 1, min(m,n)
    write(*,'(ES25.17E3)') taup(i)
end do

print *
print *, 'WORK(1):'
write(*,'(ES25.17E3)') work(1)

print *
print *, 'INFO:'
print *, info

end program test_dgebrd_small
