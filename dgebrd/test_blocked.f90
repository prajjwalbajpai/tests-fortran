program test_dgebrd_blocked
implicit none

external dgebrd

! Parameters
integer, parameter :: m = 129
integer, parameter :: n = 129
integer, parameter :: lda = m
integer, parameter :: lwork = 20000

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
! Large square case:
!   min(m,n) = 129
!   This is meant to cross the blocked-code crossover branch.
!
! A is initialized with a simple deterministic pattern.
! ------------------------------------------------------------
do j = 1, n
    do i = 1, m
        a(i,j) = dble(10*i + j) / 100.0d0
    end do
end do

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

end program test_dgebrd_blocked
