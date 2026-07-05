program test_dgebrd_insuff_lwork
implicit none

external dgebrd

! M = N = 129, min(m,n) = 129 > 128 (blocked path)
! LWORK = 600 < (M+N)*32 = 8256 but >= (M+N)*2 = 516
! So dgebrd reduces nb to floor(600/258) = 2
integer, parameter :: m = 129
integer, parameter :: n = 129
integer, parameter :: lda = m
integer, parameter :: minmn = min(m,n)
integer, parameter :: lwork = 600

double precision :: a(lda, n)
double precision :: d(minmn)
double precision :: e(minmn-1)
double precision :: tauq(minmn)
double precision :: taup(minmn)
double precision :: work(lwork)
integer :: info

integer :: i, j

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
print *, 'LWORK:', lwork

call dgebrd(m, n, a, lda, d, e, tauq, taup, work, lwork, info)

print *, 'D:'
do i = 1, minmn
    write(*,'(ES25.17E3)') d(i)
end do

print *, 'E:'
do i = 1, minmn-1
    write(*,'(ES25.17E3)') e(i)
end do

print *, 'TAUQ:'
do i = 1, minmn
    write(*,'(ES25.17E3)') tauq(i)
end do

print *, 'TAUP:'
do i = 1, minmn
    write(*,'(ES25.17E3)') taup(i)
end do

print *, 'WORK(1):'
write(*,'(ES25.17E3)') work(1)

print *, 'INFO:', info

end program test_dgebrd_insuff_lwork
