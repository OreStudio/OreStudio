# -*- mode: gnuplot; tab-width: 4; indent-tabs-mode: nil; -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
# Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
# Two curves of one currency, at one instant. The points are the discount
# factors the platform held for the two series of the currency, read at one
# as-of. A term is stated in years, and the zero rate is the continuously
# compounded rate the discount factor implies, -ln(P)/t.
#
# Regenerate with:
#   gnuplot doc/knowledge/domain/two_curves_of_one_currency.gp

set terminal pngcairo size 1100,620 font "Sans,11" background "#FFFFFF"
set output "doc/knowledge/domain/two_curves_of_one_currency.png"

set title "Two members of one currency's curves, at one instant"
set xlabel "maturity, years (log scale)"
set ylabel "zero rate, % per year"
set grid xtics ytics lt 0 lw 1 lc rgb "#E0E0E0"
set xtics ("1M" 0.0833, "3M" 0.25, "6M" 0.5, "1Y" 1, "2Y" 2, "5Y" 5, "10Y" 10, "30Y" 30)
set border 3
set tics nomirror
set key top right box opaque samplen 2
set logscale x
set xrange [0.07:40]
set yrange [3.4:5.05]

$gbp_sonia << EOD
0.25 0.98809989127510789
0.50 0.97613652819677466
1.00 0.95304488528160092
2.00 0.90945762791557083
5.00 0.79749539341945053
10.00 0.64879359408680926
30.00 0.34074823815791738
EOD

$gbp_libor_3m << EOD
0.0833 0.99594241756953561
0.25 0.98826821977864943
0.50 0.97643305463398977
1.00 0.95334148406831043
2.00 0.90976307635248121
5.00 0.79600609397428934
10.00 0.64341882807919937
EOD

plot $gbp_sonia using 1:(-log($2)/$1*100) with linespoints lw 2 pt 7 ps 1.1 lc rgb "#1F4E79" title "the overnight curve", \
     $gbp_libor_3m using 1:(-log($2)/$1*100) with linespoints lw 2 pt 5 ps 1.1 lc rgb "#B45309" title "the 3M term curve"
