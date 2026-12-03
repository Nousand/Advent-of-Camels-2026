use warnings;
use strict;

open my $file, '<', 'input.txt' or die 'couldnt open file: $!';

my %freq;
while (my $line = <$file>) {
    chomp $line;
    $freq{$line}++;
}
my $part1 = 1;
$part1 *= $_ for (sort { $freq{$b} <=> $freq{$a} } keys %freq)[0..2];
my $part2 = 1;
$part2 *= $_ for (sort { $freq{$a} <=> $freq{$b} } keys %freq)[0..2];
print "$part1\n$part2\n";

close $file;
