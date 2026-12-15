#!/usr/bin/env perl
use strict;
use warnings;

my @table;

if (!@ARGV) {
    warn "You didn't specify any inputs; use `-` for STDIN\n";
    exit 0;
}

for my $file (@ARGV) {
    my $input;
    if ($file eq '-') {
        $input = \*STDIN;
    } else {
        open $input, '<', $file or die "Cannot open '$file': $!\n";
    }

    while (my $line = <$input>) {
        my $text = $line;
        $text =~ s/\r?\n\z//;

        if ($text =~ /^\|/) {
            push @table, parse_row($text);
            next;
        }

        print_table(\@table) if @table;
        @table = ();
        print $line;
    }

    close $input or die "Cannot close '$file': $!\n" if $file ne '-';
}

print_table(\@table) if @table;

sub parse_row {
    my ($line) = @_;
    $line =~ s/^\|//;
    $line =~ s/\|\s*\z//;

    my @cells = split /\|/, $line, -1;
    for my $cell (@cells) {
        $cell =~ s/^\s+|\s+$//g;
    }

    my @alignments;
    my $is_rule = 1;
    for my $cell (@cells) {
        if ($cell !~ /^(:)?(-{3,})(:)?$/) {
            $is_rule = 0;
            last;
        }

        my ($left_colon, $right_colon) = ($1, $3);
        my $alignment = defined($left_colon)
            ? (defined($right_colon) ? 'center' : 'left')
            : (defined($right_colon) ? 'right' : undef);
        push @alignments, $alignment;
    }

    return {
        cells      => \@cells,
        is_rule    => $is_rule,
        alignments => \@alignments,
    };
}

sub print_table {
    my ($rows) = @_;
    return unless @$rows;

    my $column_count = 0;
    for my $row (@$rows) {
        my $count = scalar @{ $row->{cells} };
        $column_count = $count if $count > $column_count;
    }

    my @widths = (0) x $column_count;
    for my $row (@$rows) {
        for my $column (0 .. $#{ $row->{cells} }) {
            my $length = length($row->{cells}[$column]);
            $length += 2 unless $row->{is_rule};
            $widths[$column] = $length if $length > $widths[$column];
        }
    }

    my @alignments = ('left') x $column_count;
    my @alignment_set = (0) x $column_count;
    for my $row (@$rows) {
        next unless $row->{is_rule};
        for my $column (0 .. $#{ $row->{alignments} }) {
            my $alignment = $row->{alignments}[$column];
            next unless defined $alignment;
            next if $alignment_set[$column];
            $alignments[$column] = $alignment;
            $alignment_set[$column] = 1;
        }
    }

    for my $row (@$rows) {
        if ($row->{is_rule}) {
            my @formatted;
            for my $column (0 .. $#{ $row->{cells} }) {
                my ($left_colon, $dashes, $right_colon) =
                    $row->{cells}[$column] =~ /^(:?)(-+)(:?)$/;
                my $dash_count = $widths[$column]
                    - length($left_colon) - length($right_colon);
                $dash_count = length($dashes) if length($dashes) > $dash_count;
                push @formatted,
                    $left_colon . ('-' x $dash_count) . $right_colon;
            }
            print '|', join('|', @formatted), "|\n";
            next;
        }

        my @formatted;
        for my $column (0 .. $column_count - 1) {
            my $cell = $row->{cells}[$column] // '';
            my $padding = $widths[$column] - 2 - length($cell);
            my ($left_padding, $right_padding) = (0, $padding);

            if ($alignments[$column] eq 'right') {
                ($left_padding, $right_padding) = ($padding, 0);
            } elsif ($alignments[$column] eq 'center') {
                $left_padding = int($padding / 2);
                $right_padding = $padding - $left_padding;
            }

            push @formatted,
                (' ' x ($left_padding + 1))
                . $cell
                . (' ' x ($right_padding + 1));
        }

        print '|', join('|', @formatted), "|\n";
    }
}
