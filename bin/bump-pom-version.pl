#!/usr/bin/env perl
# Bump the project version, in place, wherever it lives:
#
#   scripts/update-version.pl 0.6.8
#
# - pom.xml: the first <version> (i.e. the project's own, ahead of any dependency versions).
# - Version.java:
#   - VERSION (exactly what was specified)
#   - VOCAB_VERSION (first two components as per this project's convention)
#
# Rewrites each file via a temp file and rename.
# Does not care about version string semantics other than
# using the first two components for VOCAB_VERSION.
#
# Options:
#   -c   commit the two changed files as "Bump version to <version>"
#   -t   (with -c) tag the commit "subtrees/s0036/<version>"
#   -b   after the first bump [and commit [and tag]],
#        bump AGAIN from the given even patch to $major.$minor.${patch+1}-SNAPSHOT.
#        If -c was specified, commit this bump, too.
#        The second commit is never tagged.

use strict;
use warnings;
use Getopt::Long qw(:config bundling);
use File::Basename qw(dirname);
use File::Spec;

my ($opt_b, $opt_c, $opt_t);
GetOptions('b' => \$opt_b, 'c' => \$opt_c, 't' => \$opt_t)
	or die "usage: $0 [-b] [-c] [-t] X.Y.Z[-suffix]\n";
die "$0: -t only makes sense with -c\n" if $opt_t && !$opt_c;

my $root = dirname(dirname(File::Spec->rel2abs($0)));
my $pom = File::Spec->catfile($root, 'pom.xml');
my $ver = File::Spec->catfile($root, 'src/main/java/net/nuke24/togetl/Version.java');

my $arg = shift or die "usage: $0 [-b] [-c] [-t] X.Y.Z[-suffix]\n";
my ($base, $major, $minor) = ($arg, $arg =~ /^(\d+)\.(\d+)/);
$arg =~ /^\d+\.\d+\.\d+([-.].*)?$/
	or die "$0: '$arg' doesn't look like X.Y.Z[-suffix]\n";
die "$0: no $pom\n" unless -f $pom;
die "$0: no $ver\n" unless -f $ver;

sub read_file {
	my ($path) = @_;
	open my $fh, '<', $path or die "$0: can't read $path: $!\n";
	local $/;
	return <$fh>;
}

sub rewrite {
	my ($path, $content) = @_;
	my $tmp = "$path.tmp.$$";
	open my $fh, '>', $tmp or die "$0: can't write $tmp: $!\n";
	print $fh $content or die "$0: write $tmp: $!\n";
	close $fh or die "$0: close $tmp: $!\n";
	rename $tmp, $path or die "$0: rename to $path: $!\n";
}

sub apply_version {
	my ($target) = @_;
	my $java = read_file($ver);
	(my ($n1) = $java =~ s/(\bVERSION\s*=\s*")[^"]*(")/$1$target$2/)
		or die "$0: VERSION line not replaced\n";
	(my ($n2) = $java =~ s/(\bVOCAB_VERSION\s*=\s*")[^"]*(")/$1$major.$minor$2/)
		or die "$0: VOCAB_VERSION line not replaced\n";
	rewrite($ver, $java);

	my $xml = read_file($pom);
	my ($n3) = ($xml =~ s{<version>[^<]*</version>}{<version>$target</version>})
		or die "$0: no <version> found in $pom\n";
	rewrite($pom, $xml);
}

my $java_for_summary = read_file($ver);
my ($current) = $java_for_summary =~ /\bVERSION\s*=\s*"([^"]*)"/
	or die "$0: no VERSION constant in $ver\n";
my ($vocab) = $java_for_summary =~ /\bVOCAB_VERSION\s*=\s*"([^"]*)"/
	or die "$0: no VOCAB_VERSION constant in $ver\n";
my $full = $arg;
my $resumed;
if ($opt_b) {
	my ($maj, $min, $pat) = $full =~ /^(\d+)\.(\d+)\.(\d+)(?:[-.].*)?$/
		or die "$0: -b needs a plain X.Y.Z[-suffix], got $full\n";
	die "$0: -b expects an EVEN patch number, got $pat\n" if $pat % 2;
	$resumed = "$maj.$min." . ($pat + 1) . "-SNAPSHOT";
}
apply_version($full);

# print "VERSION:        $current -> $full\n";
# print "VOCAB_VERSION:  $vocab -> $major.$minor\n";
# print "pom.xml:        <version>$full</version>\n";

sub git_commit {
	my ($version) = @_;
	system('git', '-C', $root, 'commit', '-m', "Bump version to $version", '--',
		'pom.xml', 'src/main/java/net/nuke24/togetl/Version.java') == 0
		or die "$0: git commit failed\n";
}

git_commit($full) if $opt_c;
if ($opt_c && $opt_t) {
	system('git', '-C', $root, 'tag', "subtrees/s0036/$full") == 0
		or die "$0: git tag failed\n";
}

if ($opt_b) {
	apply_version($resumed);
	git_commit($resumed) if $opt_c;
}
