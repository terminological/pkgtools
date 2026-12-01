# Standalone source fixture

standalone-test-2.R uses the private .standalone_test() helper from
standalone-test.R and requires rlang. Both private function names should
remain private after importing. A successful .standalone_test_2() call
returns TRUE and emits a message.

Use a temporary copy when initializing a Git repository or editing metadata.
The YAML repo uses terminological/pkgtools-test, so the project will need to be
in a pkgtools-test directory as a sibling to the projects they are being 
imported to for it to pick up the local files.
