The `spectest.xml` file is taken from the
[jing-trang project](https://github.com/relaxng/jing-trang/tree/master/mod/rng-validate/test), and
`spectest.rs` is a test-driver which executes the test cases defined in the XML.

The files in `diagnostics` are cases for `diagnostics.rs`, which checks what `rng validate` prints
for each against a snapshot in `snapshots`.  After adding a case or changing a message, run
`INSTA_UPDATE=always cargo test --test diagnostics` and check the difference in git, or use
`cargo insta review`.
