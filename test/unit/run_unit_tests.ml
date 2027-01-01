let character_class_tests =
  let check_letter ~description ~codepoint ~expected () =
    Alcotest.(check bool)
      description expected
      (Diff_engine.Character_class.is_letter_or_digit codepoint)
  in
  [
    ("ascii letters are letters", `Quick, check_letter ~description:"a" ~codepoint:0x61 ~expected:true);
    ("digits are letters", `Quick, check_letter ~description:"zero" ~codepoint:0x30 ~expected:true);
    ( "an accented letter is a letter",
      `Quick,
      check_letter ~description:"e acute" ~codepoint:0xE9 ~expected:true );
    ( "a space is not a letter",
      `Quick,
      check_letter ~description:"space" ~codepoint:0x20 ~expected:false );
    ( "a combining mark is not a letter in this table",
      `Quick,
      check_letter ~description:"combining acute" ~codepoint:0x0301 ~expected:false );
    ("a cjk ideograph is a letter", `Quick, check_letter ~description:"cjk" ~codepoint:0x4E00 ~expected:true);
  ]

let () =
  Alcotest.run "wikeddiff"
    [
      ("character classes", character_class_tests);
      ("token store", Token_store_test.tests);
      ("lexers against the javascript oracle", Lexer_oracle.tests);
      ("the diff engine against the javascript oracle", Diff_oracle.tests);
    ]
