open! Core

let test s =
  let shortened = Magic_trace_lib.Shorten_symbol.shorten s in
  print_endline shortened
;;

let%expect_test "simple name without templates or params" =
  test "simple_name";
  [%expect {| simple_name |}]
;;

let%expect_test "single template parameter" =
  test "std::vector<int>::push_back";
  [%expect {| std::vector<...>::push_back |}]
;;

let%expect_test "nested template parameters" =
  test "std::vector<std::pair<std::string, int>>::push_back";
  [%expect {| std::vector<...>::push_back |}]
;;

let%expect_test "deeply nested templates" =
  test "std::map<std::string, std::vector<std::pair<int, int>>>::find";
  [%expect {| std::map<...>::find |}]
;;

let%expect_test "function parameters stripped" =
  test "my_function(int, char)";
  [%expect {| my_function |}]
;;

let%expect_test "template and function parameters" =
  test "std::vector<std::pair<std::string, int>>::push_back(std::pair<std::string, int>&&)";
  [%expect {| std::vector<...>::push_back |}]
;;

let%expect_test "multiple template groups" =
  test "boost::spirit::qi::detail::parser_binder<boost::spirit::qi::kleene<boost::spirit::qi::char_class<boost::spirit::char_encoding::standard, boost::spirit::tag::char_code<boost::spirit::tag::space, boost::spirit::char_encoding::standard>>>>::call(boost::fusion::vector<>&, int&, bool&)";
  [%expect {| boost::spirit::qi::detail::parser_binder<...>::call |}]
;;

let%expect_test "operator<" =
  test "MyClass::operator<(MyClass const&)";
  [%expect {| MyClass::operator< |}]
;;

let%expect_test "operator<<" =
  test "operator<<(std::ostream&, MyClass const&)";
  [%expect {| operator<< |}]
;;

let%expect_test "operator()" =
  test "MyClass::operator()(int, int)";
  [%expect {| MyClass::operator() |}]
;;

let%expect_test "operator[] with templates" =
  test "std::map<std::string, int>::operator[](std::string const&)";
  [%expect {| std::map<...>::operator[] |}]
;;

let%expect_test "operator->" =
  test "std::unique_ptr<MyClass>::operator->()";
  [%expect {| std::unique_ptr<...>::operator-> |}]
;;

let%expect_test "conversion operator" =
  test "MyClass::operator bool()";
  [%expect {| MyClass::operator bool |}]
;;

let%expect_test "operator== with templates" =
  test "std::equal_to<std::string>::operator()(std::string const&, std::string const&)";
  [%expect {| std::equal_to<...>::operator() |}]
;;

let%expect_test "empty string" =
  test "";
  [%expect {| |}]
;;

let%expect_test "name with only function params" =
  test "main(int, char**)";
  [%expect {| main |}]
;;

let%expect_test "template without trailing method" =
  test "std::vector<int>";
  [%expect {| std::vector<...> |}]
;;

let%expect_test "already short name" =
  test "[unknown]";
  [%expect {| [unknown] |}]
;;

let%expect_test "lambda expression" =
  test "foo()::{lambda(int)#1}::operator()(int)";
  [%expect {| foo()::{lambda(int)#1}::operator() |}]
;;

let%expect_test "unknown symbol with dso in brackets" =
  test "[unknown @ -0x50ffef00 ([unknown])]";
  [%expect {| [unknown @ -0x50ffef00 ([unknown])] |}]
;;

let%expect_test "unknown symbol with named dso in brackets" =
  test "[unknown @ 0x7f5c0bf90df0 (/usr/lib64/libm-2.28.so)]";
  [%expect {| [unknown @ 0x7f5c0bf90df0 (/usr/lib64/libm-2.28.so)] |}]
;;
