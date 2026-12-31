@external(erlang, "io", "put_chars")
fn put_chars(s: String) -> Nil

pub fn main(_args: List(String)) -> Nil {
  put_chars("Hello world!\n")
}
