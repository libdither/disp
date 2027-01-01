import Base

def greeting() -> String:
  "Hello " ++ "world!"

def main() -> IO(Unit):
  IO.print(greeting())

def exact_greeting() -> {greeting() == "Hello world!" : String}:
  {==}
