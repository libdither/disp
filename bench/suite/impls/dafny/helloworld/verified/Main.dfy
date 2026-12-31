function Greeting(): string
  ensures |Greeting()| == 13
  ensures Greeting() == "Hello world!\n"
  ensures Greeting()[12] == '\n'
{
  "Hello world!\n"
}

lemma GreetingContract()
  ensures |Greeting()| == 13
  ensures Greeting()[0] == 'H'
  ensures Greeting()[12] == '\n'
{}

method Main(args: seq<string>) {
  GreetingContract();
  var msg := Greeting();
  assert |msg| == 13;
  print msg;
}
