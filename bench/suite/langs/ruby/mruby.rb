# mruby has byte strings and no JIT or encoding selection.
ENV = {}

class IO
  def binmode
    self
  end
end

module Encoding
  BINARY = nil
end

class String
  def self.new(s = "", capacity: nil, encoding: nil)
    s.dup
  end
end

# Generated stress modules live alongside the entry point.
def require_relative(name)
  @loaded ||= {}
  return false if @loaded[name]

  eval(File.read(File.join(File.dirname($0), "#{name}.rb")))
  @loaded[name] = true
end
