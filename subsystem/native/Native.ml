open Rnt

module Error = struct end

class space ~session ~id ~close =
  let identity = Protocols.Handle.hash session and borrow = Protocols.Handle.borrow session in
  object (self)
    inherit Kernel.Namespace.namespace as namespace
    val next = Atomic.make 0
    val gone = Atomic.make false
    method id :int = id
    method session = if Atomic.get gone then None else borrow ()
  end
