module Make (_ : Abstract.Transport.ADDRESS) :
  Abstract.Transport.TRANSPORT with type configuration = Unix.sockaddr
