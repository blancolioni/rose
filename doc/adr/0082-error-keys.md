# 82. Error keys

- **Status:** Proposed
- **Date:** 2026-12-28
- **Related:** #2400 (this decision), #2184 (reasons), #1867 (the https boot test that met the limit), idle#60 (operations fail by raising), #736 and #827 (endpoint ids, append-only), #1266 (`Rose.Endpoint_Names`), [ADR 0034](0034-interface-packages.md) (interface groups), [ADR 0054](0054-observing-the-system.md) (observing the system), [ADR 0071](0071-tls-1-3.md) (TLS 1.3)

## Context

A failed call carries its reason as text (#2184). A generated server handler catches the exception that an operation raises, replies with `Exception_Raised`, and sends `Exception_Message` in the reply's data words, which hold 32 bytes on i686 and 64 on x86_64. The client raises `Invocation_Error` with "Operation: reason".

This has three problems:

- **Reasons are cut short.** http_reader's TLS and certificate reasons, such as "the certificate is for www.example.org, not example.org", are longer than 32 bytes, so on i686 a client sees "the certificate is for www.examp". The https boot test (#1867) checks 32-byte prefixes because of this.
- **Reasons are English.** The server chooses the words, so a program can't show a failure in its user's language, and can't tell one failure from another except by matching text.
- **A failure has no identity across the call.** A server raises `TLS_Error`, and the client sees `Invocation_Error`, whatever went wrong. Only `Interrupted` crosses as itself, because the kernel gives it its own error code.

The failure that started this, a certificate that has expired, reaches the client of http_reader through `Streams.Readable.Read`. `Streams.Readable` can't list TLS failures, because it is implemented by files, pipes and archives as well. So which failures an operation can report isn't a property of the interface being called. It is a property of the server that implements it.

## Decision

### 1. Errors are declared in IDL, by name

- **An `errors` unit declares a set of errors,** in its own file in `interfaces/`, in a group (ADR 0034), as a role is:

  ```
  errors Network.TLS is
     error Certificate_Expired;
     --  The server's certificate was used after its end date.
     error Certificate_Name_Mismatch;
     --  The server's certificate is for another host name.
     ...
  end Network.TLS;
  ```

- **An error has a name and nothing else.** IDL holds no text for it: the words belong to whoever shows the failure (section 6).
- **An error's key is its qualified name in lower case**, without `rose.interfaces.`, such as `network.tls.certificate_expired`. The key is how a failure is matched, logged and tested, in every language.
- **An `errors` unit belongs to no interface.** Any server can raise its errors from any operation, which is how http_reader reports TLS failures through `Streams.Readable`.

### 2. An error's id hashes its key

- **idle gives each error a 32-bit id**, a hash of its key, as an endpoint id hashes an operation's qualified name.
- **The ids are listed in `interfaces/endpoint-ids.txt`** with the endpoints, each on a line such as `16#0000_0000_9C41_7E02#  error network.tls.certificate_expired`. Lines are only added, never changed or removed (#827), so a released id keeps its meaning.
- **idle refuses two keys with the same id.** Renaming an error to avoid a clash changes its key, so the clash is found when the error is added, before anything is released.
- **`Rose.Error_Keys`**, generated from the list as `Rose.Endpoint_Names` is (#1266), maps each id to its key. It is part of the user library, so every program can name every error declared in `interfaces/`.

### 3. Each error is an exception on both sides

- **idle generates a package for each `errors` unit**, `Rose.Interfaces.Network.TLS` for this one, with one exception for each error, and the same package for both sides of a call.
- **A server raises the error's exception, with a detail**, such as `raise Network.TLS.Certificate_Name_Mismatch with Host`. The detail is data: a host name, a cipher suite or a size, never a sentence, because the words around it are chosen when the failure is shown.
- **The package registers its exceptions** when it is elaborated, in a table in the user library from each exception's identity to its id and back. So the generated handler, which catches every exception, finds the id of a declared one, and the client finds the exception for an id.

### 4. The reason is an id and a detail

- **The first data word of a reason holds the error's id.** The rest hold the detail: 28 bytes on i686 and 60 on x86_64. A longer detail is cut short, as reasons are now, but the error itself always arrives whole.
- **An exception that isn't declared sends id 0**, with its message in the remaining words, as now. Every operation keeps working, and its server can move to declared errors when it is next changed.
- **This is only for `Exception_Raised`.** The kernel's own errors use the data words for other things, and keep them.

### 5. The client raises the same exception

- **When the client's program has the error's package, the client raises that exception**, with the message "key: detail". This happens if the program withs the package, so the package has registered its exceptions. So a program that withs `Network.TLS` can handle `Network.TLS.Certificate_Expired` from `Read`, as it handles `Interrupted` now.
- **Otherwise the client raises `Invocation_Error`**, with the message "Operation: key: detail". It finds the key in `Rose.Error_Keys`. An id that isn't there, from a program's own `errors` unit, is shown as `error 16#9C41_7E02#`.
- **With id 0, the message is "Operation: text"**, as now.

### 6. Showing a failure

- **A key is shown as it is** until there are message catalogues. `network.tls.certificate_expired: example.org` says what happened and is the same in every language.
- **Message catalogues are a separate decision.** That decision covers how a program, or petal, turns a key and its detail into words in its user's language, where catalogues are kept, and where the user's language comes from. Keys are what catalogues are indexed by, so nothing in this decision has to change for them.

### 7. Scope

- **The user target only.** Servers built for the kernel target, which have no exception messages, keep sending id 0.
- **http_reader is the first server to use it.** `Network.TLS` and `Network.X509` declare its TLS and certificate failures, and the https boot test checks keys, not 32-byte prefixes.
- **The ~38 other servers that raise with text** move to declared errors as they are changed. Nothing makes them.

## Consequences

- A failure keeps its identity across a call, and a program can handle a specific one by catching its exception, without matching text.
- Tests check keys, which are short and are the same on both architectures and in every language.
- Failures can be localised later without changing a server or a wire format.
- `endpoint-ids.txt` grows by one line for each error, and the user library by one table entry for each.
- Detail is still limited to 28 bytes on i686, but the detail is now only the variable part, not the whole sentence.
- A program that doesn't with an error's package can't catch that error by name. It sees `Invocation_Error`, whose message still names the error.
- Retiring an error leaves its id listed, as retiring an operation leaves its endpoint id.

## Alternatives considered

- **Errors declared on each interface**, with codes 1 to N. Rejected because the interface called isn't the one that knows the failure: `Streams.Readable` can't list TLS errors.
- **One enumeration for every error in the system.** It would need one place that every server's errors are added to, and a released code could never be reused or moved. Hashed keys need neither.
- **Text for each error in IDL**, with the client holding the English text. It would fix the length problem but would leave English in the interface. It was the first sketch on #2400.
- **Sending the key itself as text.** Keys such as `network.tls.certificate_name_mismatch` take most of i686's 32 bytes and would leave no room for the detail.
