# vehicle-maintaining

Aplikacija za odrzavanje vozila, servise, troskove, kilometrazu...
Moze da radi i preko terminala (lein run cli), i preko http api-ja (lein run api) kao i oba u isto vreme (lein run)

## meni 
Pregled, servisi, troskovi, dodaj trosak, odrzavanje, dodaj servis, izlaz

## api

GET: 
/summary
/expenses
/services
/maintenance
/maintenance/due

POST:
/expenses
/services

## License

Copyright © 2025 FIXME

This program and the accompanying materials are made available under the
terms of the Eclipse Public License 2.0 which is available at
https://www.eclipse.org/legal/epl-2.0.

This Source Code may also be made available under the following Secondary
Licenses when the conditions for such availability set forth in the Eclipse
Public License, v. 2.0 are satisfied: GNU General Public License as published by
the Free Software Foundation, either version 2 of the License, or (at your
option) any later version, with the GNU Classpath Exception which is available
at https://www.gnu.org/software/classpath/license.html.
