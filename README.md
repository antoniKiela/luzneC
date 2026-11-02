# luźneC

Interpreter imperatywnego języka **luźneC** napisany w Haskellu. luźneC to język w stylu C, w którym angielskie słowa kluczowe zastąpiono polskimi, „luźnymi” odpowiednikami. Wszystkie symbole i operatory zostają jak w C. Programy mają rozszerzenie `.lc`.

```c
funkcja(liczba -> liczba) dodajN(liczba n) {
    oddaj [&](liczba x) -> liczba { oddaj x + n; };
}
liczba[] t = nowa liczba[3];
lecimy (i = 0 do 2) { t[i] = dodajN(10)(i); }
jak (t[2] == 12) { wypisz(t[0], t[2], no); } a jak nie to { wypisz(nie no); }
```

## Budowanie i uruchamianie

Wymagania: GHC, BNFC 2.9, Alex, Happy. Z bibliotek tylko `base`, `mtl` i `containers`.

```sh
make                      # buduje ./interpreter (BNFC → Alex/Happy → GHC)
make test                 # uruchamia testy z good/ i bad/
./interpreter prog.lc     # program z pliku
./interpreter < prog.lc   # program ze standardowego wejścia
```

Kod wyjścia to 0 przy poprawnym wykonaniu. Przy błędzie składni, typów lub wykonania interpreter kończy się kodem 1 i wypisuje komunikat z pozycją na stderr, np. `Błąd wykonania (linia 9, kolumna 15): dzielenie przez zero`.

Struktura repozytorium:
- `LuzneC.cf`: gramatyka; z niej BNFC generuje lekser, parser i AST do `src/LuzneC/`;
- `src/Main.hs`: odczyt, parsowanie, kontrola typów i wykonanie;
- `src/TypeChecker.hs`: statyczna kontrola typów przed wykonaniem;
- `src/Interpreter.hs`: interpreter;
- `src/Errors.hs`: błędy i ich formatowanie;
- `good/code/*.lc` z oczekiwanym wyjściem w `good/out/*.out`, `bad/*.lc` (programy z błędem), `tests/run.sh`: testy.

## Słownik

| C | luźneC |
|---|---|
| `true` / `false` | `no` / `nie no` |
| `if (c) {..}` / `else if (c) {..}` / `else {..}` | `jak (c) {..}` / `a jak (c) {..}` / `a jak nie to {..}` |
| `while (c) {..}` | `póki mamy (c) {..}` |
| `for i := a to b` / `downto` (Pascal) | `lecimy (i = a do b) {..}` / `lecimy (i = a wstecz do b) {..}` |
| `return e;` / `return;` | `oddaj e;` / `oddaj;` |
| `print(..)` | `wypisz(..);` |
| `int` / `bool` / `void` | `liczba` / `logika` / `nic` |
| `new int[n]` | `nowa liczba[n]` |
| typ funkcyjny | `funkcja(liczba, liczba& -> logika)`, `funkcja(-> liczba)` |
| długość tablicy | `rozmiar(t)` |
| lambda C++ | `[&](liczba x) -> liczba { oddaj x * 2; }` |

Symbole są takie jak w C: `&& || ! + - * / % == != < <= > >= = ; , { } ( ) [ ] & ->`. Komentarze: `//` i `/* */`.

## Opis języka

- **Program** to ciąg instrukcji wykonywanych od góry. Nie ma funkcji `main`.
- **Typy:**
  - `liczba` (liczby całkowite bez ograniczeń) i `logika`;
  - tablice `T[]`;
  - funkcje `funkcja(..)`;
  - `nic`, dozwolone tylko jako typ wyniku funkcji.
- **Wartości domyślne:** `0`, `nie no`, pusta tablica. Zmienna funkcyjna musi być zainicjalizowana.
- **Zasięgi:** każdy blok `{}` otwiera zasięg. Przesłanianie w bloku zagnieżdżonym jest dozwolone, a ponowna deklaracja w tym samym bloku to błąd. Wiązanie jest statyczne.
- **Funkcje:**
  - definicja funkcji jest instrukcją, więc funkcje można dowolnie zagnieżdżać;
  - nazwa jest widoczna od definicji do końca bloku, łącznie z własnym ciałem, co daje rekurencję;
  - parametry przekazuje się przez wartość (`liczba x`, tablice są kopiowane) albo przez zmienną (`liczba& x`, argument musi być zmienną).
- **Funkcje jako wartości:** można je przypisywać, przekazywać i zwracać. Lambdy `[&](..) -> T {..}` i funkcje zagnieżdżone tworzą domknięcia, które przechwytują zmienne otoczenia przez referencję. Przechwycone zmienne żyją dłużej niż wywołanie, które je utworzyło.
- **Tablice** mają semantykę wartości: przypisanie i przekazanie kopiują. Tworzy się je przez `nowa T[n]` z wartościami domyślnymi; dla funkcji są to puste funkcje, których wywołanie jest błędem wykonania. Indeksuje się je przez `t[i][j]`, a długość daje `rozmiar(t)`.
- **`lecimy`:** granice liczone są raz. Zmienna sterująca jest typu `liczba`, tylko do odczytu, nowa w każdym obrocie.
- **Wyrażenia:** priorytety jak w C. `&&` i `||` są leniwe. `/` i `%` działają jak w C. `==` i `!=` działają tylko na `liczba` i `logika`.
- **Błędy typów:** wykrywane przed wykonaniem; program się wtedy nie wykonuje.
- **Błędy wykonania:**
  - dzielenie lub modulo przez 0;
  - indeks poza tablicą;
  - ujemny rozmiar tablicy;
  - koniec funkcji nie-`nic` bez `oddaj`;
  - wywołanie pustej funkcji.

## Semantyka

Interpreter realizuje **semantykę dużych kroków (naturalną)** w modelu **środowisko + pamięć**:

```
ρ : Ident → Loc      σ : Loc → Value      v ::= n | b | [v1..vk] | ⟨ρ, args, body⟩ | ()

⟨e, ρ, σ⟩ ⇓ ⟨v, σ'⟩      ⟨s, ρ, σ⟩ ⇓ ⟨ρ', σ'⟩      ⟨s, ρ, σ⟩ ⇓ ⟨oddaj v, σ'⟩
```

- Blok porzuca końcowe ρ i zachowuje σ.
- Funkcja, nazwana lub lambda, to domknięcie ⟨ρ, args, body⟩. Funkcja nazwana widzi w ρ samą siebie (rekurencja).
- Wywołanie wykonuje ciało w ρ z definicji, rozszerzonym o parametry: przez wartość nowa lokacja z kopią, przez zmienną lokacja argumentu.

W Haskellu: `type Eval a = ReaderT Env (ExceptT Flow (StateT Store IO)) a`, czyli ρ w `ReaderT`, σ w `StateT`, a `oddaj` i błędy w `ExceptT`. Główne funkcje to `evalExpr :: Expr -> Eval Value` i `execStmt :: Stmt -> Eval Env`.

## Inspiracje i różnice

**Interpreter** opiera się na artykule M. Grabmüllera *Monad Transformers Step by Step*. Z artykułu pochodzą: stos `ReaderT` (środowisko) / `ExceptT` (błędy) / `StateT` (stan) nad `IO`, domknięcie przechowujące środowisko definicji oraz wywołanie funkcji przez `local` w środowisku domknięcia, czyli wiązanie statyczne.

Różnice względem artykułu:
- środowisko wskazuje lokacje w osobnej pamięci (`StateT Store`), a nie wartości. Dzięki temu działają przypisanie, `&` i zmienne współdzielone przez domknięcia;
- `ExceptT` obsługuje też `oddaj` i leży pod `StateT`, żeby złapanie `Return` nie cofało zmian w pamięci;
- są instrukcje, które zwracają nowe środowisko (deklaracje);
- typy sprawdzane są statycznie; nie ma `WriterT`.

**TypeChecker** ma tę samą budowę co interpreter: `inferExpr` / `checkStmt` odpowiadają `evalExpr` / `execStmt`, a zamiast wartości obliczają typy. Obie fazy stosują więc te same reguły zasięgów. TypeChecker nie potrzebuje pamięci, bo typ zmiennej się nie zmienia. Każdą konstrukcję sprawdza raz (ciało pętli raz, obie gałęzie `jak`, ciało funkcji przy definicji), więc zawsze się kończy.

## Wymagania → cechy → testy

| Próg | Wymaganie | Cecha luźnegoC | Testy |
|---|---|---|---|
| 5 | zmienne, przypisanie, `if`, `while`, arytmetyka, porównania | `liczba x = 1;`, `jak`, `póki mamy` | `good/code/nwd`, `priorytety`, `leniwe`, `komentarze`; `bad/warunek_poki`, `arytmetyka_logika` |
| 7 | funkcje z parametrami przez wartość, rekurencja | `liczba f(liczba n) {..}` | `good/code/silnia`, `fibonacci`, `parametry`, `procedura` |
| 9 | `int` i `bool` z kontrolą typów, `if` z/bez `else`, `print` | `liczba`, `logika`, `a jak nie to`, `wypisz` | `good/code/jak`; `bad/warunek_liczba`, `zly_typ_inicjalizacji`, `zly_typ_przypisania` |
| 9 | (a) przekazywanie przez zmienną | `liczba& x` | `good/code/zamien`; `bad/wyrazenie_jako_ref` |
| 9 | (b) pętla `for` w stylu Pascala | `lecimy` | `good/code/lecimy`; `bad/przypisanie_do_lecimy` |
| 12 | przesłanianie i wiązanie statyczne | bloki i funkcje jako zasięgi | `good/code/zasiegi`, `wiazanie_statyczne` |
| 12 | statyczne typowanie | faza `TypeChecker` | wszystkie programy z błędem typów w `bad/`, np. `bad/nieznana_zmienna`, `redeklaracja`, `porownanie_tablic` |
| 12 | błędy wykonania | sekcja „Opis języka” | `bad/dzielenie_zero`, `brak_oddaj`, `indeks_poza_tablica`, `ujemny_rozmiar`, `pusta_funkcja` |
| 12 | funkcje zwracające wartość | `oddaj e;` | `good/code/silnia`, `fibonacci` |
| 12 | (b) tablice | `liczba[]`, `nowa`, `rozmiar` | `good/code/sortowanie`, `macierz`, `kopiowanie`, `tablica_funkcji` |
| 12 | (e) funkcje jako parametry | `funkcja(liczba -> liczba) f` | `good/code/funkcje_parametry`; `bad/zly_typ_funkcji` |
| 15 | zagnieżdżone funkcje ze statycznym wiązaniem | definicja funkcji jest instrukcją | `good/code/zagniezdzone` |
| 15 | (f) domknięcia, zwracanie funkcji | `funkcja(-> liczba) zrobLicznik()` | `good/code/liczniki`, `lambdy` |
| 15 | (g) funkcje anonimowe | `[&](..) -> T {..}` | `good/code/lambdy`, `kombinacje` |
| — | kombinacje cech | tablice tablic, tablice funkcji, funkcje zwracające tablice, `&` dla tablic i funkcji | `good/code/macierz`, `tablica_funkcji`, `kombinacje` |

## Źródła

- Budowa interpretera na stosie transformatorów monad (środowisko w `ReaderT`, błędy w `ExceptT`, stan w `StateT`, domknięcia, wywołanie przez `local`): M. Grabmüller, *Monad Transformers Step by Step*, 2006. Różnice opisuje sekcja „Inspiracje i różnice”.
- Transformatory monad `ReaderT` / `StateT` / `ExceptT`: dokumentacja biblioteki `mtl`, https://hackage.haskell.org/package/mtl.
- `Data.Sequence`: dokumentacja biblioteki `containers`, https://hackage.haskell.org/package/containers.
