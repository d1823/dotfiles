# Good and Bad Tests

## Good Tests

**Integration-style**: Test through real interfaces, not mocks of internal parts.

```php
// GOOD: Tests observable behavior
public function testCustomerCanCheckOutAValidCart(): void
{
    $cart = Cart::with($product);

    $result = $this->checkout->checkOut($cart, $paymentMethod);

    self::assertSame(CheckoutStatus::Confirmed, $result->status);
}
```

Characteristics:

- Tests behavior users/callers care about
- Uses public API only
- Survives internal refactors
- Describes WHAT, not HOW
- One logical assertion per test

## Bad Tests

**Implementation-detail tests**: Coupled to internal structure.

```php
// BAD: Tests implementation details
public function testCheckoutCallsPaymentService(): void
{
    $payments = $this->createMock(PaymentService::class);
    $payments->expects(self::once())->method('process')->with($cart->total());

    (new Checkout($payments))->checkOut($cart, $paymentMethod);
}
```

Red flags:

- Mocking internal collaborators
- Testing private methods
- Asserting on call counts/order
- Test breaks when refactoring without behavior change
- Test name describes HOW not WHAT
- Verifying through external means instead of interface

```php
// BAD: Bypasses interface to verify
public function testRegisterSavesToDatabase(): void
{
    $this->users->register(new Registration('Alice'));

    self::assertNotFalse($this->db->fetchOne('SELECT 1 FROM users WHERE name = ?', ['Alice']));
}

// GOOD: Verifies through interface
public function testRegisteredUserIsRetrievable(): void
{
    $user = $this->users->register(new Registration('Alice'));

    self::assertSame('Alice', $this->users->get($user->id)->name);
}
```

**Tautological tests**: Expected value restates the implementation, so the test passes by construction.

```php
// BAD: Expected value is recomputed the way the code computes it
public function testTotalSumsLineItems(): void
{
    $items = [new Item(price: 10), new Item(price: 5)];
    $expected = array_sum(array_map(fn (Item $i) => $i->price, $items));

    self::assertSame($expected, total($items));
}

// GOOD: Expected value is an independent, known literal
public function testTotalSumsLineItems(): void
{
    self::assertSame(15, total([new Item(price: 10), new Item(price: 5)]));
}
```
