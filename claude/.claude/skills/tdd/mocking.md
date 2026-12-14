# When to Mock

Mock at **system boundaries** only:

- External APIs (payment, email, etc.)
- Databases (sometimes - prefer test DB)
- Time/randomness
- File system (sometimes)

Don't mock:

- Your own classes/modules
- Internal collaborators
- Anything you control

## Designing for Mockability

At system boundaries, design interfaces that are easy to mock:

**1. Use dependency injection**

Pass external dependencies in rather than creating them internally:

```php
// Easy to mock
function processPayment(Order $order, PaymentClient $client): Charge
{
    return $client->charge($order->total);
}

// Hard to mock
function processPayment(Order $order): Charge
{
    $client = new StripeClient(getenv('STRIPE_KEY'));

    return $client->charge($order->total);
}
```

**2. Prefer SDK-style interfaces over generic fetchers**

Create specific functions for each external operation instead of one generic function with conditional logic:

```php
// GOOD: Each method is independently mockable
interface OrderApi
{
    public function getUser(UserId $id): User;
    public function getOrders(UserId $id): array;
    public function createOrder(NewOrder $order): Order;
}

// BAD: Mocking requires conditional logic inside the mock
interface HttpGateway
{
    public function request(string $method, string $path, array $body = []): array;
}
```

The SDK approach means:
- Each mock returns one specific shape
- No conditional logic in test setup
- Easier to see which endpoints a test exercises
- Type safety per endpoint
