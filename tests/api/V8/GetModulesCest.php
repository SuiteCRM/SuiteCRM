<?php
namespace Test\Api\V8;

use ApiTester;
use Codeception\Example;

#[\AllowDynamicProperties]
class GetModulesCest
{
    /**
     * @param ApiTester $I
     *
     * @throws \Codeception\Exception\ModuleException
     */
    public function _before(ApiTester $I)
    {
        $I->login();
    }

    /**
     * @param ApiTester $I
     * @param Example $example
     *
     * @dataProvider shouldNotWorkDataProvider
     * @throws \Exception
     */
    public function shouldNotWork(ApiTester $I, Example $example)
    {
        /** @var \ArrayIterator $iterator */
        $iterator = $example->getIterator();

        $expectedResult = [
            'errors' => [
                'status' => 400,
                'title' => null,
                'detail' => $iterator->offsetGet('detail')
            ]
        ];

        $I->sendGET($I->getInstanceURL() . $iterator->offsetGet('endPoint'));
        $I->seeResponseCodeIs(400);
        $I->seeResponseIsJson();
        $I->seeResponseEquals(json_encode($expectedResult, JSON_PRETTY_PRINT));
    }

    /**
     * Employees are stored in the users table, and email1 is stored in email_addresses.
     *
     * @dataProvider shouldFilterByEmailDataProvider
     */
    public function shouldFilterByEmail(ApiTester $I, Example $example)
    {
        $module = $example->getIterator()->offsetGet('module');
        $I->sendGET($I->getInstanceURL()
            . '/Api/V8/module/' . $module
            . '?filter[email1][eq]=nobody@example.invalid');
        $I->seeResponseCodeIs(200);
        $I->seeResponseIsJson();

        $response = json_decode((string)$I->grabResponse(), true, 512, JSON_THROW_ON_ERROR);
        $I->assertArrayHasKey('data', $response);
        $I->assertSame([], $response['data']);
    }

    protected function shouldFilterByEmailDataProvider()
    {
        return [
            ['module' => 'Users'],
            ['module' => 'Employees'],
        ];
    }

    public function shouldExcludePortalOnlyEmployeesFromEmailFilter(ApiTester $I)
    {
        $db = \DBManagerFactory::getInstance();
        $visibleId = create_guid();
        $portalId = create_guid();
        $emailId = create_guid();
        $email = 'employee-filter-' . $visibleId . '@example.invalid';
        $now = $db->quoted(date('Y-m-d H:i:s'));

        try {
            foreach ([$visibleId => 0, $portalId => 1] as $id => $portalOnly) {
                $db->query(sprintf(
                    'INSERT INTO users (id, user_name, first_name, last_name, status, system_generated_password, '
                    . 'sugar_login, date_entered, date_modified, deleted, portal_only, show_on_employees) '
                    . 'VALUES (%s, %s, %s, %s, %s, 0, 0, %s, %s, 0, %d, 1)',
                    $db->quoted($id),
                    $db->quoted('email-filter-' . $id),
                    $db->quoted('Email'),
                    $db->quoted('Filter'),
                    $db->quoted('Active'),
                    $now,
                    $now,
                    $portalOnly
                ), true);
            }
            $db->query(sprintf(
                'INSERT INTO email_addresses (id, email_address, email_address_caps, deleted) VALUES (%s, %s, %s, 0)',
                $db->quoted($emailId),
                $db->quoted($email),
                $db->quoted(strtoupper($email))
            ), true);
            // SugarEmailAddress maps Employees email links to the Users module.
            foreach ([$visibleId, $portalId] as $id) {
                $db->query(sprintf(
                    'INSERT INTO email_addr_bean_rel (id, email_address_id, bean_id, bean_module, primary_address, deleted) '
                    . 'VALUES (%s, %s, %s, %s, 1, 0)',
                    $db->quoted(create_guid()),
                    $db->quoted($emailId),
                    $db->quoted($id),
                    $db->quoted('Users')
                ), true);
            }

            $I->sendGET($I->getInstanceURL() . '/Api/V8/module/Employees?filter[email1][eq]=' . rawurlencode($email));
            $I->seeResponseCodeIs(200);
            $I->seeResponseIsJson();
            $response = json_decode((string)$I->grabResponse(), true, 512, JSON_THROW_ON_ERROR);
            $I->assertSame([$visibleId], array_column($response['data'], 'id'));
        } finally {
            $db->query('DELETE FROM email_addr_bean_rel WHERE email_address_id = ' . $db->quoted($emailId));
            $db->query('DELETE FROM email_addresses WHERE id = ' . $db->quoted($emailId));
            $db->query('DELETE FROM users WHERE id IN (' . $db->quoted($visibleId) . ', ' . $db->quoted($portalId) . ')');
        }
    }

    /**
     * @return array
     */
    protected function shouldNotWorkDataProvider()
    {
        return [
            [
                'shouldNotWork01' => 'withInvalidPage',
                'endPoint' => '/Api/V8/module/Accounts?page[size]=-1',
                'detail' => 'The option "page" with value array is invalid.'
            ],
            [
                'shouldNotWork02' => 'withInvalidPageKey',
                'endPoint' => '/Api/V8/module/Accounts?page[invalidParameter]=1',
                'detail' => 'The option "invalidParameter" does not exist. Defined options are: "number", "size".'
            ],
            [
                'shouldNotWork03' => 'withInvalidSort',
                'endPoint' => '/Api/V8/module/Accounts?sort=invalidField',
                'detail' => 'Sort field invalidField in Account module is not found'
            ],
            [
                'shouldNotWork04' => 'withInvalidFilter',
                'endPoint' => '/Api/V8/module/Accounts?filter[operator]=and&filter[invalidProperty][eq]=Customer',
                'detail' => 'Filter field invalidProperty in Account module is not found'
            ],
            [
                'shouldNotWork05' => 'withInvalidFilterOperator',
                'endPoint' => '/Api/V8/module/Accounts?filter[operator]=and&filter[account_type][eq111]=Customer',
                'detail' => 'Filter operator eq111 is invalid'
            ],
        ];
    }
}
