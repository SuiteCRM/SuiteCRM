<?php
/**
 * SuiteCRM is a customer relationship management program developed by SuiteCRM Ltd.
 * Copyright (C) 2026 SuiteCRM Ltd.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU Affero General Public License version 3 as published by the
 * Free Software Foundation with the addition of the following permission added
 * to Section 15 as permitted in Section 7(a): FOR ANY PART OF THE COVERED WORK
 * IN WHICH THE COPYRIGHT IS OWNED BY SUITECRM, SUITECRM DISCLAIMS THE
 * WARRANTY OF NON INFRINGEMENT OF THIRD PARTY RIGHTS.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
 * details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 *
 * In accordance with Section 7(b) of the GNU Affero General Public License
 * version 3, these Appropriate Legal Notices must retain the display of the
 * "Supercharged by SuiteCRM" logo. If the display of the logos is not reasonably
 * feasible for technical reasons, the Appropriate Legal Notices must display
 * the words "Supercharged by SuiteCRM".
 */

use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;

require_once __DIR__ . '/../../../../../modules/InboundEmail/InboundEmail.php';
require_once __DIR__ . '/../../../../../modules/Emails/Email.php';

class InboundEmailImportIdentityTest extends SuitePHPUnitFrameworkTestCase
{
    protected $previousRequest;
    protected $previousGlobals;

    public function setUp(): void
    {
        parent::setUp();
        $this->previousRequest = $_REQUEST;
        $_REQUEST = [];
        foreach (['customBeanList', 'customBeanFiles', 'sugar_config'] as $name) {
            $this->previousGlobals[$name] = [array_key_exists($name, $GLOBALS), $GLOBALS[$name] ?? null];
        }
        InboundEmailImportIdentitySavedEmail::$saved = [];
    }

    public function tearDown(): void
    {
        $_REQUEST = $this->previousRequest;
        foreach ($this->previousGlobals as $name => [$existed, $value]) {
            if ($existed) {
                $GLOBALS[$name] = $value;
            } else {
                unset($GLOBALS[$name]);
            }
        }
        InboundEmailImportIdentitySavedEmail::$saved = [];
        parent::tearDown();
    }

    protected function makeInboundEmail($messageNo = 1)
    {
        $imap = $this->createMock(ImapHandlerInterface::class);
        $imap->method('getConnection')->willReturn('test-connection');
        $imap->method('isValidStream')->willReturn(true);
        $imap->method('getMessageNo')->with(7)->willReturn($messageNo);

        $inbound = $this->getMockBuilder(InboundEmail::class)
            ->setConstructorArgs([$imap])
            ->onlyMethods(['importDupeCheck', 'isAutoImport', 'saveAttachments', 'handleInlineImages', 'customGetMessageText'])
            ->getMock();
        $inbound->protocol = 'imap';
        $inbound->id = '00000000-0000-0000-0000-000000000007';
        $inbound->conn = 'test-connection';
        $inbound->compoundMessageId = md5('synthetic-message');
        $inbound->method('importDupeCheck')->willReturn(true);
        $inbound->method('isAutoImport')->willReturn(false);
        $inbound->method('handleInlineImages')->willReturnArgument(1);
        $inbound->method('customGetMessageText')->willReturnArgument(0);

        return [$inbound, $imap];
    }

    protected function header()
    {
        $address = [(object)['mailbox' => 'sender', 'host' => 'example.test']];
        return (object)[
            'subject' => 'Selected message',
            'fromaddress' => 'sender@example.test',
            'from' => $address,
            'toaddress' => 'recipient@example.test',
            'to' => [(object)['mailbox' => 'recipient', 'host' => 'example.test']],
            'reply_toaddress' => '',
            'reply_to' => [],
        ];
    }

    protected function expectHeader($imap)
    {
        $imap->expects(self::once())->method('fetchHeader')->with(7, FT_UID)->willReturn('synthetic-header');
        $imap->method('rfc822ParseHeaders')->willReturn($this->header());
    }

    public function testStaleSequenceIsNotUsedForHeaderStructureOrBody(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail();
        $this->expectHeader($imap);
        $imap->expects(self::once())->method('fetchStructure')->with(7, FT_UID)->willReturn((object)['type' => 0]);
        $imap->expects(self::exactly(2))->method('fetchBody')->with(7, '', FT_UID)
            ->willReturn("Content-Type: text/plain; charset=UTF-8\r\n\r\nselected body");
        $inbound->expects(self::never())->method('saveAttachments');

        self::assertNotFalse($inbound->returnImportedEmail(999, 7, true));
        self::assertSame('Selected message', $inbound->email->name);
        self::assertSame('selected body', $inbound->email->description);
        self::assertSame(7, $inbound->email->uid);
        self::assertSame(1, $inbound->email->msgNo);
    }

    public function testMissingUidDoesNotStartRetrievalOrAttachmentPersistence(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail(0);
        $imap->expects(self::never())->method('fetchHeader');
        $imap->expects(self::never())->method('fetchStructure');
        $imap->expects(self::never())->method('fetchBody');
        $inbound->expects(self::never())->method('saveAttachments');

        self::assertFalse($inbound->returnImportedEmail(1, 7));
    }

    public function testInvalidUidDoesNotStartRetrieval(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail();
        $imap->expects(self::never())->method('getMessageNo');
        $imap->expects(self::never())->method('fetchHeader');
        $inbound->expects(self::never())->method('saveAttachments');

        self::assertFalse($inbound->returnImportedEmail(1, 'not-a-uid'));
    }

    public function testFailedHeaderDoesNotStartAttachmentPersistence(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail();
        $imap->method('fetchHeader')->willReturn(false);
        $imap->expects(self::never())->method('fetchStructure');
        $inbound->expects(self::never())->method('saveAttachments');

        self::assertFalse($inbound->returnImportedEmail(1, 7));
    }

    public function testFailedStructureDoesNotStartAttachmentPersistence(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail();
        $this->expectHeader($imap);
        $imap->method('fetchStructure')->willReturn(false);
        $imap->expects(self::never())->method('fetchBody');
        $inbound->expects(self::never())->method('saveAttachments');

        self::assertFalse($inbound->returnImportedEmail(1, 7));
    }

    public function testExistingAttachmentProcessorReceivesUidAndFetchFlag(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail();
        $this->expectHeader($imap);
        $parts = [(object)['type' => 0], (object)['type' => 3]];
        $imap->method('fetchStructure')->willReturn((object)['type' => 1, 'parts' => $parts]);
        $imap->expects(self::exactly(2))->method('fetchBody')->with(7, '', FT_UID)
            ->willReturn("Content-Type: text/plain\r\n\r\nbody");
        $inbound->expects(self::once())->method('saveAttachments')->with(
            7, $parts, self::isType('string'), 0, true, FT_UID
        );

        self::assertNotFalse($inbound->returnImportedEmail(999, 7, true));
    }

    public function testEmptyBodyIsAValidMessage(): void
    {
        [$inbound, $imap] = $this->makeInboundEmail();
        $this->expectHeader($imap);
        $imap->method('fetchStructure')->willReturn((object)['type' => 0]);
        $imap->method('fetchBody')->willReturn("Content-Type: text/plain\r\n\r\n");

        self::assertNotFalse($inbound->returnImportedEmail(999, 7, true));
        self::assertEmpty($inbound->email->description);
    }

    protected function makeMailboxInboundEmail()
    {
        $fixture = new InboundEmailImportIdentityMailboxFixture();
        $imap = $this->createMock(ImapHandlerInterface::class);
        foreach (['isValidStream', 'getConnection', 'open', 'close', 'ping', 'reopen',
            'getMessageNo', 'fetchHeader', 'fetchStructure', 'fetchBody'] as $method) {
            $imap->method($method)->willReturnCallback([$fixture, $method]);
        }
        $imap->method('isAvailable')->willReturn(true);
        $imap->method('getErrors')->willReturn([]);
        $imap->method('rfc822ParseHeaders')->willReturnCallback('imap2_rfc822_parse_headers');
        $imap->method('setFlagFull')->willReturn(true);

        // Replace only persistence/side-effect boundaries, not selection or retrieval.
        $GLOBALS['customBeanList']['Emails'] = InboundEmailImportIdentitySavedEmail::class;
        unset($GLOBALS['customBeanFiles']['Email']);
        $GLOBALS['sugar_config']['valid_imap_ports'] = [993];
        $inbound = $this->getMockBuilder(InboundEmail::class)
            ->setConstructorArgs([$imap])
            ->onlyMethods(['importDupeCheck', 'isAutoImport', 'saveAttachments', 'handleInlineImages',
                'customGetMessageText', 'handleMailboxType', 'handleAutoresponse'])
            ->getMock();
        $inbound->protocol = 'imap';
        $inbound->server_url = 'synthetic.example.test';
        $inbound->port = 993;
        $inbound->service = '';
        $inbound->email_user = 'synthetic@example.test';
        $inbound->email_password = '';
        $inbound->id = '00000000-0000-0000-0000-000000000007';
        $inbound->mailbox_type = 'pick';
        $inbound->delete_seen = 0;
        $inbound->method('importDupeCheck')->willReturn(true);
        $inbound->method('isAutoImport')->willReturn(false);
        $inbound->method('handleInlineImages')->willReturnArgument(1);
        $inbound->method('customGetMessageText')->willReturnArgument(0);
        $inbound->expects(self::never())->method('saveAttachments');
        return [$inbound, $fixture];
    }

    protected function selectMailbox($inbound, $mailbox)
    {
        $_REQUEST = [
            'folder' => 'inbound',
            'folder_name' => htmlspecialchars($mailbox, ENT_QUOTES, 'UTF-8'),
            'ssl' => 'true',
        ];
        return $inbound->connectMailserver();
    }

    protected function assertSavedMailboxMessage($inbound, $fixture, $mailbox, $id): void
    {
        global $timedate;

        self::assertNotFalse($id);
        self::assertArrayHasKey($id, InboundEmailImportIdentitySavedEmail::$saved);
        $saved = InboundEmailImportIdentitySavedEmail::$saved[$id];
        $expected = $fixture->messageWithUid($mailbox, 7);
        self::assertSame($mailbox, $fixture->selected);
        self::assertSame($mailbox, $inbound->mailbox);
        self::assertSame($expected['subject'], $saved['subject']);
        self::assertSame($timedate->asUser($timedate->fromString($expected['date'])), $saved['date']);
        self::assertSame($expected['body'], $saved['body']);
        self::assertSame(7, $saved['uid']);
        self::assertSame($inbound->id, $saved['mailbox_id']);
        self::assertSame($mailbox === 'INBOX' ? 1 : 2, $saved['sequence']);
    }

    public function testSavedMessageUsesUidInSelectedMailboxInsteadOfOverlappingSequence(): void
    {
        [$inbound, $fixture] = $this->makeMailboxInboundEmail();
        self::assertSame('true', $this->selectMailbox($inbound, 'INBOX'));
        self::assertSame('true', $this->selectMailbox($inbound, 'INBOX.Sent'));
        // UID 7 exists in both mailboxes. In Sent, stale sequence 1 is a decoy.
        $id = $inbound->returnImportedEmail(1, 7);
        $this->assertSavedMailboxMessage($inbound, $fixture, 'INBOX.Sent', $id);
        self::assertCount(4, $fixture->fetches);
        foreach ($fixture->fetches as $fetch) {
            self::assertSame('INBOX.Sent', $fetch[1]);
            self::assertSame(7, $fetch[2]);
            self::assertSame(FT_UID, $fetch[3]);
        }
    }

    public function testSwitchingMailboxesUpdatesSelectionForTheSameUid(): void
    {
        [$inbound, $fixture] = $this->makeMailboxInboundEmail();
        foreach (['INBOX', 'INBOX.Sent', 'INBOX'] as $mailbox) {
            self::assertSame('true', $this->selectMailbox($inbound, $mailbox));
            $id = $inbound->returnImportedEmail(1, 7);
            $this->assertSavedMailboxMessage($inbound, $fixture, $mailbox, $id);
        }
        self::assertCount(3, InboundEmailImportIdentitySavedEmail::$saved);
        self::assertSame(['INBOX', 'INBOX.Sent', 'INBOX'], $fixture->selections);
        self::assertSame(1, $fixture->opens);
    }

    public function testFailedMailboxSelectionCannotImportFromPreviousMailbox(): void
    {
        [$inbound, $fixture] = $this->makeMailboxInboundEmail();
        self::assertSame('true', $this->selectMailbox($inbound, 'INBOX'));
        $id = $inbound->returnImportedEmail(1, 7);
        $this->assertSavedMailboxMessage($inbound, $fixture, 'INBOX', $id);
        $saved = InboundEmailImportIdentitySavedEmail::$saved;
        $fetches = $fixture->fetches;
        $fixture->failSelection = 'INBOX.Sent';
        $selected = $this->selectMailbox($inbound, 'INBOX.Sent');
        $result = $inbound->returnImportedEmail(1, 7);

        self::assertSame('false', $selected);
        self::assertFalse($result);
        self::assertFalse($inbound->conn);
        self::assertSame('INBOX', $fixture->selected);
        // imap2 can retain a type-valid connection object after close.
        self::assertTrue($fixture->isValidStream($fixture->getConnection()));
        self::assertSame($fetches, $fixture->fetches);
        self::assertSame($saved, InboundEmailImportIdentitySavedEmail::$saved);
    }

    public function testOrdinaryRetryAfterFailedMailboxSelectionRecoversOnSameObject(): void
    {
        [$inbound, $fixture] = $this->makeMailboxInboundEmail();
        self::assertSame('true', $this->selectMailbox($inbound, 'INBOX'));
        $fixture->failSelection = 'INBOX.Sent';
        $selected = $this->selectMailbox($inbound, 'INBOX.Sent');
        $blocked = $inbound->returnImportedEmail(1, 7);
        self::assertSame('false', $selected);
        self::assertFalse($blocked);
        self::assertSame([], InboundEmailImportIdentitySavedEmail::$saved);
        self::assertSame([], $fixture->fetches);

        $fixture->failSelection = null;
        // Same account, ordinary retry: no force flag or manual state reset.
        self::assertSame('true', $this->selectMailbox($inbound, 'INBOX.Sent'));
        $id = $inbound->returnImportedEmail(1, 7);
        $this->assertSavedMailboxMessage($inbound, $fixture, 'INBOX.Sent', $id);
        self::assertSame(2, $fixture->opens);
        self::assertSame(['INBOX', 'INBOX.Sent'], $fixture->selections);
        self::assertCount(1, InboundEmailImportIdentitySavedEmail::$saved);
    }
}

/** Synthetic server boundary: lookup depends on selected mailbox and UID flags. */
class InboundEmailImportIdentityMailboxFixture
{
    public $selected;
    public $failSelection;
    public $selections = [];
    public $fetches = [];
    public $opens = 0;
    protected $connection;
    protected $active = false;
    protected $mailboxes = [
        'INBOX' => [
            1 => ['uid' => 7, 'subject' => 'Inbox UID seven',
                'date' => 'Mon, 23 Nov 2026 09:10:11 +0000', 'body' => 'Inbox body for UID seven'],
            2 => ['uid' => 99, 'subject' => 'Inbox UID ninety-nine',
                'date' => 'Tue, 24 Nov 2026 10:11:12 +0000', 'body' => 'Inbox body for UID ninety-nine'],
        ],
        'INBOX.Sent' => [
            1 => ['uid' => 99, 'subject' => 'Sent sequence-one decoy',
                'date' => 'Wed, 25 Nov 2026 11:12:13 +0000', 'body' => 'Wrong Sent sequence-one body'],
            2 => ['uid' => 7, 'subject' => 'Sent UID seven',
                'date' => 'Thu, 26 Nov 2026 12:13:14 +0000', 'body' => 'Sent body for UID seven'],
        ],
    ];

    public function isValidStream($stream): bool
    {
        return is_object($stream) && !empty($stream->mailboxFixtureStream);
    }

    public function getConnection()
    {
        return $this->connection;
    }

    protected function select($connectString): bool
    {
        $mailbox = substr($connectString, strrpos($connectString, '}') + 1);
        if ($mailbox === $this->failSelection || !isset($this->mailboxes[$mailbox])) {
            return false;
        }
        $this->selected = $mailbox;
        $this->selections[] = $mailbox;
        return true;
    }

    public function open($mailbox, $username, $password, $options = 0, $retries = 0, $params = null)
    {
        $this->opens++;
        if (!$this->select($mailbox)) {
            return false;
        }
        $this->active = true;
        return $this->connection = (object)['mailboxFixtureStream' => true];
    }

    public function close(): bool
    {
        $this->active = false;
        return true;
    }

    public function ping(): bool
    {
        return $this->active;
    }

    public function reopen($mailbox, $options = 0, $retries = 0): bool
    {
        return $this->active && $this->select($mailbox);
    }

    public function messageWithUid($mailbox, $uid): array
    {
        foreach ($this->mailboxes[$mailbox] as $message) {
            if ($message['uid'] === $uid) {
                return $message;
            }
        }
        throw new RuntimeException('Synthetic UID not found');
    }

    public function getMessageNo($uid): int
    {
        foreach ($this->mailboxes[$this->selected] as $sequence => $message) {
            if ($message['uid'] === $uid) {
                return $sequence;
            }
        }
        return 0;
    }

    protected function message($id, $options): array
    {
        return ($options & FT_UID) ? $this->messageWithUid($this->selected, $id)
            : $this->mailboxes[$this->selected][$id];
    }

    public function fetchHeader($id, $options = 0): string
    {
        $this->fetches[] = ['header', $this->selected, $id, $options];
        $message = $this->message($id, $options);
        return 'Subject: ' . $message['subject'] . "\r\nDate: " . $message['date']
            . "\r\nFrom: sender@example.test\r\nTo: recipient@example.test\r\n\r\n";
    }

    public function fetchStructure($id, $options = 0)
    {
        $this->fetches[] = ['structure', $this->selected, $id, $options];
        $this->message($id, $options);
        return (object)['type' => 0];
    }

    public function fetchBody($id, $section, $options = 0): string
    {
        $this->fetches[] = ['body', $this->selected, $id, $options];
        $message = $this->message($id, $options);
        return "Content-Type: text/plain; charset=UTF-8\r\n\r\n" . $message['body'];
    }
}

/** Capture fields at the production save boundary without SQL or email delivery. */
class InboundEmailImportIdentitySavedEmail extends Email
{
    public static $saved = [];

    public function __construct()
    {
        $this->et = true;
    }

    public function save($check_notify = false)
    {
        self::$saved[$this->id] = [
            'subject' => $this->name,
            'date' => $this->date_sent_received,
            'body' => $this->description,
            'uid' => $this->uid,
            'sequence' => $this->msgNo,
            'mailbox_id' => $this->mailbox_id,
        ];
        return $this->id;
    }
}
