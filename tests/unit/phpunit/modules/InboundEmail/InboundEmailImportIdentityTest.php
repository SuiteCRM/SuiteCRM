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

class InboundEmailImportIdentityTest extends SuitePHPUnitFrameworkTestCase
{
    protected $previousRequest;

    public function setUp(): void
    {
        parent::setUp();
        $this->previousRequest = $_REQUEST;
        $_REQUEST = [];
    }

    public function tearDown(): void
    {
        $_REQUEST = $this->previousRequest;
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
}
