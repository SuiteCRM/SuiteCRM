<?php
/**
 * SugarCRM Community Edition is a customer relationship management program developed by
 * SugarCRM, Inc. Copyright (C) 2004-2013 SugarCRM Inc.
 *
 * SuiteCRM is an extension to SugarCRM Community Edition developed by SalesAgility Ltd.
 * Copyright (C) 2011 - 2021 SalesAgility Ltd.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU Affero General Public License version 3 as published by the
 * Free Software Foundation with the addition of the following permission added
 * to Section 15 as permitted in Section 7(a): FOR ANY PART OF THE COVERED WORK
 * IN WHICH THE COPYRIGHT IS OWNED BY SUGARCRM, SUGARCRM DISCLAIMS THE WARRANTY
 * OF NON INFRINGEMENT OF THIRD PARTY RIGHTS.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
 * details.
 *
 * You should have received a copy of the GNU Affero General Public License along with
 * this program; if not, see http://www.gnu.org/licenses or write to the Free
 * Software Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
 * 02110-1301 USA.
 *
 * You can contact SugarCRM, Inc. headquarters at 10050 North Wolfe Road,
 * SW2-130, Cupertino, CA 95014, USA. or at email address contact@sugarcrm.com.
 *
 * The interactive user interfaces in modified source and object code versions
 * of this program must display Appropriate Legal Notices, as required under
 * Section 5 of the GNU Affero General Public License version 3.
 *
 * In accordance with Section 7(b) of the GNU Affero General Public License version 3,
 * these Appropriate Legal Notices must retain the display of the "Powered by
 * SugarCRM" logo and "Supercharged by SuiteCRM" logo. If the display of the logos is not
 * reasonably feasible for technical reasons, the Appropriate Legal Notices must
 * display the words "Powered by SugarCRM" and "Supercharged by SuiteCRM".
 */

namespace SuiteCRM\Tests\Unit\includes\SugarFields\Fields\Image;

if (!defined('sugarEntry') || !sugarEntry) {
    die('Not A Valid Entry Point');
}

use BeanFactory;
use SuiteCRM\Test\SuitePHPUnitFrameworkTestCase;
use SugarFieldImage;

require_once __DIR__ . '/../../../../../../../include/SugarFields/Fields/Image/SugarFieldImage.php';

/**
 * Class SugarFieldImageTest
 * @package SuiteCRM\Tests\Unit\includes\SugarFields\Fields\Image
 */
class SugarFieldImageTest extends SuitePHPUnitFrameworkTestCase
{
    private const VARDEF = [
        'name' => 'photo',
        'vname' => 'LBL_PHOTO',
        'type' => 'image',
    ];

    /**
     * @var SugarFieldImage
     */
    protected $field;

    protected function setUp(): void
    {
        parent::setUp();
        $this->field = new SugarFieldImage('image');
    }

    protected function tearDown(): void
    {
        unset($_FILES['photo_file']);
        parent::tearDown();
    }

    /**
     * A file that is not stored must not leave the browser's display path in the field.
     */
    public function testUnstoredUploadKeepsStoredValue(): void
    {
        $bean = $this->getContact('old.png', 'C:\\fakepath\\new.png');
        $_FILES['photo_file'] = $this->getNotUploadedFile('new.png', UPLOAD_ERR_OK);

        $this->field->save($bean, [], 'photo', self::VARDEF);

        self::assertSame('old.png', $bean->photo);
    }

    public function testUnstoredUploadOnNewRecordLeavesFieldEmpty(): void
    {
        $bean = $this->getContact(null, 'C:\\fakepath\\new.png');
        $_FILES['photo_file'] = $this->getNotUploadedFile('new.png', UPLOAD_ERR_OK);

        $this->field->save($bean, [], 'photo', self::VARDEF);

        self::assertSame('', $bean->photo);
    }

    public function testNoFileSelectedKeepsPostedValue(): void
    {
        $bean = $this->getContact('old.png', 'old.png');
        $_FILES['photo_file'] = $this->getNotUploadedFile('', UPLOAD_ERR_NO_FILE);

        $this->field->save($bean, [], 'photo', self::VARDEF);

        self::assertSame('old.png', $bean->photo);
    }

    /**
     * @param string|null $storedValue value in the database, null for a new record
     * @param string $postedValue value the edit view posted for the field
     * @return \Contact
     */
    private function getContact(?string $storedValue, string $postedValue): \Contact
    {
        $bean = BeanFactory::newBean('Contacts');
        $bean->id = create_guid();
        $bean->fetched_row = $storedValue === null ? false : ['photo' => $storedValue];
        $bean->photo = $postedValue;

        return $bean;
    }

    /**
     * @param string $name
     * @param int $error
     * @return array a $_FILES entry that is_uploaded_file() rejects
     */
    private function getNotUploadedFile(string $name, int $error): array
    {
        return [
            'name' => $name,
            'type' => 'image/png',
            'tmp_name' => $name === '' ? '' : sys_get_temp_dir() . '/not-uploaded-' . $name,
            'error' => $error,
            'size' => $name === '' ? 0 : 10,
        ];
    }
}
