<?php

if (!defined('sugarEntry') || !sugarEntry) {
    die('Not A Valid Entry Point');
}
/**
 *
 * SugarCRM Community Edition is a customer relationship management program developed by
 * SugarCRM, Inc. Copyright (C) 2004-2013 SugarCRM Inc.
 *
 * SuiteCRM is an extension to SugarCRM Community Edition developed by SalesAgility Ltd.
 * Copyright (C) 2011 - 2018 SalesAgility Ltd.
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


/**
 * OAuth customer key
 */
#[\AllowDynamicProperties]
class OAuthKey extends Basic
{
    public $module_dir = 'OAuthKeys';
    public $object_name = 'OAuthKey';
    public $table_name = 'oauth_consumer';
    public $c_key;
    public $c_secret;
    public $name;
    public $disable_row_level_security = true;

    public static $keys_cache = array();

    public function ACLAccess($view, $is_owner = 'not_set', $in_group = 'not_set')
    {
        global $current_user;
        if (is_admin($current_user)) {
            return true;
        }
        $restricted = array('list', 'index', 'listview', 'view', 'detail', 'detailview', 'edit', 'editview', 'popupeditview', 'save', 'export', 'import', 'massupdate');
        if (in_array(strtolower((string) $view), $restricted, true)) {
            return false;
        }
        return parent::ACLAccess($view, $is_owner, $in_group);
    }

    /**
     * Get record by consumer key
     * @param string $key
     * @return OAuthKey|false
     */
    public function getByKey($key)
    {
        $this->retrieve_by_string_fields(array("c_key" => $key));
        if (empty($this->id)) {
            return false;
        }
        // need this to decrypt the key
        $this->check_date_relationships_load();
        return $this;
    }

    /**
     * Fetch customer key by id
     * @param string $key
     * @return OAuthKey|false
     */
    public static function fetchKey($key)
    {
        if (isset(self::$keys_cache[$key])) {
            return self::$keys_cache[$key];
        }
        $k = new self();
        if ($k->getByKey($key)) {
            self::$keys_cache[$key] = $k;
            BeanFactory::registerBean("OAuthKeys", $k);
            return $k;
        }
        return false;
    }

    /**
     * Delete the key
     * also removed all tokens
     */
    public function mark_deleted($id)
    {
        $this->db->query("DELETE from {$this->table_name} WHERE id='".$this->db->quote($id)."'");
        $this->db->query("DELETE from oauth_tokens WHERE consumer='".$this->db->quote($id)."'");
    }
}
