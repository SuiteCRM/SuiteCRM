<?php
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

#[\AllowDynamicProperties]
class OAuth2TokensController extends SugarController
{

    /**
     * Mass update is only used for revoking tokens at the moment
     */
    public function action_massupdate()
    {
        if (!empty($_REQUEST['select_entire_list'])) {
            $tokens = $this->bean->get_full_list();
            if ($tokens) {
                foreach ($tokens as $token) {
                    if (!$this->isOwnerOrAdmin($token)) {
                        continue;
                    }
                    if (isTrue($_REQUEST['Delete'] ?? false)) {
                        $token->mark_deleted($token->id);
                        continue;
                    }

                    $token->token_is_revoked = true;
                    $token->save();
                }
            }
        } elseif (!empty($_REQUEST['mass'])) {
            foreach ($_REQUEST['mass'] as $id) {
                $token = BeanFactory::getBean('OAuth2Tokens', $id);
                if (empty($token->id) || !$this->isOwnerOrAdmin($token)) {
                    continue;
                }
                if (isTrue($_REQUEST['Delete'] ?? false)) {
                    $token->mark_deleted($token->id);
                    continue;
                }
                $token->token_is_revoked = true;
                $token->save();
            }
        }
    }

    /**
     * OAuth2Tokens/OAuth2AuthCodes do not implement ACL, so per-record
     * authorization must be enforced explicitly: only the token's owner
     * or an admin may revoke/delete it.
     */
    protected function action_delete()
    {
        if (empty($_REQUEST['record'])) {
            sugar_die("A record number must be specified to delete");
        }

        $token = BeanFactory::getBean('OAuth2Tokens', $_REQUEST['record']);
        if (empty($token->id) || !$this->isOwnerOrAdmin($token)) {
            ACLController::displayNoAccess(true);
            sugar_cleanup(true);
        }

        $token->mark_deleted($token->id);
    }

    protected function isOwnerOrAdmin(SugarBean $bean)
    {
        global $current_user;

        return $current_user->isAdmin() || $bean->assigned_user_id === $current_user->id;
    }
}
